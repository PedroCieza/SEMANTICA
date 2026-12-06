"""Single-use, exact-manifest dispatcher for the optional sample-free E3 study."""

import csv
import hashlib
import json
import math
import os
from pathlib import Path
import runpy
import shutil
import subprocess
import sys
import time
import urllib.request
import zipfile


TOOLS = Path(__file__).resolve().parent
SCOPE = "APPROVE_OPTIONAL_T1_E3"
METHODS = ("exact", "aco", "greedy", "random")
MEMORY = 4 << 30


def require(condition, message):
    if not condition:
        raise RuntimeError(message)


def sha(path):
    with path.open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").hexdigest()


def read(path):
    def invalid(value):
        raise ValueError(f"Nonstandard JSON numeric value: {value}")
    return json.loads(path.read_bytes(), parse_constant=invalid)


def write(path, obj):
    with path.open("x", encoding="utf-8") as stream:
        json.dump(obj, stream, indent=2, allow_nan=False)
        stream.write("\n")


def authorize(manifest, supplied, owner, repo, ref, run_attempt):
    expected = f"{SCOPE} {sha(manifest)}"
    require(supplied == owner == expected, "missing, stale or wrong-scope owner authorization")
    require(repo == "PedroCieza/SEMANTICA" and ref == "refs/heads/validation/semantica-optional-e3"
            and run_attempt == "1", "wrong repository, isolated ref or run attempt")


def owner_run_binding():
    require(os.environ.get("E3_OWNER_RUN_ID") == os.environ.get("GITHUB_RUN_ID")
            and bool(os.environ.get("GITHUB_RUN_ID")), "owner did not bind this single workflow run ID")


def reserve(path, seconds, remaining):
    require(seconds <= remaining, "insufficient stage reservation")
    write(path, {"reserved_seconds": seconds})


def qualify_guard():
    import tempfile
    from unittest.mock import patch

    def rejects(action, match):
        try:
            action()
        except (RuntimeError, FileExistsError) as exc:
            require(match in str(exc), "wrong refusal predicate")
        else:
            raise RuntimeError("negative control unexpectedly succeeded")

    with tempfile.TemporaryDirectory() as temporary:
        path = Path(temporary) / "manifest"
        path.write_bytes(b"valid")
        token = f"{SCOPE} {sha(path)}"
        repo, ref = "PedroCieza/SEMANTICA", "refs/heads/validation/semantica-optional-e3"
        authorize(path, token, token, repo, ref, "1")
        for invalid in ("", f"WRONG_SCOPE {sha(path)}"):
            rejects(lambda: authorize(path, invalid, token, repo, ref, "1"), "authorization")
        rejects(lambda: authorize(path, token, token, repo, ref, "2"), "run attempt")
        with patch.dict(os.environ, {"GITHUB_RUN_ID": "100", "E3_OWNER_RUN_ID": "100"}):
            owner_run_binding()
        with patch.dict(os.environ, {"GITHUB_RUN_ID": "101", "E3_OWNER_RUN_ID": "100"}):
            rejects(owner_run_binding, "single workflow run ID")
        path.write_bytes(b"changed")
        rejects(lambda: authorize(path, token, token, repo, ref, "1"), "authorization")
        mark = Path(temporary) / "reserved.json"
        rejects(lambda: reserve(mark, 5, 4), "insufficient")
        reserve(mark, 5, 5)
        rejects(lambda: reserve(mark, 5, 5), mark.name)


def verify_first_workflow_run(digest):
    """Serialize via Actions concurrency, then use the immutable first run ID as the fence."""
    token = os.environ["GH_TOKEN"]
    run_id = int(os.environ["GITHUB_RUN_ID"])
    title = f"Optional T1 E3 {digest}"
    url = ("https://api.github.com/repos/PedroCieza/SEMANTICA/actions/workflows/release-validation.yaml"
           "/runs?branch=validation%2Fsemantica-optional-e3&event=workflow_dispatch&per_page=100")
    matching = []
    for page in range(1, 11):
        request = urllib.request.Request(f"{url}&page={page}", headers={
            "Authorization": f"Bearer {token}", "Accept": "application/vnd.github+json",
            "User-Agent": "SEMANTICA-optional-e3"})
        with urllib.request.urlopen(request, timeout=15) as response:
            batch = json.load(response)["workflow_runs"]
        matching.extend(r["id"] for r in batch if r["display_title"] == title)
        if len(batch) < 100:
            require(bool(matching) and run_id == min(matching), "duplicate or unobservable workflow execution")
            return
    raise RuntimeError("workflow history exceeded the duplicate-dispatch verification bound")


def verify_bundle(manifest):
    for name, digest in manifest["files"].items():
        require(Path(name).name == name, f"invalid bound filename: {name}")
        verify_sha(TOOLS / name, digest, f"research bundle/{name}")


def verify_sha(path, expected, label):
    observed = sha(path) if path.is_file() else "MISSING"
    require(observed == expected, f"{label} SHA-256 mismatch: expected={expected} observed={observed}")
    return observed


def verify_checkout(workspace, candidate, controller_dir, manifest):
    verify_bundle(manifest)
    materialized = {"research bundle/" + name: expected for name, expected in manifest["files"].items()}
    materialized["workflow"] = verify_sha(workspace / ".github/workflows/release-validation.yaml",
                                          manifest["workflow_sha256"], "workflow")
    for checkout, expected in ((candidate, manifest["candidate"]),
                               (controller_dir, manifest["checkout_correction"]["controller_commit"])):
        observed = subprocess.check_output(["git", "-C", str(checkout), "rev-parse", "HEAD"], text=True).strip()
        require(observed == expected, f"{checkout.name} commit mismatch: expected={expected} observed={observed}")
    for folder, scope, files in ((candidate, "candidate", manifest["candidate_files"]),
                                 (controller_dir, "controller", manifest["controller_files"])):
        for name, expected in files.items():
            label = f"{scope}/{name}"
            materialized[label] = verify_sha(folder / name, expected, label)
    return materialized


def verify_cost_binding(manifest, manifest_digest):
    billing = manifest["hosting_verification"]["owner_billing_confirmation"]
    free_bytes = billing.get("current_storage_headroom_bytes") if billing else None
    require(isinstance(free_bytes, int) and free_bytes >= manifest["confirmed_storage_allocation_needed_bytes"],
            "unverified included artifact storage headroom")
    require(os.environ["E3_ACCOUNT_NO_COST"] == manifest_digest, "missing owner storage and zero-cost binding")


def identity_checks(installed, bundle, manifest):
    roots = installed / "SEMANTICA"
    expected = manifest["installed_inventory"]
    actual = {p.relative_to(roots).as_posix(): sha(p) for p in roots.rglob("*") if p.is_file()}
    for name in sorted(expected.keys() | actual.keys()):
        pinned, loaded = expected.get(name, "ABSENT"), actual.get(name, "MISSING")
        require(pinned == loaded, f"installed/{name} SHA-256 mismatch: expected={pinned} observed={loaded}")
    verify_sha(bundle / "SEMANTICA_0.2.1.zip", manifest["binary_sha256"], "binary ZIP")


def collect_dependency_receipts(deployment, receipts):
    for name in ("windows-binary-dependency-inventory.json", "dynamic-source-verified.json",
                 "dynamic-installed.json", "dynamic-install-execution.json", "dynamic-install.log",
                 "r-executable-binding.json"):
        source = deployment / name
        if source.is_file():
            shutil.copyfile(source, receipts / name)
    startup_receipts = deployment / "startup"
    if startup_receipts.is_dir():
        destination = receipts / "startup"
        destination.mkdir(exist_ok=True)
        for name in ("worker.log", "controller.json", "reservation.json", "observation.json",
                     "runtime-fields.tsv", "numerical-backend.json", "runtime-verified.json", "memory.jsonl"):
            source = startup_receipts / name
            if source.is_file():
                shutil.copyfile(source, destination / name)
    partial = deployment / "package-receipts"
    if partial.is_dir():
        destination = receipts / "package-receipts"
        destination.mkdir(exist_ok=True)
        manifest = read(TOOLS / "manifest.json")
        for name in manifest["required_dependencies"]:
            source = partial / (name + ".json")
            if source.is_file():
                shutil.copyfile(source, destination / source.name)


def seal_receipts(work, deployment, output):
    receipts = work / "receipts"
    receipts.mkdir(parents=True, exist_ok=True)
    collect_dependency_receipts(deployment, receipts)
    terminal = receipts / "terminal.json"
    if not terminal.exists():
        write(terminal, {"status": "BLOCKED", "reason": "See deployment logs and partial receipts.",
                         "research_worker_released": False})
    package_receipts(work, output)


def verify_r_executables(manifest):
    spec = manifest["r_executable_binding"]
    home = Path(spec["runner_home"])
    require(home.is_absolute() and home.resolve() == home, "R installation path is not canonical and absolute")
    roles = {}
    for role, entry in spec["executables"].items():
        binary = home / entry["relative_path"]
        require(binary.is_relative_to(home) and binary.resolve() == binary,
                f"{role} resolves outside its registered location: {binary}")
        roles[role] = {"path": str(binary), "sha256": verify_sha(binary, entry["sha256"], role)}
    return {"home": str(home), "executables": roles}


def r_process_environment(binding, inherited_path):
    architecture_bin = Path(binding["executables"]["rterm"]["path"]).parent
    return {"R_HOME": binding["home"], "RHOME": binding["home"],
            "PATH": str(architecture_bin) + os.pathsep + inherited_path}


def worker_environment(binding, work):
    profile = work / "empty-r-profile"
    profile.touch(exist_ok=False)
    site = work / "empty-r-site"
    site.mkdir()
    env = {key: value for key, value in os.environ.items()
           if not any(word in key.upper() for word in ("TOKEN", "API_KEY", "PASSWORD", "SECRET", "BEARER"))}
    env.pop("E3_BACKEND_BASELINE", None)
    env.update(r_process_environment(binding, env.get("PATH", "")))
    env.update(LC_ALL="C", LANG="C", LC_CTYPE="C", OMP_NUM_THREADS="1",
               R_LIBS="", R_LIBS_SITE=str(site), OPENBLAS_NUM_THREADS="1", MKL_NUM_THREADS="1",
               R_PROFILE_USER=str(profile), R_ENVIRON_USER=str(profile), SEMANTICA_LIVE_TESTS="false",
               SEMANTICA_RUN_LIVE_TESTS="false", SEMANTICA_RUN_LOCAL_SERVICE_TESTS="false",
               E3_MODULE_INSPECTOR=str(TOOLS / "observe_windows.py"),
               E3_OBSERVER_PYTHON=str(Path(sys.executable).resolve(strict=True)))
    return env


def worker_command(binding, mode, candidate, library, folder, *args):
    return [binding["executables"]["rscript"]["path"], "--vanilla", str(TOOLS / "worker.R"),
            mode, str(candidate), str(library), str(folder), *map(str, args)]


def verified_backend(folder):
    raw = folder / "numerical-backend.json"
    marker = read(folder / "runtime-verified.json")
    return verify_sha(raw, marker["backend_sha256"], "verified live numerical receipt")


def startup(deployment, candidate, controller_dir):
    manifest_file = TOOLS / "manifest.json"
    verify_sha(manifest_file, os.environ["E3_MANIFEST_SHA"], "manifest")
    manifest = read(manifest_file)
    binding = verify_r_executables(manifest)
    folder = deployment / "startup"
    folder.mkdir(parents=True)
    env = worker_environment(binding, folder)
    env["R_LIBS_USER"] = env["R_LIBS_SITE"]
    lib = Path(env["R_LIBS_USER"])
    pressure = runpy.run_path(str(TOOLS / "pressure.py"))
    job, observe, prelaunch, close = pressure["windows_controller"](controller_dir, folder, manifest["receipt_bytes"])
    try:
        seconds = manifest["minimal_startup"]["worker_seconds"]
        stop = prelaunch()
        require(stop is None, f"resource stop before real R startup: {stop}")
        job.on_release = lambda: reserve(folder / "reservation.json", seconds, seconds)
        command = worker_command(binding, "startup", candidate, lib, folder)
        outcome = job.execute(command, str(folder), folder / "worker.log", seconds, MEMORY, env, observe)
        write(folder / "controller.json", outcome)
        require(outcome["exit_code"] == 0 and outcome["cleanup_passed"]
                and not outcome.get("pressure_stop") and not outcome["timed_out"],
                "mandatory real R startup failed; see the startup worker log and controller receipt")
        verified_backend(folder)
        require(read(folder / "observation.json") == {"namespace_paths_verified": True},
                "startup namespace-path control did not pass")
    finally:
        close()


def package_receipts(work, output):
    receipts = work / "receipts"
    require(receipts.is_dir(), "no research receipts were created")
    manifest = read(TOOLS / "manifest.json")
    limit = manifest["receipt_archive_bytes"]
    files = sorted(path for path in receipts.rglob("*") if path.is_file())
    require(sum(path.stat().st_size for path in files) + 1024 * len(files) < limit,
            "receipt archive would exceed the confirmed storage ceiling")
    with zipfile.ZipFile(output, "x", compression=zipfile.ZIP_DEFLATED) as archive:
        for path in files:
            archive.write(path, path.relative_to(work))
    require(output.stat().st_size <= limit, "receipt archive exceeded the confirmed storage ceiling")


def extract_grading_replay(archive_path, destination, contract):
    verify_sha(archive_path, contract["receipt_sha256"], "retained development receipt ZIP")
    destination.mkdir()
    paths = {}
    with zipfile.ZipFile(archive_path) as archive:
        for name, entry in contract["files"].items():
            matches = [info for info in archive.infolist() if info.filename == entry["member"]]
            require(len(matches) == 1 and matches[0].file_size == entry["bytes"],
                    f"unexpected replay archive member: {name}")
            path = destination / name
            path.write_bytes(archive.read(matches[0]))
            verify_sha(path, entry["sha256"], f"committed development replay member {name}")
            paths[name] = path
    return paths


def verify_receipt_package(work, filename):
    path = work / filename
    package_receipts(work, path)
    with zipfile.ZipFile(path) as archive:
        require(archive.testzip() is None, "receipt archive failed CRC")
        require(all(hashlib.sha256(archive.read(item.relative_to(work).as_posix())).hexdigest() == sha(item)
                    for item in (work / "receipts").rglob("*") if item.is_file()),
                "receipt archive omitted or changed a file")
    return {"sha256": sha(path), "verified_against_receipts": True}


def run(work, candidate, bundle, controller_dir):
    manifest_file = TOOLS / "manifest.json"
    manifest = read(manifest_file)
    verify_sha(manifest_file, os.environ["E3_MANIFEST_SHA"], "manifest")
    authorize(manifest_file, os.environ["E3_APPROVAL"], os.environ["E3_OWNER_APPROVAL"],
              os.environ["GITHUB_REPOSITORY"], os.environ["GITHUB_REF"], os.environ["GITHUB_RUN_ATTEMPT"])
    owner_run_binding()
    verify_cost_binding(manifest, sha(manifest_file))
    require(manifest["prospective_environment"]["dispatch_eligible"],
            "prospective dependency environment is ineligible")
    verify_checkout(Path(os.environ["GITHUB_WORKSPACE"]), candidate, controller_dir, manifest)
    executables = verify_r_executables(manifest)
    rscript = Path(executables["executables"]["rscript"]["path"])
    verify_sha(bundle / "binary-provenance.json", manifest["provenance_sha256"], "binary provenance")
    binary = bundle / "SEMANTICA_0.2.1.zip"
    verify_sha(binary, manifest["binary_sha256"], "binary ZIP")
    require(shutil.disk_usage(work.parent).free >= 512 << 20, "insufficient runner disk space")
    work.mkdir()
    receipts = work / "receipts"
    receipts.mkdir()
    deployment = work.parent / "e3-dependency-receipts"
    collect_dependency_receipts(deployment, receipts)
    require(read(receipts / "r-executable-binding.json") == executables,
            "source installer and worker executable bindings differ")
    lib = work / "library"
    lib.mkdir()
    env = worker_environment(executables, work)
    backend_baseline = receipts / "identity" / "numerical-backend.json"
    accepted_backend_sha256 = None
    os.environ["PYTHONDONTWRITEBYTECODE"] = "1"
    pressure = runpy.run_path(str(TOOLS / "pressure.py"))
    job, observe, prelaunch, close = pressure["windows_controller"](
        controller_dir, receipts, manifest["receipt_bytes"])
    remaining = dict(manifest["budgets"])
    terminal = {"status": "BLOCKED", "provider_requests": 0, "original_rev2_dispatched": 0,
                "slots": {f"{row['id']}-{method}": {"status": "unstarted"}
                          for row in read(TOOLS / "roster.json") for method in METHODS}}

    def stage(name, group, seconds, command, must_pass=True):
        folder = receipts / name
        folder.mkdir()
        stop = prelaunch()
        require(stop is None, f"resource stop before {name}: {stop}")
        def on_release():
            reserve(folder / "reservation.json", seconds, remaining[group])
            remaining[group] -= seconds
        job.on_release = on_release
        argv = command(folder)
        scientific_worker = len(argv) > 2 and argv[2] == str(TOOLS / "worker.R")
        worker_env = env
        if scientific_worker and name != "identity":
            verify_sha(backend_baseline, accepted_backend_sha256, "accepted numerical backend baseline")
            worker_env = dict(env, E3_BACKEND_BASELINE=str(backend_baseline))
        outcome = job.execute(argv, str(folder), folder / "worker.log", seconds,
                              MEMORY, worker_env, observe)
        if scientific_worker:
            try:
                outcome["numerical_backend_sha256"] = verified_backend(folder)
            except (OSError, KeyError, TypeError, ValueError, RuntimeError) as error:
                outcome["runtime_identity_error"] = str(error)
        breach = folder / "solver-cap-violation.txt"
        if breach.is_file():
            outcome["solver_cap_violation"] = breach.read_text(encoding="utf-8").strip()
        evidence = folder / "observation.json"
        if evidence.is_file():
            outcome["observation_sha256"] = sha(evidence)
        write(folder / "controller.json", outcome)
        if must_pass:
            require(outcome["exit_code"] == 0 and outcome["cleanup_passed"] and evidence.is_file()
                    and not outcome.get("pressure_stop") and not outcome["timed_out"]
                    and "runtime_identity_error" not in outcome and "solver_cap_violation" not in outcome,
                    f"mandatory stage failed: {name}; see {folder.name}/worker.log and controller.json")
        return folder, outcome

    def r(mode, *args):
        return lambda folder: worker_command(executables, mode, candidate, lib, folder, *args)

    count_proposals = runpy.run_path(str(TOOLS / "aco-accounting.py"))["account"]
    aco_budget = read(TOOLS / "aco-budget.json")

    def account_slot(slot, result):
        events = (json.loads(line) for trace in sorted((slot / "trace").glob("*.jsonl"))
                  for line in trace.read_text(encoding="utf-8").splitlines() if line.strip())
        accounting = count_proposals(events, aco_budget, result.get("native_proposal_schedule"),
                                     infeasible=result["status"] == "native_infeasible")
        result["scored_keys"] = accounting.pop("form_keys")
        result["proposal_accounting"] = accounting
        result["proposal_slots"] = accounting["total_proposals"]
        result["visited"] = accounting["unique_forms_visited"]
        result["trace_complete"] = accounting["trace_complete"]
        write(slot / "proposal-accounting.json", accounting)
        return accounting

    def run_panel(roster, slots, group):
        inputs = {}
        # Qualify every pool before opening the first method reservation.
        for row in roster:
            row_path = work / f"{row['id']}.json"
            write(row_path, row)
            pool, _ = stage(row["id"], group, 60, r("pool", row_path))
            pool_file = pool / "input.rds"
            row_path.unlink()
            inputs[row["id"]] = pool_file, sha(pool_file)
        grades = {}
        for row in roster:
            pool_file, pool_sha = inputs[row["id"]]
            results = {}
            for method in row["order"]:
                require(sha(pool_file) == pool_sha, "prepared input changed after qualification")
                name = f"{row['id']}-{method}"
                slot, outcome = stage(name, group, 150,
                                      r("select", pool_file, method, row["method_seeds"][method]), False)
                receipt = slots[name]
                receipt.update(controller=outcome, status="started", input_sha256=pool_sha)
                if "solver_cap_violation" in outcome:
                    receipt["status"] = "operational_failure"
                    raise RuntimeError(f"{name}: {outcome['solver_cap_violation']}")
                if outcome.get("pressure_stop"):
                    receipt["status"] = "operational_failure"
                    raise RuntimeError(f"{name}: {outcome['pressure_stop']}")
                if "runtime_identity_error" in outcome:
                    receipt["status"] = "operational_failure"
                    raise RuntimeError(f"{name}: {outcome['runtime_identity_error']}")
                if outcome["timed_out"]:
                    receipt["status"] = "timeout"
                    require(outcome["process_tree_cleaned"], "timed-out tree was not cleaned")
                    require(group != "integration", "development integration selector timed out")
                    partial = slot / "observation.json"
                    if partial.exists():
                        partial.rename(slot / "observation.partial.json")
                    write(slot / "observation.json", {"status": "timeout"})
                elif outcome["exit_code"] != 0 or not outcome["cleanup_passed"] or "observation_sha256" not in outcome:
                    receipt["status"] = "operational_failure"
                    raise RuntimeError(f"selector failed mandatory integrity: {name}")
                else:
                    result = read(slot / "observation.json")
                    require(result["status"] in ("completed", "native_infeasible"), f"{name}: unknown selector state")
                    receipt["status"] = result["status"]
                results[method] = slot / "observation.json"
                if method == "aco":
                    result = read(results[method])
                    accounting = account_slot(slot, result)
                    receipt["proposal_accounting"] = accounting
                    if (accounting["disposition"] == "budget_exceeded" or
                            result["status"] != "timeout" and not accounting["trace_complete"]):
                        receipt["status"] = "operational_failure"
                        raise RuntimeError(f"{name}: native proposal accounting {accounting['disposition']}")
                    results[method] = slot / "observation-accounted.json"
                    write(results[method], result)
                receipt["committed_observation"] = results[method].relative_to(work).as_posix()
                receipt["committed_sha256"] = sha(results[method])
            require(all(sha(results[method]) == slots[f"{row['id']}-{method}"]["committed_sha256"]
                        for method in METHODS), "committed selector output changed")
            require(sha(pool_file) == pool_sha, "prepared input changed during selection")
            row_path = work / f"{row['id']}.json"
            write(row_path, row)
            grade, _ = stage(f"{row['id']}-grade", group, 30,
                             r("grade", row_path, pool_file, *(results[m] for m in METHODS)))
            row_path.unlink()
            grades[row["id"]] = read(grade / "observation.json")
        return summarize(roster, grades)

    try:
        qualify_guard()
        install_code = ('a <- commandArgs(TRUE); utils::install.packages(a[[1]], repos=NULL, '
                        'lib=a[[2]], type="win.binary", dependencies=FALSE); '
                        'writeLines("{}", file.path(a[[3]], "observation.json"))')
        stage("install", "qualification", 90,
              lambda p: [str(rscript), "--vanilla", "-e", install_code, str(binary), str(lib), str(p)])
        identity_checks(lib, bundle, manifest)
        identity, _ = stage("identity", "qualification", 60, r("identity"))
        proof = read(identity / "observation.json")
        require(proof["encoding"] == "ASCII" and proof["rds"] == 3, "R binary serialization identity mismatch")
        require(proof["blas"] == read(backend_baseline)["binding"]["raw_blas"],
                "raw BLAS metadata is inconsistent")
        accepted_backend_sha256 = verified_backend(identity)
        require(proof["exports"] == manifest["exports"], "registered export inventory mismatch")
        with (identity / "dependencies.tsv").open(encoding="utf-8") as stream:
            deps = {}
            dependency_paths = {}
            for row in csv.DictReader(stream, delimiter="\t"):
                name = row["Package"]
                require(name not in deps, f"duplicate installed package: {name}")
                deps[name] = [row["Version"], row["Built"]]
                dependency_paths[name] = Path(row["LibPath"]) / name
        differences = {name: {"expected": version, "observed": deps.get(name)}
                       for name, version in manifest["required_dependencies"].items() if deps.get(name) != version}
        require(not differences, f"recorded hosted dependency versions differ: {differences}")
        baseline = read(TOOLS / "dependency-restoration.json")
        locked_library = Path(env["R_LIBS_USER"]).resolve()
        distribution_library = Path(proof["distribution_library"]).resolve()
        require(distribution_library == Path(executables["home"]) / "library",
                "worker R distribution library differs from the executable binding")
        require(all(dependency_paths[name].resolve() == locked_library / name
                    for name in (*baseline["windows_binaries"], "dynamic")),
                "external dependency is shadowed or outside the locked library")
        require(all(dependency_paths[name].resolve() == distribution_library / name
                    for name in baseline["from_pinned_r_distribution"]),
                "distribution package is shadowed or outside the pinned R library")
        require(set(proof["loaded_namespace_paths"]).issubset(set(manifest["required_dependencies"]) | {"SEMANTICA"}),
                "unregistered dependency namespace was loaded")
        for name, location in proof["loaded_namespace_paths"].items():
            if name in dependency_paths:
                require(Path(location).resolve() == dependency_paths[name].resolve(),
                        f"loaded {name} differs from verified inventory path: {location}")
        for name, spec in baseline["windows_binaries"].items():
            for member, expected in spec["native_sha256"].items():
                verify_sha(locked_library / member, expected, f"installed native dependency {member}")
        dynamic_path = Path(env["R_LIBS_USER"]) / "dynamic"
        require(Path(proof["loaded_namespace_paths"]["dynamic"]).resolve() == dynamic_path.resolve(),
                "dynamic namespace did not load from the locked library")
        install_evidence = read(receipts / "dynamic-installed.json")
        require({item.relative_to(dynamic_path).as_posix(): sha(item)
                 for item in dynamic_path.rglob("*") if item.is_file()} == install_evidence["files"],
                "dynamic installed bytes changed between source install and runtime qualification")
        replay_contract = manifest["grading_replay"]
        replay = extract_grading_replay(work.parent / "e3-grade-replay" / "optional-t1-e3-receipts.zip",
                                        work / "grading-replay-input", replay_contract)
        development = read(TOOLS / "integration-roster.json")
        replay_row = work / "replay-row.json"
        write(replay_row, development[0])
        replay_grade, _ = stage("grading-replay", "qualification", replay_contract["stage_seconds"],
                                r("grade", replay_row, replay["input.rds"],
                                  *(replay[method + ".json"] for method in METHODS), "regression"))
        grades = read(replay_grade / "observation.json")
        examples = grades.pop("interface_controls")
        replay_summary = summarize(development, {development[0]["id"]: grades})
        proven_infeasible = examples.pop("native_infeasible")
        infeasible_row = {"id": "reporting-infeasible-control", "group": "duplicate"}
        control_summary = summarize([development[0], infeasible_row], {
            development[0]["id"]: {"results": examples},
            infeasible_row["id"]: {"results": dict.fromkeys(METHODS, proven_infeasible)}})
        tally = control_summary["by_method_and_condition"]
        require(tally["exact"]["positive"]["adequate"] == 1 and
                tally["aco"]["positive"]["false_advance"] == 1 and
                tally["greedy"]["positive"]["unavailable"] == 1 and
                tally["random"]["positive"]["timeout"] == 1 and
                tally["random"]["duplicate"]["native_infeasible"] == 1 and
                tally["random"]["positive"]["observable_regret"] == [None] and
                control_summary["aco_adequacy_paired_counts"]["random"]["interpretable"] == 0,
                "grading interface summary differs from expected outcomes")
        write(receipts / "grading-replay-summary.json", {"retained": replay_summary, "controls": control_summary,
              "verified_member_sha256": {name: sha(path) for name, path in replay.items()}})
        write(receipts / "grading-replay-package-control.json",
              verify_receipt_package(work, "grading-replay-control.zip"))
        dfi, _ = stage("dfi-control", "qualification", 45, r("dfi-control"))
        dfi_proof = read(dfi / "observation.json")
        require(dfi_proof["version"] == manifest["required_dependencies"]["dynamic"][0] and
                Path(dfi_proof["namespace"]).resolve() == dynamic_path.resolve() and
                [control["passed"] for control in dfi_proof["controls"]] == [7, 4, 3],
                "DFI control receipt did not establish registered dependency and assertions")
        numerical = manifest["prospective_numerical_controls"]
        numbers, _ = stage("numerical-control", "qualification", numerical["seconds"],
                           r("numerical-control", *numerical["test_files"]))
        checks = read(numbers / "observation.json")
        require(set(checks["files"]) == {Path(test).name for test in numerical["test_files"]} and
                all(count > 0 for count in checks["assertions_by_file"].values()),
                "numerical control receipt is incomplete")
        known, _ = stage("known-answer", "qualification", manifest["solver_instrumentation"]["known_answer_seconds"],
                         r("probe", identity))
        solvers = read(known / "observation.json")["solver_instrumentation"]
        require(solvers["lavaan_version"] == "0.7-3" and solvers["survived_ordinary_error_handler"],
                "solver instrumentation receipt did not establish cap enforcement")
        development = read(TOOLS / "integration-roster.json")
        integration_slots = {f"{row['id']}-{method}": {"status": "unstarted"}
                             for row in development for method in METHODS}
        terminal["integration_slots"] = integration_slots
        integration_result = run_panel(development, integration_slots, "integration")
        write(receipts / "integration-analysis.json", integration_result)
        write(receipts / "integration-terminal.json", {"status": "COMPLETED", "slots": integration_slots})
        write(receipts / "integration-archive-control.json",
              verify_receipt_package(work, "integration-control.zip"))
        roster = read(TOOLS / "roster.json")
        terminal["status"] = "RUNNING"
        scientific_result = run_panel(roster, terminal["slots"], "scientific")
        write(receipts / "analysis.json", scientific_result)
        terminal["status"] = "COMPLETED"
    except BaseException as exc:
        terminal.update(status="BLOCKED" if terminal["status"] == "BLOCKED" else "STOPPED",
                        reason=str(exc))
        raise
    finally:
        close()
        terminal["remaining_reservations_seconds"] = remaining
        write(receipts / "terminal.json", terminal)


def summarize(roster, grades):
    totals = {}
    for method in METHODS:
        groups = {}
        for group in ("positive", "weak", "duplicate"):
            rows = [grades[row["id"]]["results"][method] for row in roster if row["group"] == group]
            for record in rows:
                status = record["status"]
                require(status in {"completed", "native_infeasible", "timeout"}, "unknown grade status")
                for field in ("adequacy", "advance", "false_advance", "assessment_available"):
                    value = record[field]
                    nullable = (status == "timeout" or
                                status == "native_infeasible" and field == "assessment_available")
                    require(value is None if nullable else type(value) is bool,
                            f"invalid grade field {field} for {status}")
                regret = record["regret"]
                require(type(regret) in (int, float) and math.isfinite(regret) if status == "completed" else regret is None,
                        f"invalid observable regret for {status}")
            groups[group] = {
                "scheduled": len(rows), "adequate": sum(r["adequacy"] is True for r in rows),
                "advance": sum(r["advance"] is True for r in rows),
                "false_advance": sum(r["false_advance"] is True for r in rows),
                "native_infeasible": sum(r["status"] == "native_infeasible" for r in rows),
                "unavailable": sum(r["assessment_available"] is False for r in rows),
                "timeout": sum(r["status"] == "timeout" for r in rows),
                "observable_regret": [r["regret"] for r in rows],
            }
        totals[method] = groups
    paired = {method: [] for method in METHODS if method != "aco"}
    for row in roster:
        if row["group"] != "positive":
            continue
        values = grades[row["id"]]["results"]
        for method, pairs in paired.items():
            pairs.append([row["id"], values["aco"]["adequacy"], values[method]["adequacy"]])
    paired_counts = {}
    for method, pairs in paired.items():
        observed = [(aco, other) for _, aco, other in pairs if aco is not None and other is not None]
        aco_only = sum(aco and not other for aco, other in observed)
        other_only = sum(other and not aco for aco, other in observed)
        paired_counts[method] = {
            "scheduled": len(pairs), "interpretable": len(observed),
            "both_adequate": sum(aco and other for aco, other in observed),
            "neither_adequate": sum(not aco and not other for aco, other in observed),
            "aco_only": aco_only, "comparator_only": other_only,
            "paired_adequacy_difference": ((aco_only - other_only) / len(observed)) if observed else None,
        }
    return {"pool_unit": True, "by_method_and_condition": totals, "aco_adequacy_pairs": paired,
            "aco_adequacy_paired_counts": paired_counts, "pool_level_grades": grades}


if __name__ == "__main__":
    if sys.argv[1:] == ["self-check"]:
        qualify_guard()
    elif len(sys.argv) == 5 and sys.argv[1] == "seal-receipts":
        work, deployment, output = map(Path, sys.argv[2:])
        seal_receipts(work, deployment, output)
        print(json.dumps({"event": "RECEIPT_ARCHIVE_SEALED", "sha256": sha(output),
                          "bytes": output.stat().st_size}), flush=True)
    elif sys.argv[1:] == ["workflow-fence"]:
        manifest = TOOLS / "manifest.json"
        verify_sha(manifest, os.environ["E3_MANIFEST_SHA"], "manifest")
        authorize(manifest, os.environ["E3_APPROVAL"], os.environ["E3_OWNER_APPROVAL"],
                  os.environ["GITHUB_REPOSITORY"], os.environ["GITHUB_REF"], os.environ["GITHUB_RUN_ATTEMPT"])
        owner_run_binding()
        config = read(manifest)
        verify_cost_binding(config, sha(manifest))
        require(config["prospective_environment"]["dispatch_eligible"],
                "prospective dependency environment is ineligible")
        verify_bundle(config)
        verify_sha(Path(os.environ["GITHUB_WORKSPACE"]) / ".github/workflows/release-validation.yaml",
                   config["workflow_sha256"], "workflow")
        verify_first_workflow_run(sha(manifest))
    elif len(sys.argv) == 5 and sys.argv[1] == "startup":
        startup(*(Path(arg).resolve() for arg in sys.argv[2:]))
    elif sys.argv[1:] == ["r-executables"]:
        manifest_file = TOOLS / "manifest.json"
        verify_sha(manifest_file, os.environ["E3_MANIFEST_SHA"], "manifest")
        config = read(manifest_file)
        verify_bundle(config)
        print(json.dumps(verify_r_executables(config)), flush=True)
    elif len(sys.argv) == 5 and sys.argv[1] == "verify-checkout":
        manifest = TOOLS / "manifest.json"
        manifest_hash = verify_sha(manifest, os.environ["E3_MANIFEST_SHA"], "manifest")
        workspace, candidate, controller = (Path(arg).resolve() for arg in sys.argv[2:])
        config = read(manifest)
        files = verify_checkout(workspace, candidate, controller, config)
        materialization = {}
        for tree, names in (
            (workspace, [".github/workflows/release-validation.yaml",
                         *(f".github/optional-e3/{name}" for name in config["files"])]),
            (candidate, list(config["candidate_files"])),
            (controller, list(config["controller_files"])),
        ):
            settings = {}
            for name in ("core.eol", "core.autocrlf"):
                observed = subprocess.run(["git", "-C", str(tree), "config", "--get", name],
                                          capture_output=True, text=True, check=False)
                require(observed.returncode in (0, 1), f"could not inspect {name}: {observed.stderr}")
                settings[name] = observed.stdout.strip() if observed.returncode == 0 else "(unset)"
            materialization[str(tree)] = {"config": settings, "attrs": subprocess.check_output(
                ["git", "-C", str(tree), "check-attr", "text", "eol", "--", *names], text=True).splitlines()}
        print(json.dumps({"event": "CHECKOUT_BYTES_VERIFIED", "manifest": manifest_hash, "files": files,
                          "git_materialization": materialization}), flush=True)
    else:
        require(len(sys.argv) == 5, "expected work, candidate, bundle and controller paths")
        run(*(Path(arg).resolve() for arg in sys.argv[1:]))
