"""Bind the approved reference-N stages to the existing Windows launcher."""
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess

CANDIDATE = "2f8ada4084d330ade6805537c26afb95338d246b"
R_TREE = "c0229ff2a11b1dea1012f7bcc6aae6c983292b70"


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def write(path, value):
    with path.open("x", encoding="utf-8") as stream:
        json.dump(value, stream, indent=2)
        stream.write("\n")


def checked(command, cwd):
    subprocess.run([str(value) for value in command], cwd=cwd, check=True)


def tested_route(source_dir):
    """Allow the alternate route only for an identified source-loader failure."""
    records = [json.loads(line) for line in
               (source_dir / "diagnostic-events.jsonl").read_text(encoding="utf-8").splitlines()]
    first = next((record["data"] for record in records if record["stage"] == "exception"), {})
    coordinator = next((record["data"]["identity"] for record in records
                        if record["stage"] == "coordinator"), {})
    # Missing helpers, connection errors and failed observer RPCs are ambiguous.
    signature = re.search(r"(?:pkgload|load_all|load_code)", first.get("message", ""), re.I)
    stack = "\n".join(first.get("stack") or [])
    if signature and coordinator.get("semantica_loaded") and "SEMANTICA" in first["message"]:
        if first["operation"] in {"native-worker-export", "parallel-dispatch-before-fallback"}:
            if "pkgload" in stack or "checkForRemoteErrors" in stack:
                return "installed"
    return None


def execute(task, work, candidate, r, rs, tools):
    artifacts = work / "artifacts"
    library = artifacts / "candidate-library"
    results = work / "results"
    diagnostic = work / "reference-n"
    artifacts.mkdir(exist_ok=True)
    library.mkdir(exist_ok=True)
    diagnostic.mkdir(exist_ok=True)
    observation = results / (task + "-observation.json")

    def adapter(mode, permissible=(0,)):
        destination = diagnostic / mode
        destination.mkdir()
        with (destination / "coordinator.log").open("xb") as log:
            code = subprocess.run([str(rs), "--vanilla", str(tools / "diagnose-reference-n.R"),
                mode, str(candidate), str(library), str(destination)], cwd=work,
                stdout=log, stderr=subprocess.STDOUT).returncode
        value = destination / "diagnostic-events.jsonl"
        events = [json.loads(line) for line in value.read_text(encoding="utf-8").splitlines()] if value.is_file() else []
        terminal = next((line["data"] for line in events if line["stage"] == "terminal"), {})
        return code in permissible and terminal.get("passed") is True, code, terminal

    if task == "RN.smoke":
        passed, code, terminal = adapter("smoke")
        write(observation, {"predicates": {"loopback_workers": passed}, "exit_code": code,
                            "terminal": terminal})
    elif task == "RN.build":
        checked([r, "CMD", "build", "--no-build-vignettes", candidate], artifacts)
        archive, = artifacts.glob("SEMANTICA_*.tar.gz")
        sha = digest(archive)
        checked([r, "CMD", "INSTALL", "--library=" + str(library), archive], artifacts)
        exports = artifacts / "candidate-exports.txt"
        checked([rs, "--vanilla", tools / "installed_identity.R", library, exports], work)
        write(observation, {"predicates": {"archive_unchanged": digest(archive) == sha,
            "installed_exports": exports.read_text().splitlines() ==
            (tools / "baseline-exports.txt").read_text().splitlines()},
            "archive_sha256": sha, "commit": CANDIDATE, "r_tree": R_TREE})
    elif task == "RN.diagnose":
        source_passed, source_code, source_result = adapter("source", (0, 1))
        installed_passed, installed_code, installed_result = adapter("installed")
        route = tested_route(diagnostic / "source") if not source_passed and source_code == 1 and (
            source_result.get("passed") is False) else None
        source_inventory = (diagnostic / "source" / "dependency-inventory.tsv")
        installed_inventory = (diagnostic / "installed" / "dependency-inventory.tsv")
        same_dependencies = source_inventory.is_file() and installed_inventory.is_file() and (
            source_inventory.read_bytes() == installed_inventory.read_bytes())
        clean_controls = False
        controls = {}
        if installed_passed and same_dependencies:
            for control in ("fallback", "isolated-n", "study-settings"):
                passed, code, terminal = adapter(control)
                controls[control] = {"passed": passed, "code": code, "terminal": terminal}
                if not passed:
                    break
            clean_controls = len(controls) == 3 and all(value["passed"] for value in controls.values())
        write(observation, {"predicates": {"installed_targeted": installed_passed,
            "same_dependency_versions_and_paths": same_dependencies,
            "diagnostic_controls": clean_controls, "attributable_source_loading_failure": route == "installed"},
            "source_exit": source_code, "source_terminal": source_result,
            "installed_exit": installed_code, "installed_terminal": installed_result,
            "controls": controls, "route": route})
    elif task == "RN.controls":
        build = json.loads((results / "RN.build-observation.json").read_text())
        archive, = artifacts.glob("SEMANTICA_*.tar.gz")
        archive_sha = digest(archive)
        assert archive_sha == build["archive_sha256"] and all(build["predicates"].values())
        controls = {}
        for control in ("fallback", "isolated-n", "study-settings"):
            passed, code, terminal = adapter(control)
            controls[control] = {"passed": passed, "code": code, "terminal": terminal}
            if not passed:
                break
        complete = len(controls) == 3 and all(value["passed"] for value in controls.values())
        inventory = diagnostic / "fallback" / "dependency-inventory.tsv"
        dependency_sha = digest(inventory) if inventory.is_file() else None
        receipt_reused = (archive_sha == "50415bd58f50a18e2670aa111ef0a3b80fe26955d6ed61c990285a722fd523be" and
                          dependency_sha == "11627d2440071192e7ef8a2dda073adcdb11f933e5e0746b337b6b94104cb492")
        installed_targeted = receipt_reused
        if complete and not receipt_reused:
            installed_targeted, code, terminal = adapter("installed")
            controls["installed"] = {"passed": installed_targeted, "code": code, "terminal": terminal}
        write(observation, {"predicates": {"diagnostic_controls": complete,
            "installed_targeted": installed_targeted},
            "installed_targeted_receipt_reused_from_47253072772": receipt_reused,
            "archive_sha256": archive_sha, "dependency_inventory_sha256": dependency_sha,
            "controls": controls})
    elif task == "RN.focused":
        gates = json.loads((results / "RN.controls-observation.json").read_text())["predicates"]
        assert all(gates.values())
        files = json.loads((tools / "focused-tests.json").read_text())
        library_paths = [str(library), os.environ.get("R_LIBS")]
        os.environ["R_LIBS"] = os.pathsep.join(path for path in library_paths if path)
        checked([rs, "--vanilla", tools / "06_native_regression.R", "source", candidate,
                 library, observation, *files], work)
    else:
        raise ValueError(task)
