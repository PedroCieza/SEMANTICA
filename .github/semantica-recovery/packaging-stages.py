"""Build once from verified Git blobs and preserve the screened package archive."""

import hashlib
from io import BytesIO
import json
from pathlib import Path, PurePosixPath
import shutil
import subprocess
import tarfile


CANDIDATE = "2f8ada4084d330ade6805537c26afb95338d246b"
TREE = "ca696a1fc8ba655d3569652129085f2d535706bd"
PACKAGE_ROOTS = (".Rbuildignore", "DESCRIPTION", "LICENSE", "NAMESPACE", "NEWS.md",
                 "README.md", "R", "inst", "man", "tests", "vignettes")
FORBIDDEN = {".git", ".github", ".env", ".renviron", ".credentials", "credentials",
             ".cache", "cache", "semantica_runs", "simulation_results", "semantica_embedding_cache"}
SENSITIVE_SUFFIXES = {".key", ".pem", ".pfx", ".p12", ".xlsx", ".parquet"}
ARCHIVE_NAME = "SEMANTICA_0.2.1.tar.gz"


def sha(path):
    with path.open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").hexdigest()


def write(path, data):
    with path.open("x", encoding="utf-8") as stream:
        json.dump(data, stream, indent=2)
        stream.write("\n")


def git(candidate, *args):
    return subprocess.check_output(["git", "--no-optional-locks", "-c", "core.autocrlf=false",
                                    "-C", str(candidate), *args])


def checked(cwd, *args):
    subprocess.run([str(arg) for arg in args], cwd=cwd, check=True)


def package_path(name):
    path = PurePosixPath(name)
    if (not path.parts or path.is_absolute() or "\\" in name or ":" in name or
            any(part in {".", ".."} or part.lower() in FORBIDDEN for part in path.parts) or
            path.suffix.lower() in SENSITIVE_SUFFIXES):
        raise ValueError(f"Forbidden archive member: {name}")
    return path


def export_source(candidate, source, evidence):
    assert git(candidate, "rev-parse", "HEAD").decode().strip() == CANDIDATE
    assert git(candidate, "rev-parse", "HEAD^{tree}").decode().strip() == TREE
    selected = {}
    for entry in git(candidate, "ls-tree", "-rz", CANDIDATE, "--", *PACKAGE_ROOTS).split(b"\0"):
        if not entry:
            continue
        metadata, name = entry.split(b"\t", 1)
        mode, kind, blob = metadata.decode().split()
        path = package_path(name.decode("utf-8"))
        assert kind == "blob" and mode in {"100644", "100755"}
        selected[path.as_posix()] = (mode, blob)
    assert {PurePosixPath(name).parts[0] for name in selected} == set(PACKAGE_ROOTS)
    requests = "".join(blob + "\n" for _, blob in selected.values()).encode("ascii")
    raw = subprocess.check_output(["git", "--no-optional-locks", "-C", str(candidate),
                                   "cat-file", "--batch"], input=requests)
    source.mkdir()
    inventory = {}
    folded = set()
    with BytesIO(raw) as stream:
        for name, (mode, blob) in selected.items():
            path = package_path(name)
            assert name.casefold() not in folded
            folded.add(name.casefold())
            actual, kind, size = stream.readline().decode("ascii").split()
            assert actual == blob and kind == "blob"
            data = stream.read(int(size))
            assert stream.read(1) == b"\n"
            assert hashlib.sha1(b"blob " + str(len(data)).encode() + b"\0" + data).hexdigest() == blob
            target = source.joinpath(*path.parts)
            target.parent.mkdir(parents=True, exist_ok=True)
            target.write_bytes(data)
            assert sha(target) == hashlib.sha256(data).hexdigest()
            inventory[name] = {"mode": mode, "git_blob": blob, "sha256": sha(target)}
        assert not stream.read(1)
    assert set(inventory) == set(selected)
    write(evidence, {"commit": CANDIDATE, "tree": TREE, "selected_roots": PACKAGE_ROOTS,
                     "files": inventory, "verified_file_count": len(inventory)})
    return inventory


def inspect_archive(archive, source_inventory):
    stems = {PurePosixPath(name).stem for name in source_inventory
             if name.startswith("vignettes/") and name.endswith(".Rmd")}
    assert len(stems) == 10
    rendered = {f"inst/doc/{stem}.html" for stem in stems}
    generated = {f"inst/doc/{stem}.{ext}" for stem in stems for ext in ("html", "Rmd", "R")}
    permitted = set(source_inventory) | generated | {"MD5", "build/partial.rdb", "build/vignette.rds"}
    found = {}
    folded = set()
    with tarfile.open(archive, "r:gz") as package:
        for member in package:
            path = package_path(member.name)
            assert path.parts[0] == "SEMANTICA"
            if member.isdir():
                continue
            relative = PurePosixPath(*path.parts[1:]).as_posix()
            assert member.isreg() and relative.casefold() not in folded and relative in permitted
            folded.add(relative.casefold())
            with package.extractfile(member) as stream:
                digest = hashlib.file_digest(stream, "sha256").hexdigest()
            found[relative] = {"bytes": member.size, "sha256": digest}
    assert {"DESCRIPTION", "NAMESPACE", "LICENSE"} <= found.keys()
    return found, rendered


def verified_archive(work):
    build = json.loads((work / "results/PKG.build-observation.json").read_text(encoding="utf-8"))
    archive = work / "preserved-package" / ARCHIVE_NAME
    assert all(build["predicates"].values()) and sha(archive) == build["archive_sha256"]
    return archive, build["archive_sha256"]


def execute(task, work, candidate, r, rs, tools):
    artifacts = work / "artifacts"
    artifacts.mkdir(exist_ok=True)
    results = work / "results"
    observation = results / (task + "-observation.json")
    library = artifacts / "candidate-library"
    if task == "PKG.build":
        source = work / "exported-source" / "SEMANTICA"
        source.parent.mkdir()
        files = export_source(candidate, source, results / "package-source-inventory.json")
        dependencies = results / "package-dependencies.tsv"
        check = ('stopifnot(requireNamespace("knitr", quietly=TRUE), '
                 'requireNamespace("rmarkdown", quietly=TRUE), rmarkdown::pandoc_available()); '
                 'cat("knitr", as.character(packageVersion("knitr")), "rmarkdown", '
                 'as.character(packageVersion("rmarkdown")), "pandoc", '
                 'as.character(rmarkdown::pandoc_version()), "\\n"); '
                 'x <- installed.packages(noCache=TRUE)[,c("Package","Version","LibPath"),drop=FALSE]; '
                 'write.table(x[do.call(order, as.data.frame(x)),], file=commandArgs(TRUE)[1], '
                 'row.names=FALSE, sep="\\t", quote=FALSE)')
        checked(work, rs, "--vanilla", "-e", check, dependencies)
        checked(artifacts, r, "CMD", "build", source)
        archive = artifacts / ARCHIVE_NAME
        digest = sha(archive)
        inventory, rendered = inspect_archive(archive, files)
        rendered_ok = all(name in inventory and inventory[name]["bytes"] > 0 for name in rendered)
        preserved = work / "preserved-package"
        preserved.mkdir()
        copy = preserved / ARCHIVE_NAME
        shutil.copyfile(archive, copy)
        assert sha(copy) == digest
        write(results / "package-archive-inventory.json", inventory)
        write(observation, {"commit": CANDIDATE, "tree": TREE, "archive_sha256": digest,
            "command": ["R.exe", "CMD", "build", str(source)], "dependency_inventory_sha256": sha(dependencies),
            "predicates": {"exact_clean_export": True, "permitted_archive_inventory": True,
                           "rendered_vignettes_present": rendered_ok, "archive_preserved": True},
            "required_vignettes": sorted(rendered), "missing_vignettes": sorted(rendered - inventory.keys())})
    elif task == "PKG.install":
        archive, digest = verified_archive(work)
        library.mkdir()
        checked(artifacts, r, "CMD", "INSTALL", "--library=" + str(library), archive)
        exports = artifacts / "candidate-exports.txt"
        checked(work, rs, "--vanilla", tools / "installed_identity.R", library, exports)
        write(observation, {"archive_sha256": digest, "commit": CANDIDATE,
            "predicates": {"archive_unchanged": sha(archive) == digest, "library_identity": True,
                           "installed_exports": exports.read_text().splitlines() ==
                           (tools / "baseline-exports.txt").read_text().splitlines()}})
    elif task == "PKG.reference-n":
        archive, digest = verified_archive(work)
        proof = json.loads((results / "PKG.install-observation.json").read_text(encoding="utf-8"))
        assert proof["archive_sha256"] == digest and all(proof["predicates"].values())
        out = work / "reference-n" / "installed"
        out.mkdir(parents=True)
        with (out / "coordinator.log").open("xb") as log:
            code = subprocess.run([str(rs), "--vanilla", str(tools / "diagnose-reference-n.R"),
                "installed", str(candidate), str(library), str(out)], cwd=work, stdout=log,
                stderr=subprocess.STDOUT).returncode
        receipt = out / "diagnostic-events.jsonl"
        events = [json.loads(line) for line in receipt.read_text(encoding="utf-8").splitlines()] if receipt.is_file() else []
        passed = any(item["stage"] == "terminal" and item["data"] == {"passed": True, "mode": "installed"} for item in events)
        write(observation, {"archive_sha256": digest, "exit_code": code,
            "predicates": {"installed_targeted_reference_n": code == 0 and passed,
                           "archive_unchanged": sha(archive) == digest}})
    else:
        raise ValueError(task)
