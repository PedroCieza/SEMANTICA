"""Derive a Windows binary from the preserved qualified archive exactly once."""

import csv
import hashlib
import json
import os
from pathlib import Path, PurePosixPath
import stat
import subprocess
import zipfile


CANDIDATE = "2f8ada4084d330ade6805537c26afb95338d246b"
SOURCE_SHA256 = "d5539ec1e78c27fade9b1d3f07fd324b33830ddeb5aa42cb1e9b1cfcf33dc041"


def sha(path):
    with path.open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").hexdigest()


def zip_inventory(path):
    result = {}
    seen = set()
    forbidden = {".git", ".github", ".credentials", ".env", ".renviron", "semantica_runs", "simulation_results"}
    with zipfile.ZipFile(path) as archive:
        for entry in archive.infolist():
            member = PurePosixPath(entry.filename)
            assert not member.is_absolute() and member.parts[0] == "SEMANTICA"
            assert "\\" not in entry.filename and ":" not in entry.filename
            assert not any(part.casefold() in forbidden or part == ".." for part in member.parts)
            assert not stat.S_ISLNK(entry.external_attr >> 16)
            if entry.is_dir():
                continue
            name = PurePosixPath(*member.parts[1:]).as_posix()
            assert name != "." and name.casefold() not in seen
            seen.add(name.casefold())
            with archive.open(entry) as stream:
                result[name] = hashlib.file_digest(stream, "sha256").hexdigest()
    assert {"DESCRIPTION", "NAMESPACE", "R/SEMANTICA.rdb", "R/SEMANTICA.rdx", "Meta/package.rds"} <= result.keys()
    assert len([path for path in result if path.startswith("doc/") and path.endswith(".html")]) >= 10
    return result


def execute(work, candidate, r, rs, tools):
    source = work / "qualified-source/SEMANTICA_0.2.1.tar.gz"
    assert sha(source) == SOURCE_SHA256
    library = work / "isolated-binary-build"
    library.mkdir()
    delivery = work / "binary-delivery"
    delivery.mkdir()
    results = work / "results"
    runtime = results / "binary-runtime.tsv"
    deps = results / "binary-dependencies.tsv"

    def checked(cwd, *args):
        subprocess.run([str(arg) for arg in args], cwd=cwd, check=True)

    checked(work, rs, "--vanilla", tools / "binary-runtime.R", results, candidate / "DESCRIPTION")
    command = [str(r), "CMD", "INSTALL", "--build", "--library=" + str(library), str(source)]
    checked(delivery, *command)
    archive, = delivery.glob("*.zip")
    assert archive.name == "SEMANTICA_0.2.1.zip"
    inventory = zip_inventory(archive)
    installed = library / "SEMANTICA"
    assert inventory == {file.relative_to(installed).as_posix(): sha(file)
                         for file in installed.rglob("*") if file.is_file()}
    exports = results / "binary-exports.txt"
    checked(work, rs, "--vanilla", tools / "installed_identity.R", library, exports)
    assert exports.read_text().splitlines() == (tools / "baseline-exports.txt").read_text().splitlines()
    assert sha(source) == SOURCE_SHA256
    with runtime.open(newline="", encoding="ascii") as stream:
        runtime_fields = {row["key"]: row["value"] for row in csv.DictReader(stream, delimiter="\t")}
    proof = {"source_archive_sha256": SOURCE_SHA256, "production_commit": CANDIDATE,
             "workflow_commit": os.environ["GITHUB_SHA"], "hosted_run_id": int(os.environ["GITHUB_RUN_ID"]),
             "r_runtime": runtime_fields, "command": command, "byte_compile": "native default",
             "binary_sha256": sha(archive), "binary_inventory": inventory, "exports_sha256": sha(exports),
             "hosted_dependency_inventory_sha256": sha(deps), "released": False,
             "predicates": {"exact_source_archive": True, "windows_binary_screened": True,
                            "binary_matches_installed_tree": True, "isolated_134_exports": True}}
    for path in (delivery / "binary-provenance.json", results / "BIN.derive-observation.json"):
        with path.open("x", encoding="utf-8") as stream:
            json.dump(proof, stream, indent=2)
            stream.write("\n")
