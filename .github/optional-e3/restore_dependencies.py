"""Restore the exact Windows binary inventory before installing the one source exception."""

from concurrent.futures import ThreadPoolExecutor
from datetime import datetime, timezone
import hashlib
import json
import os
import ntpath
from pathlib import Path, PurePosixPath
import re
import runpy
import subprocess
import sys
import tarfile
from zipfile import ZipFile

bound = runpy.run_path(str(Path(__file__).resolve().with_name("dispatch.py")))
require, verify_bundle, verify_sha = (bound[name] for name in ("require", "verify_bundle", "verify_sha"))


acquisition = runpy.run_path(str(Path(__file__).resolve().with_name("dependency-acquisition.py")))
write_json = acquisition["write_json"]


def restore_binaries(index, registry, lib, downloads, evidence):
    per_package = evidence / "package-receipts"
    per_package.mkdir()
    invalid = []
    for name, spec in sorted(index.items()):
        route = spec.get("url", "")
        expected = spec.get("sha256") or ""
        snapshot = (spec.get("route_class") == "snapshot_with_sha256"
                    and re.search(r"/cran/\d{4}-\d{2}-\d{2}/", route))
        content_addressed = (spec.get("route_class") == "content_addressed"
                             and expected in route.split("/")[-1])
        upstream_pak = (name == "pak" and spec.get("route_class") == "pinned_pak_bootstrap"
                        and route == "https://r-lib.github.io/p/pak/stable/mingw32/x86_64/"
                                     f"pak_{registry[name][0]}_R-4-5_x86_64-mingw32.zip")
        immutable = route.startswith("https://") and "/latest/" not in route and (
            snapshot or content_addressed or upstream_pak)
        valid = (re.fullmatch(r"[a-f0-9]{64}", expected) and immutable
                 and spec.get("version") == registry[name][0]
                 and isinstance(spec.get("filesize"), int) and spec["filesize"] > 0
                 and spec.get("digest_basis") and spec.get("expected_built")
                 and spec.get("resolved_url") and re.fullmatch(r"[a-f0-9]{64}", spec.get("file_inventory_sha256", ""))
                 and isinstance(spec.get("native_sha256"), dict))
        if valid:
            continue
        invalid.append(name)
        write_json(per_package / (name + ".json"), dict(package=name,
            expected_sha256=spec.get("sha256"), expected_size=spec.get("filesize"),
            requested_url=route, observed_sha256=None, observed_size=None,
            disposition="UNBOUND_ARTIFACT_CONTRACT"))
    require(not invalid, f"Unbound binary archive contracts ({len(invalid)}): {', '.join(invalid)}")
    limits = acquisition["Limits"](150, 1 << 30)

    def download(name):
        spec = index[name]
        return acquisition["acquire"](name, registry[name], spec, [spec["url"]],
                                      registry, downloads, per_package, limits)

    with ThreadPoolExecutor(max_workers=6) as threads:
        results = list(threads.map(download, sorted(index)))
    failed = [item for item in results if item["disposition"] != "EXACT"]
    write_json(evidence / "windows-binary-dependency-inventory.json", {
        "packages": {item["package"]: item["disposition"] for item in results},
        "transferred_bytes": limits.received, "all_exact": not failed})
    for item in failed:
        attempt = item["attempts"][-1]
        print(json.dumps({"event": "DEPENDENCY_REJECTED", "name": item["package"],
                          "expected_sha256": item["expected_sha256"],
                          "observed_sha256": attempt.get("observed_sha256"),
                          "disposition": item["disposition"],
                          "error": attempt.get("error"),
                          "identity_mismatches": attempt.get("build_issues")}), flush=True)
    require(not failed, f"Exact binary inventory rejected {len(failed)} packages. See package receipts.")
    for item in results:
        name = item["package"]
        archive_path = downloads / item["attempts"][0]["retained_archive"]
        verify_sha(archive_path, index[name]["sha256"], f"{name} before extraction")
        with ZipFile(archive_path) as archive:
            archive.extractall(lib)
        installed = {f"{name}/{relative}": digest for relative, digest in hashed_files(lib / name).items()}
        signature = hashlib.sha256(json.dumps(installed, sort_keys=True, separators=(",", ":")).encode()).hexdigest()
        require(signature == index[name]["file_inventory_sha256"],
                f"installed file inventory differs from the prospective {name} archive")


def unpack_dynamic(archive, destination, spec, provenance):
    verify_sha(archive, spec["archive_sha256"], "dynamic source archive")
    require(archive.stat().st_size == provenance["archive_bytes"], "dynamic source archive size mismatch")
    entries = {item["path"]: item for item in provenance["git_tree_entries"]}
    blobs = {name: item for name, item in entries.items() if item["type"] == "blob"}
    directories = {name for name, item in entries.items() if item["type"] in {"tree", "commit"}}
    for directory in {"", *directories}:
        if directory and entries[directory]["type"] == "commit":
            require(not any(name.startswith(directory + "/") for name in entries),
                    f"unexpected files below excluded gitlink: {directory}")
            continue
        children = [item for name, item in entries.items()
                    if name.rpartition("/")[0] == directory]
        def git_order(item):
            return item["path"].rpartition("/")[2] + ("/" if item["type"] == "tree" else "")
        payload = b"".join(f"{item['mode'].lstrip('0')} {item['path'].rpartition('/')[2]}\0".encode()
                           + bytes.fromhex(item["sha"]) for item in sorted(children, key=git_order))
        git_id = hashlib.sha1(f"tree {len(payload)}\0".encode() + payload).hexdigest()
        require(git_id == (entries[directory]["sha"] if directory else spec["tree"]),
                f"dynamic Git tree digest mismatch: {directory or '/'}")
    require(set(blobs) == set(provenance["file_sha256"]), "dynamic tree inventory incomplete")
    root = "dynamic-" + spec["commit"]
    seen, files, folded = set(), set(), set()
    with tarfile.open(archive, "r:gz") as source:
        for member in source:
            path = PurePosixPath(member.name)
            require(bool(path.parts) and path.parts[0] == root and
                    member.name == path.as_posix() and
                    all(re.fullmatch(r"[A-Za-z0-9_.+() -]+", part) and
                        part not in {".", ".."} and not part.endswith((".", " ")) and
                        not ntpath.isreserved(part) for part in path.parts),
                    f"invalid dynamic source path: {member.name}")
            key = member.name.casefold()
            require(key not in folded, f"duplicate dynamic source path: {member.name}")
            folded.add(key)
            relative = "/".join(path.parts[1:])
            target = destination.joinpath(*path.parts)
            if member.isdir():
                require(not relative or relative in directories,
                        f"unexpected dynamic directory: {relative}")
                target.mkdir(parents=True, exist_ok=True)
                continue
            require(member.isfile() and relative in blobs, f"unexpected dynamic source member: {relative}")
            entry = blobs[relative]
            require(member.size == entry["size"], f"dynamic source member size mismatch: {relative}")
            data = source.extractfile(member).read()
            blob_id = hashlib.sha1(f"blob {len(data)}\0".encode() + data).hexdigest()
            require(blob_id == entry["sha"] and hashlib.sha256(data).hexdigest() == provenance["file_sha256"][relative],
                    f"dynamic source blob mismatch: {relative}")
            files.add(relative)
            seen.add(target)
            target.parent.mkdir(parents=True, exist_ok=True)
            target.write_bytes(data)
    require(files == set(blobs) and {root.casefold(), *(f"{root}/{name}".casefold()
            for name in directories | files)} == folded, "dynamic source tree does not match pinned coverage")
    require({item for item in (destination / root).rglob("*") if item.is_file()} == seen,
            "materialized dynamic source inventory mismatch")
    return destination / root


def restore(packet, lib, downloads, evidence):
    manifest = json.loads((packet / "manifest.json").read_bytes())
    verify_bundle(manifest)
    lock = packet / "dependency-restoration.json"
    verify_sha(lock, manifest["prospective_environment"]["baseline_lock_sha256"], "prospective dependency baseline")
    plan = json.loads(lock.read_bytes())
    require(plan["baseline"] == "PROSPECTIVE_E3_ONLY", "prospective dependency baseline required")
    dynamic = plan["source_only_dynamic"]
    provenance = json.loads((packet / "dynamic-source-provenance.json").read_bytes())
    require(all(dynamic[key] == provenance[key] for key in ("commit", "tree", "archive_sha256")),
            "dynamic source provenance differs from the locked exception")
    index = plan["windows_binaries"]
    distribution = set(plan["from_pinned_r_distribution"])
    require(not (set(index) & distribution) and "dynamic" not in set(index) | distribution and
            set(index) | distribution | {"dynamic"} == set(manifest["required_dependencies"]),
            "dependency inventory not completely bound")
    evidence.mkdir(parents=True, exist_ok=True)
    downloads.mkdir()
    lib.mkdir()

    restore_binaries(index, manifest["required_dependencies"], lib, downloads, evidence)
    source_archive = downloads / "dynamic-source.tar.gz"
    source_receipt = evidence / "dynamic-source-verified.json"
    acquisition_note = {
        "package": "dynamic", "registered_version": dynamic["version"],
        "commit": dynamic["commit"], "tree": dynamic["tree"],
        "requested_url": dynamic["source_url"], "resolved_url": None,
        "expected_sha256": dynamic["archive_sha256"],
        "expected_size": provenance["archive_bytes"],
        "observed_sha256": None, "observed_size": None,
        "complete_response": False, "disposition": "PENDING_SOURCE_VALIDATION"}
    try:
        acquisition["fetch"](dynamic["source_url"], source_archive, acquisition_note,
                             acquisition["Limits"](24, 2 << 20))
        require(acquisition_note["resolved_url"] == dynamic["source_url"], "unexpected dynamic source redirect")
        source = unpack_dynamic(source_archive, downloads, dynamic, provenance)
        fields = acquisition["dcf"]((source / "DESCRIPTION").read_text(encoding="utf-8"))
        require(fields.get("Package") == "dynamic" and fields.get("Version") == dynamic["version"],
                "dynamic source DESCRIPTION identity mismatch")
        acquisition_note.update(disposition="EXACT_SOURCE", materialized_path=str(source),
                                requirements=acquisition["dependencies"](fields,manifest["required_dependencies"]),
                                file_sha256=provenance["file_sha256"])
    except Exception as error:
        acquisition_note.update(disposition="REJECTED_SOURCE", reason=str(error))
        source_archive.unlink(missing_ok=True)
        raise
    finally:
        write_json(source_receipt, acquisition_note)
    print(source, flush=True)


def install_dynamic(packet, lib, downloads, evidence):
    plan = json.loads((packet / "dependency-restoration.json").read_bytes())
    manifest = json.loads((packet / "manifest.json").read_bytes())
    spec = plan["source_only_dynamic"]
    pin = json.loads((packet / "dynamic-source-provenance.json").read_bytes())
    materialized = downloads / ("dynamic-" + spec["commit"])
    require(hashed_files(materialized) == pin["file_sha256"], "materialized dynamic source changed before installation")
    executables = bound["verify_r_executables"](manifest)
    installer = executables["executables"]["r_cmd_frontend"]
    write_json(evidence / "r-executable-binding.json", executables)
    profile = evidence / "empty-install-profile"
    profile.touch(exist_ok=False)
    env = {key: value for key, value in os.environ.items()
           if not any(word in key.upper() for word in ("TOKEN", "API_KEY", "PASSWORD", "SECRET", "BEARER"))}
    empty_site = downloads / "empty-r-site"
    empty_site.mkdir()
    env.update(R_LIBS_USER=str(lib), R_LIBS_SITE=str(empty_site), R_LIBS="", R_PROFILE=str(profile),
               R_PROFILE_USER=str(profile), R_ENVIRON=str(profile), R_ENVIRON_USER=str(profile),
               LC_ALL="C", LANG="C", LC_CTYPE="C", R_KEEP_PKG_SOURCE="yes", _R_INSTALL_TIME_PATCHES_="no",
               OMP_NUM_THREADS="1", OPENBLAS_NUM_THREADS="1", MKL_NUM_THREADS="1")
    env.update(bound["r_process_environment"](executables, env.get("PATH", "")))
    command = [installer["path"], "CMD", "INSTALL", "--no-multiarch", f"--library={lib}", str(materialized)]
    record = {"command": command, "r_exe_sha256": installer["sha256"],
              "utc_started": datetime.now(timezone.utc).isoformat(), "platform": manifest["runtime"],
              "source_commit": spec["commit"], "source_tree": spec["tree"],
              "source_archive_sha256": spec["archive_sha256"], "R_KEEP_PKG_SOURCE": "yes",
              "_R_INSTALL_TIME_PATCHES_": "no"}
    log = evidence / "dynamic-install.log"
    outcome = evidence / "dynamic-install-execution.json"
    try:
        with log.open("xb") as output:
            proc = subprocess.run(command, cwd=downloads, env=env, stdout=output,
                                  stderr=subprocess.STDOUT, timeout=90, check=False)
        record["exit_code"] = proc.returncode
        require(proc.returncode == 0, f"dynamic R CMD INSTALL failed: exit={proc.returncode}")
    finally:
        record["utc_finished"] = datetime.now(timezone.utc).isoformat()
        outcome.write_text(json.dumps(record, indent=2), encoding="utf-8")
        print(log.read_text(encoding="utf-8", errors="replace"), flush=True)
    root = lib / "dynamic"
    description = (root / "DESCRIPTION").read_text(encoding="utf-8")
    fields = dict(re.findall(r"^([A-Za-z.]+):[ \t]*(.+)$", description, flags=re.M))
    require(fields.get("Package") == "dynamic" and fields.get("Version") == "1.1.0"
            and re.match(r"R 4\.5\.3; ; .+; windows$", fields.get("Built", ""))
            and "RemoteSha" not in fields and not (root / "libs").exists(),
            "installed dynamic package version, platform, provenance metadata or native files differ")
    installed = {"description": description, "files": hashed_files(root)}
    (evidence / "dynamic-installed.json").write_text(json.dumps(installed, indent=2), encoding="utf-8")


def hashed_files(root):
    files = {}
    for item in sorted(root.rglob("*")):
        if item.is_file():
            with item.open("rb") as stream:
                files[item.relative_to(root).as_posix()] = hashlib.file_digest(stream, "sha256").hexdigest()
    return files


if __name__ == "__main__":
    packet = Path(__file__).resolve().parent
    verify_sha(packet / "manifest.json", os.environ["E3_MANIFEST_SHA"], "approved dependency manifest")
    manifest = json.loads((packet / "manifest.json").read_bytes())
    verify_bundle(manifest)
    mode, *args = sys.argv[1:]
    require(mode in {"restore", "install-dynamic"} and len(args) == 3,
            "unexpected dependency restoration command")
    operation = restore if mode == "restore" else install_dynamic
    operation(packet, *(Path(x).resolve() for x in args))
