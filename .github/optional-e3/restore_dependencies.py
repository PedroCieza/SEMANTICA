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
import stat
import subprocess
import sys
import tarfile
import urllib.request
from zipfile import ZipFile

bound = runpy.run_path(str(Path(__file__).resolve().with_name("dispatch.py")))
require, verify_bundle, verify_sha = (bound[name] for name in ("require", "verify_bundle", "verify_sha"))


def verify_zip(path, name, expected):
    with ZipFile(path) as archive:
        found = set()
        expanded = 0
        for entry in archive.infolist():
            leaf = PurePosixPath(entry.filename)
            require(bool(leaf.parts) and leaf.parts[0] == name and not leaf.is_absolute()
                    and ".." not in leaf.parts and "\\" not in entry.filename and ":" not in entry.filename
                    and not stat.S_ISLNK(entry.external_attr >> 16), f"unsafe member: {entry.filename}")
            folded = "/".join(p.casefold().rstrip(". ") for p in leaf.parts)
            require(folded not in found, f"duplicate path: {entry.filename}")
            found.add(folded)
            expanded += entry.file_size
            require(expanded <= 512 << 20, f"binary {name} exceeds extraction bound")
        description = archive.read(name + "/DESCRIPTION").decode("latin1")
    fields = dict(re.findall(r"^([A-Za-z.]+):[ \t]*(.+)$", description, flags=re.M))
    built = re.match(r"R (\d+\.\d+\.\d+);.*\bwindows\b", fields.get("Built", ""), re.I)
    require(fields.get("Package") == name and fields.get("Version") == expected[0]
            and built is not None and built.group(1) == expected[1],
            f"binary package version/build mismatch: {name}: {fields.get('Version')} {fields.get('Built')}")
    return fields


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
    plan = json.loads((packet / "dependency-restoration.json").read_bytes())
    dynamic = plan["source_only_dynamic"]
    provenance = json.loads((packet / "dynamic-source-provenance.json").read_bytes())
    require(all(dynamic[key] == provenance[key] for key in ("commit", "tree", "archive_sha256")),
            "dynamic source provenance differs from the locked exception")
    index = plan["windows_binaries"]
    distribution = set(plan["from_pinned_r_distribution"])
    require(not (set(index) & distribution) and "dynamic" not in set(index) | distribution and
            set(index) | distribution | {"dynamic"} == set(manifest["required_dependencies"]),
            "dependency inventory not completely bound")
    evidence.mkdir(parents=True)
    downloads.mkdir()
    lib.mkdir()

    def download(item):
        name, spec = item
        url = spec["url"]
        require(url.startswith(("https://packagemanager.posit.co/", "https://r-lib.github.io/")),
                f"unexpected binary location: {name}")
        path = downloads / (name + ".zip")
        digest = hashlib.sha256()
        with urllib.request.urlopen(url, timeout=24) as response, path.open("xb") as file:
            require(response.geturl().startswith("https://"), f"unsafe binary redirect: {name}")
            size = 0
            while chunk := response.read(1 << 20):
                size += len(chunk)
                require(size <= 128 << 20, f"dependency exceeds transport bound: {name}")
                file.write(chunk)
                digest.update(chunk)
        require(not spec["sha256"] or digest.hexdigest() == spec["sha256"], f"locked binary hash changed: {name}")
        fields = verify_zip(path, name, manifest["required_dependencies"][name])
        require(not spec.get("full_built_when_logged") or fields["Built"] == spec["full_built_when_logged"],
                f"locked full Windows build identity changed: {name}")
        return name, path, digest.hexdigest(), fields["Built"]

    with ThreadPoolExecutor(max_workers=6) as threads:
        verified = list(threads.map(download, sorted(index.items())))
    for _, path, _, _ in verified:
        with ZipFile(path) as archive:
            archive.extractall(lib)
    (evidence / "windows-binary-dependency-inventory.json").write_text(
        json.dumps({name: {"sha256": digest, "built": built} for name, _, digest, built in verified}, indent=2),
        encoding="utf-8")
    source_archive = downloads / "dynamic-source.tar.gz"
    with urllib.request.urlopen(dynamic["source_url"], timeout=24) as response:
        require(response.geturl() == dynamic["source_url"], "unexpected dynamic source redirect")
        data = response.read(provenance["archive_bytes"] + 1)
    require(len(data) == provenance["archive_bytes"], "dynamic source response size mismatch")
    source_archive.write_bytes(data)
    source = unpack_dynamic(source_archive, downloads, dynamic, provenance)
    (evidence / "dynamic-source-verified.json").write_text(json.dumps({
        "url": dynamic["source_url"], "commit": dynamic["commit"], "tree": dynamic["tree"],
        "archive_sha256": dynamic["archive_sha256"], "file_sha256": provenance["file_sha256"],
        "materialized_path": str(source)}, indent=2), encoding="utf-8")
    print(source, flush=True)


def install_dynamic(packet, lib, downloads, evidence, r_exe):
    plan = json.loads((packet / "dependency-restoration.json").read_bytes())
    manifest = json.loads((packet / "manifest.json").read_bytes())
    spec = plan["source_only_dynamic"]
    pin = json.loads((packet / "dynamic-source-provenance.json").read_bytes())
    materialized = downloads / ("dynamic-" + spec["commit"])
    require(hashed_files(materialized) == pin["file_sha256"], "materialized dynamic source changed before installation")
    verify_sha(r_exe, manifest["r_distribution_binary_sha256"]["r.exe"], "source installer R.exe")
    profile = evidence / "empty-install-profile"
    profile.touch(exist_ok=False)
    env = {key: value for key, value in os.environ.items()
           if not any(word in key.upper() for word in ("TOKEN", "API_KEY", "PASSWORD", "SECRET", "BEARER"))}
    env.update(R_LIBS_USER=str(lib), R_LIBS_SITE="", R_LIBS="", R_PROFILE=str(profile),
               R_PROFILE_USER=str(profile), R_ENVIRON=str(profile), R_ENVIRON_USER=str(profile),
               LC_ALL="C", LANG="C", LC_CTYPE="C", R_KEEP_PKG_SOURCE="yes", _R_INSTALL_TIME_PATCHES_="no",
               OMP_NUM_THREADS="1", OPENBLAS_NUM_THREADS="1", MKL_NUM_THREADS="1")
    command = [str(r_exe), "CMD", "INSTALL", "--no-multiarch", f"--library={lib}", str(materialized)]
    record = {"command": command, "r_exe_sha256": manifest["r_distribution_binary_sha256"]["r.exe"],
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
    require(mode in {"restore", "install-dynamic"} and len(args) == (3 if mode == "restore" else 4),
            "unexpected dependency restoration command")
    operation = restore if mode == "restore" else install_dynamic
    operation(packet, *(Path(x).resolve() for x in args))
