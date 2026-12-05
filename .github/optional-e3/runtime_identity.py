"""Validate the worker's Windows process-module evidence against the live files."""

import hashlib
import json
import os
import re
from pathlib import Path


ROLES = {"executable", "r.dll", "rblas.dll", "rlapack.dll", "lapack.dll"}
THREADS = ("OMP_NUM_THREADS", "OPENBLAS_NUM_THREADS", "MKL_NUM_THREADS")


def require(test, message):
    if not test:
        raise RuntimeError("Windows numerical identity: " + message)


def validate(path, expected=None):
    evidence = json.loads(path.read_bytes())
    binding, inventory = evidence["binding"], evidence["loaded_paths"]
    require(type(evidence["pid"]) is int and evidence["pid"] > 0, "invalid process ID")
    require(binding["platform"] == "x86_64-w64-mingw32" and binding["crt"] == "ucrt"
            and binding["r_version"] == "4.5.3", "unregistered R build")
    require(isinstance(binding["raw_blas"], str) and isinstance(binding["raw_lapack_library"], str),
            "raw metadata fields missing")
    require(re.fullmatch(r"\d+\.\d+\.\d+", binding["lapack_version"]) is not None,
            "missing or malformed La_version")
    require(binding["matprod"] in ("default", "internal", "blas", "default.simd"), "unknown matprod")
    require(all(binding["thread_environment"].get(variable) == "1" for variable in THREADS),
            "configured thread limits differ")
    roles = binding["roles"]
    require(set(roles) == ROLES, "missing executable or loaded R, BLAS or LAPACK module")
    require(isinstance(inventory, list) and all(isinstance(item, str) and item for item in inventory),
            "invalid loaded-module inventory")
    loaded = {os.path.normcase(os.path.normpath(item)) for item in inventory}
    for role, entry in roles.items():
        name = Path(entry["path"]).name.lower()
        require(name in ("r.exe", "rscript.exe", "rterm.exe") if role == "executable" else name == role,
                f"incorrect process-module name for {role}: {name}")
    entries = list(roles.values()) + binding["additional_numerical_modules"]
    require(len({os.path.normcase(item["path"]) for item in entries}) == len(entries), "duplicate module paths")
    for entry in entries:
        binary = Path(entry["path"])
        digest = entry["sha256"]
        require(binary.is_absolute() and os.path.normcase(os.path.normpath(binary)) in loaded,
                f"module is not in the live process inventory: {binary}")
        require(re.fullmatch("[a-f0-9]{64}", digest) is not None, f"invalid digest for {binary}")
        if binary.is_file():
            with binary.open("rb") as stream:
                observed = hashlib.file_digest(stream, "sha256").hexdigest()
        else:
            observed = "MISSING"
        require(digest == observed, f"{binary} SHA-256 mismatch: expected={digest} observed={observed}")
    if expected is not None:
        require(expected == binding, "worker executable, numerical backend or settings differ from qualification")
    return binding
