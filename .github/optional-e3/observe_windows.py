"""Observe a live x64 Windows worker through PSAPI, without a shell."""

import ctypes as c
from ctypes import wintypes as w
import hashlib
import json
import os
import runpy
from pathlib import Path
import re
import struct
import sys


def sha(path):
    with Path(path).open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").hexdigest()


def observe(pid):
    if sys.platform != "win32" or c.sizeof(c.c_void_p) != 8:
        raise RuntimeError("The module observer requires native x64 Windows Python")
    kernel = c.WinDLL("kernel32", use_last_error=True)
    psapi = c.WinDLL("psapi", use_last_error=True)

    def bind(lib, name, restype, *argtypes):
        call = getattr(lib, name)
        call.restype, call.argtypes = restype, argtypes
        return call

    def checked(value, action):
        if not value:
            raise OSError(c.get_last_error(), action)
        return value

    open_process = bind(kernel, "OpenProcess", w.HANDLE, w.DWORD, w.BOOL, w.DWORD)
    close = bind(kernel, "CloseHandle", w.BOOL, w.HANDLE)
    machine = bind(kernel, "IsWow64Process2", w.BOOL, w.HANDLE, c.POINTER(w.WORD), c.POINTER(w.WORD))
    times = bind(kernel, "GetProcessTimes", w.BOOL, w.HANDLE, *([c.POINTER(w.FILETIME)] * 4))
    enumerate_modules = bind(psapi, "EnumProcessModulesEx", w.BOOL, w.HANDLE,
                             c.POINTER(w.HMODULE), w.DWORD, c.POINTER(w.DWORD), w.DWORD)
    filename = bind(psapi, "GetModuleFileNameExW", w.DWORD, w.HANDLE, w.HMODULE, w.LPWSTR, w.DWORD)
    handle = checked(open_process(0x0410, False, pid), f"OpenProcess({pid})")
    try:
        process_machine, native_machine = w.WORD(), w.WORD()
        checked(machine(handle, c.byref(process_machine), c.byref(native_machine)), "IsWow64Process2")
        if (process_machine.value, native_machine.value) != (0, 0x8664):
            raise RuntimeError("Observed worker is not a native Windows x64 process")

        def lifetime():
            values = [w.FILETIME() for _ in range(4)]
            checked(times(handle, *(c.byref(item) for item in values)), "GetProcessTimes")
            if values[1].dwHighDateTime or values[1].dwLowDateTime:
                raise RuntimeError("Target process exited during module observation")
            return str(values[0].dwHighDateTime << 32 | values[0].dwLowDateTime)

        creation = lifetime()

        def module_path(module):
            for size in (1024, 4096, 16384, 32768):
                path = c.create_unicode_buffer(size)
                length = checked(filename(handle, module, path, size), "GetModuleFileNameExW")
                if length < size - 1:
                    return str(Path(path.value).resolve(strict=True))
            raise RuntimeError("Windows module filename exceeded observer bound")

        def module_paths():
            count = 128
            for _ in range(8):
                modules = (w.HMODULE * count)()
                used = w.DWORD()
                checked(enumerate_modules(handle, modules, c.sizeof(modules), c.byref(used), 0x03),
                        "EnumProcessModulesEx")
                if used.value <= c.sizeof(modules):
                    if not used.value or used.value % c.sizeof(w.HMODULE):
                        raise RuntimeError("Invalid Windows module enumeration length")
                    return sorted({module_path(module) for module in modules[:used.value // c.sizeof(w.HMODULE)]},
                                  key=str.lower)
                count = used.value // c.sizeof(w.HMODULE) + 32
            raise RuntimeError("Windows module inventory did not fit observer bound")

        image, paths = module_path(None), module_paths()
        if image.lower() not in {p.lower() for p in paths}:
            raise RuntimeError("Main executable absent from loaded modules")
        numerical = [p for p in paths if re.search(
            r"blas|lapack|mkl|blis|atlas|libgomp|libiomp|vcomp|libomp|winpthread|libgfortran",
            Path(p).name, re.I)]
        files = {p: sha(p) for p in paths if p == image or Path(p).name.lower() == "r.dll" or p in numerical}
        if module_paths() != paths or lifetime() != creation:
            raise RuntimeError("Process or loaded module inventory changed during measurement")
        return {"pid": pid, "creation_filetime": creation, "image": image, "loaded_paths": paths,
                "sha256": files, "architecture": "AMD64"}
    finally:
        close(handle)


def imports(path):
    """Read the standard PE import table to identify required R numerical edges."""
    data = Path(path).read_bytes()
    if data[:2] != b"MZ":
        raise ValueError("Missing DOS header")
    pe, = struct.unpack_from("<I", data, 60)
    if data[pe:pe+4] != b"PE\0\0":
        raise ValueError("Missing PE header")
    machine, sections = struct.unpack_from("<HH", data, pe + 4)
    optional_size, = struct.unpack_from("<H", data, pe + 20)
    optional = pe + 24
    if machine != 0x8664 or struct.unpack_from("<H", data, optional)[0] != 0x20B or optional_size < 128:
        raise ValueError("Expected an AMD64 PE32+ module")
    rva, size = struct.unpack_from("<II", data, optional + 120)
    if not rva or size < 20:
        raise ValueError("PE import table missing")
    sections = [struct.unpack_from("<IIII", data, optional + optional_size + 40*i + 8) for i in range(sections)]

    def offset(address):
        for _, virtual, raw_size, raw in sections:
            if virtual <= address < virtual + raw_size:
                return raw + address - virtual
        raise ValueError("PE import RVA out of range")

    names = []
    for address in range(rva, rva + size - 19, 20):
        row = struct.unpack_from("<IIIII", data, offset(address))
        if not any(row):
            return sorted(set(names))
        start = offset(row[3])
        end = data.index(b"\0", start, start + 260)
        names.append(data[start:end].decode("ascii").lower())
    raise ValueError("Unterminated PE import table")


def r_binding(observed, home):
    image = observed["image"]
    root = Path(home).resolve()
    if Path(image).name.lower() not in ("r.exe", "rterm.exe", "rscript.exe") or not Path(image).is_relative_to(root):
        raise RuntimeError("Observed executable is not the registered R installation")
    paths = observed["loaded_paths"]

    def path_for(name):
        matches = [p for p in paths if Path(p).name.lower() == name]
        if len(matches) != 1 or matches[0] not in observed["sha256"]:
            raise RuntimeError(f"Missing or ambiguous loaded module: {name}")
        return matches[0]

    runtime, adapter = path_for("r.dll"), path_for("lapack.dll")
    if not all(Path(path).is_relative_to(root) for path in (runtime, adapter)):
        raise RuntimeError("R runtime or LAPACK adapter is outside the registered installation")
    edges = {name: imports(path) for name, path in (("r.dll", runtime), ("lapack.dll", adapter))}
    if "rblas.dll" not in edges["r.dll"] or "rlapack.dll" not in edges["lapack.dll"]:
        raise RuntimeError(f"R numerical import edges differ: {edges}")
    paths_by_role = {"executable": image, "r.dll": runtime, "lapack.dll": adapter,
                     "rblas.dll": path_for("rblas.dll"), "rlapack.dll": path_for("rlapack.dll")}
    if any(not Path(p).is_relative_to(root) for p in paths_by_role.values()):
        raise RuntimeError("Numerical role is loaded from outside the exact R installation")
    roles = {name: {"path": path, "sha256": observed["sha256"][path]} for name, path in paths_by_role.items()}
    additional = [{"path": p, "sha256": h} for p, h in observed["sha256"].items() if p not in paths_by_role.values()]
    return {"pid": observed["pid"], "creation_filetime": observed["creation_filetime"],
            "loaded_paths": paths, "roles": roles, "additional_numerical_modules": additional,
            "pe_imports": edges}


def qualify_worker(pid, home, folder):
    root = Path(__file__).resolve().parent
    manifest_file = root / "manifest.json"
    if sha(manifest_file) != os.environ["E3_MANIFEST_SHA"]:
        raise RuntimeError("Worker manifest SHA-256 differs from its approved binding")
    manifest = json.loads(manifest_file.read_bytes())
    spec = manifest["r_executable_binding"]
    r_home = Path(home).resolve(strict=True)
    if r_home != Path(spec["runner_home"]):
        raise RuntimeError("Live R home differs from the invocation binding")
    entry = spec["executables"]["rscript"]
    executable = {"path": str(r_home / entry["relative_path"]), "sha256": entry["sha256"]}
    module = r_binding(observe(pid), r_home)
    fields = [line.split("\t", 1) for line in (folder / "runtime-fields.tsv").read_text(encoding="utf-8").splitlines()]
    metadata = dict(fields)
    if len(fields) != len(metadata) or metadata.pop("pid", None) != str(module["pid"]):
        raise RuntimeError("R runtime fields do not identify the observed live process")
    threads = ("OMP_NUM_THREADS", "OPENBLAS_NUM_THREADS", "MKL_NUM_THREADS", "OMP_DYNAMIC",
               "MKL_DYNAMIC", "BLIS_NUM_THREADS", "VECLIB_MAXIMUM_THREADS")
    metadata["thread_environment"] = {name: metadata.pop(name) for name in threads}
    binding = dict(metadata, **{key: module[key] for key in ("roles", "additional_numerical_modules", "pe_imports")})
    observed = {key: module[key] for key in ("pid", "creation_filetime", "loaded_paths")}
    observed["binding"] = binding
    raw = folder / "numerical-backend.json"
    raw.write_text(json.dumps(observed, indent=2) + "\n", encoding="utf-8")
    baseline = os.environ.get("E3_BACKEND_BASELINE")
    expected = json.loads(Path(baseline).read_bytes())["binding"] if baseline else None
    validate = runpy.run_path(str(root / "runtime_identity.py"))["validate"]
    validate(observed, expected, manifest["r_distribution_binary_sha256"], executable)
    (folder / "runtime-verified.json").write_text(json.dumps({"backend_sha256": sha(raw)}) + "\n", encoding="utf-8")


if __name__ == "__main__":
    qualify_worker(int(sys.argv[1]), sys.argv[2], Path(sys.argv[3]))
