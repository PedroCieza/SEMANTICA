"""Launch registered commands inside an enforced Windows process-tree limit."""
import ctypes as c
import os
from ctypes import wintypes as w
from pathlib import Path
import subprocess
import sys
import time


class Accounting(c.Structure):
    _fields_ = [(n, c.c_longlong) for n in (
        "total_user", "total_kernel", "period_user", "period_kernel",
    )] + [(n, w.DWORD) for n in ("faults", "total", "active", "terminated")]


class BasicLimits(c.Structure):
    _fields_ = [
        ("process_time", c.c_longlong), ("job_time", c.c_longlong), ("flags", w.DWORD),
        ("minimum_working_set", c.c_size_t), ("maximum_working_set", c.c_size_t),
        ("active_processes", w.DWORD), ("affinity", c.c_size_t),
        ("priority", w.DWORD), ("scheduling", w.DWORD),
    ]


class ExtendedLimits(c.Structure):
    _fields_ = [
        ("basic", BasicLimits), ("io", c.c_ulonglong * 6),
        ("process_memory", c.c_size_t), ("job_memory", c.c_size_t),
        ("peak_process_memory", c.c_size_t), ("peak_job_memory", c.c_size_t),
    ]


class ProcessEntry(c.Structure):
    _fields_ = [
        ("size", w.DWORD), ("usage", w.DWORD), ("pid", w.DWORD),
        ("default_heap", c.c_size_t), ("module_id", w.DWORD),
        ("threads", w.DWORD), ("parent_pid", w.DWORD),
        ("base_priority", w.LONG), ("flags", w.DWORD), ("image", w.WCHAR * 260),
    ]


class Memory(c.Structure):
    _fields_ = [("length", w.DWORD), ("load", w.DWORD)] + [
        (n, c.c_ulonglong) for n in
        ("total", "available", "page_total", "page_available", "virtual_total", "virtual_available", "virtual_ext")
    ]


k = c.WinDLL("kernel32", use_last_error=True)


def bind(name, result, *arguments):
    function = getattr(k, name)
    function.restype, function.argtypes = result, arguments
    return function


create_job = bind("CreateJobObjectW", w.HANDLE, c.c_void_p, w.LPCWSTR)
set_job = bind("SetInformationJobObject", w.BOOL, w.HANDLE, c.c_int, c.c_void_p, w.DWORD)
query_job = bind("QueryInformationJobObject", w.BOOL, w.HANDLE, c.c_int, c.c_void_p, w.DWORD, c.c_void_p)
assign_job = bind("AssignProcessToJobObject", w.BOOL, w.HANDLE, w.HANDLE)
terminate_job = bind("TerminateJobObject", w.BOOL, w.HANDLE, w.UINT)
close_handle = bind("CloseHandle", w.BOOL, w.HANDLE)
open_process = bind("OpenProcess", w.HANDLE, w.DWORD, w.BOOL, w.DWORD)
get_memory = bind("GlobalMemoryStatusEx", w.BOOL, c.POINTER(Memory))
snapshot_processes = bind("CreateToolhelp32Snapshot", w.HANDLE, w.DWORD, w.DWORD)
first_process = bind("Process32FirstW", w.BOOL, w.HANDLE, c.POINTER(ProcessEntry))
next_process = bind("Process32NextW", w.BOOL, w.HANDLE, c.POINTER(ProcessEntry))
get_process_times = bind("GetProcessTimes", w.BOOL, w.HANDLE,
                         *([c.POINTER(w.FILETIME)] * 4))
get_process_image = bind("QueryFullProcessImageNameW", w.BOOL, w.HANDLE,
                         w.DWORD, w.LPWSTR, c.POINTER(w.DWORD))
is_process_in_job = bind("IsProcessInJob", w.BOOL, w.HANDLE, w.HANDLE, c.POINTER(w.BOOL))

SHUTDOWN_GRACE_SECONDS = 10.0
SHUTDOWN_POLL_SECONDS = 0.25
JOB_TERMINATION_CODE = 124


def require(value):
    if not value:
        raise c.WinError(c.get_last_error())
    return value


def memory_budget():
    state = Memory()
    state.length = c.sizeof(state)
    require(get_memory(c.byref(state)))
    gib = 1 << 30
    nominal = 8 * gib if state.total >= 15 * gib else 4 * gib
    cap = min(nominal, (state.available * 3 // 4) // (256 << 20) * (256 << 20))
    if not cap:
        raise RuntimeError("BLOCKED_RESOURCE_ACCOUNTING: less than 256 MiB safely available")
    return {"physical_bytes": state.total, "available_bytes": state.available, "job_memory_bytes": cap}


def info(job, which, result):
    require(query_job(job, which, c.byref(result), c.sizeof(result), None))
    return result


def job_process_ids(job, active):
    # JobObjectBasicProcessIdList places pointer-sized PIDs after two DWORDs.
    count = max(1, active)
    for _ in range(3):
        size = 2 * c.sizeof(w.DWORD) + count * c.sizeof(c.c_size_t)
        buffer = c.create_string_buffer(size)
        success = query_job(job, 3, buffer, size, None)
        assigned, returned = (w.DWORD * 2).from_buffer_copy(buffer)
        if success:
            ids = (c.c_size_t * returned).from_buffer_copy(buffer, 2 * c.sizeof(w.DWORD))
            return list(ids), None
        error = c.get_last_error()
        if error != 234:  # ERROR_MORE_DATA
            return [], str(c.WinError(error))
        count = max(count * 2, assigned)
    return [], "The Windows job process list changed during enumeration."


def process_snapshot(pids):
    snapshot = snapshot_processes(2, 0)  # TH32CS_SNAPPROCESS
    if snapshot in (None, c.c_void_p(-1).value):
        return {}
    try:
        entry = ProcessEntry()
        entry.size = c.sizeof(entry)
        found = {}
        more = first_process(snapshot, c.byref(entry))
        while more:
            if entry.pid in pids:
                found[entry.pid] = (entry.parent_pid, entry.image)
                if len(found) == len(pids):
                    break
            more = next_process(snapshot, c.byref(entry))
        return found
    finally:
        close_handle(snapshot)


def remaining_processes(job, active):
    ids, error = job_process_ids(job, active)
    entries = process_snapshot(set(ids)) if ids else {}
    rows = []
    for pid in ids:
        parent, image = entries.get(pid, (None, None))
        lifetime = None
        notes = []
        process = open_process(0x1000, False, pid)  # PROCESS_QUERY_LIMITED_INFORMATION
        if process:
            try:
                member = w.BOOL()
                if is_process_in_job(process, job, c.byref(member)) and member.value:
                    creation, exit_time, kernel, user = (w.FILETIME() for _ in range(4))
                    if get_process_times(process, c.byref(creation), c.byref(exit_time),
                                         c.byref(kernel), c.byref(user)):
                        created = (creation.dwHighDateTime << 32) | creation.dwLowDateTime
                        now = time.time_ns() // 100 + 116444736000000000
                        lifetime = round(max(0, now - created) / 10000000, 3)
                    if not image:
                        path = c.create_unicode_buffer(32768)
                        length = w.DWORD(len(path))
                        if get_process_image(process, 0, path, c.byref(length)):
                            image = os.path.basename(path.value)
                else:
                    notes.append("Process exited or job membership could not be confirmed.")
                    parent = image = None
            finally:
                close_handle(process)
        else:
            notes.append(str(c.WinError(c.get_last_error())))
        rows.append({"pid": pid, "parent_pid": parent, "executable": image,
                     "elapsed_lifetime_seconds": lifetime, "diagnostic_notes": notes})
    return rows, error


def execute(command, cwd, log, timeout, memory_bytes, env, observe):
    job = require(create_job(None, None))
    worker = None
    ticks = time.monotonic()
    timed_out = False
    try:
        limits = ExtendedLimits()
        limits.basic.flags = 0x200 | 0x2000
        limits.job_memory = memory_bytes
        require(set_job(job, 9, c.byref(limits), c.sizeof(limits)))
        enforced = info(job, 9, ExtendedLimits())
        if enforced.job_memory != memory_bytes or enforced.basic.flags & 0x2200 != 0x2200:
            raise RuntimeError("BLOCKED_RESOURCE_ACCOUNTING: job limits were not applied")
        with Path(log).open("xb") as stream:
            # The launcher waits on its pipe before starting any registered work.
            worker = subprocess.Popen([sys.executable, str(Path(__file__).resolve()), "worker", *command],
                                      cwd=cwd, env=env, stdin=subprocess.PIPE, stdout=stream,
                                      stderr=subprocess.STDOUT, creationflags=subprocess.CREATE_NO_WINDOW)
            process = require(open_process(0x0100 | 0x0001, False, worker.pid))
            try:
                require(assign_job(job, process))
            finally:
                close_handle(process)
            prelaunch_stop = observe(job)
            if prelaunch_stop:
                worker.stdin.close()
                raise RuntimeError("BLOCKED_RESOURCE_PRELAUNCH: " + prelaunch_stop)
            on_release()
            worker.stdin.write(b"1")
            worker.stdin.close()
            pressure_stop = None
            code = worker.poll()
            while code is None:
                if time.monotonic() >= ticks + timeout:
                    timed_out = True
                    code = JOB_TERMINATION_CODE
                    break
                pressure_stop = observe(job)
                code = worker.poll()
                if code is not None:
                    pressure_stop = None
                    break
                if pressure_stop:
                    code = JOB_TERMINATION_CODE
                    break
                try:
                    code = worker.wait(timeout=max(0.001, min(1.0, ticks + timeout - time.monotonic())))
                except subprocess.TimeoutExpired:
                    pass

            grace_start = time.monotonic()
            grace_deadline = grace_start + SHUTDOWN_GRACE_SECONDS
            accounting = info(job, 1, Accounting())
            initial_active = accounting.active
            observed = {}
            diagnostic_errors = set()
            last_rows = []
            while accounting.active:
                sample_at = time.monotonic()
                last_rows, diagnostic_error = remaining_processes(job, accounting.active)
                if diagnostic_error:
                    diagnostic_errors.add(diagnostic_error)
                age = round(sample_at - grace_start, 3)
                for row in last_rows:
                    pid = row["pid"]
                    previous = observed.get(pid, {})
                    observed[pid] = {
                        **row,
                        **{key: previous[key] for key in ("parent_pid", "executable", "elapsed_lifetime_seconds")
                           if row[key] is None and previous.get(key) is not None},
                        "first_observed_after_worker_wait_seconds": previous.get(
                            "first_observed_after_worker_wait_seconds", age),
                        "last_observed_after_worker_wait_seconds": age,
                    }
                if timed_out or pressure_stop or time.monotonic() >= grace_deadline:
                    break
                next_poll = min(sample_at + SHUTDOWN_POLL_SECONDS, grace_deadline)
                time.sleep(max(0, next_poll - time.monotonic()))
                accounting = info(job, 1, Accounting())

            grace_elapsed = round(time.monotonic() - grace_start, 3)
            accounting = info(job, 1, Accounting())
            leftovers = accounting.active
            forced_termination = timed_out or bool(pressure_stop) or leftovers > 0
            if forced_termination:
                require(terminate_job(job, JOB_TERMINATION_CODE))
                cleanup_deadline = time.monotonic() + SHUTDOWN_GRACE_SECONDS
                while info(job, 1, Accounting()).active and time.monotonic() < cleanup_deadline:
                    time.sleep(max(0, min(SHUTDOWN_POLL_SECONDS, cleanup_deadline - time.monotonic())))
            cleanup = info(job, 1, Accounting()).active == 0
            peak = info(job, 9, ExtendedLimits()).peak_job_memory
            failure_reason = None
            if timed_out:
                failure_reason = f"Registered {timeout:g}-second execution timeout expired."
            elif pressure_stop:
                failure_reason = pressure_stop
            elif leftovers:
                failure_reason = "Descendants remained active after the 10-second shutdown grace period."
            if not cleanup:
                failure_reason = (failure_reason or "") + " Windows job cleanup could not be verified."
            return {
                "exit_code": code, "timed_out": timed_out, "process_tree_cleaned": cleanup,
                "cleanup_passed": cleanup and not forced_termination,
                "cleanup_failure_reason": failure_reason, "pressure_stop": pressure_stop,
                "leftover_processes_terminated": leftovers,
                "active_processes_at_worker_wait": initial_active,
                "shutdown_grace_seconds": SHUTDOWN_GRACE_SECONDS,
                "shutdown_poll_seconds": SHUTDOWN_POLL_SECONDS,
                "shutdown_wait_seconds": grace_elapsed,
                "job_termination_exit_code": JOB_TERMINATION_CODE if forced_termination else None,
                "remaining_descendants_observed": list(observed.values()),
                "remaining_descendants_at_termination": last_rows if forced_termination and leftovers else [],
                "diagnostic_errors": sorted(diagnostic_errors),
                "peak_job_memory_bytes": peak, "memory_ceiling_bytes": memory_bytes,
                "elapsed_seconds": round(time.monotonic() - ticks, 3),
                "total_processes": accounting.total,
            }
    finally:
        close_handle(job)
        if worker and worker.poll() is None:
            worker.kill()
            worker.wait(timeout=10)


if __name__ == "__main__":
    if sys.argv[1:2] != ["worker"] or sys.stdin.buffer.read(1) != b"1":
        sys.exit(125)
    sys.exit(subprocess.call(sys.argv[2:], stdin=subprocess.DEVNULL))
