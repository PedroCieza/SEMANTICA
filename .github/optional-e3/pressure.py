"""Adapt the archived Windows Job Object and pressure telemetry to this runner."""
import ctypes as c
from ctypes import wintypes as w
import datetime as dt
import importlib.util
import json
import time


def windows_controller(tool_dir, receipts, byte_cap):
    spec = importlib.util.spec_from_file_location("e3_job", tool_dir / "monitored-controller.py")
    job = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(job)
    telemetry = globals().copy()
    telemetry.update(job=job)
    exec(TELEMETRY_INIT, telemetry)
    monitor = tool_dir / "monitor-windows-pressure.py"
    exec(compile(monitor.read_bytes(), str(monitor), "exec"), telemetry)
    sample = telemetry["sample"]
    gate = telemetry["gate"]

    def observe(handle):
        if sum(p.stat().st_size for p in receipts.rglob("*") if p.is_file()) >= byte_cap:
            return "E3_RECEIPT_STORAGE_LIMIT"
        try:
            observation = sample(handle)
        except OSError:
            return "WINDOWS_RESOURCE_TELEMETRY_LOST"
        with (receipts / "memory.jsonl").open("a", encoding="utf-8") as stream:
            stream.write(json.dumps(observation) + "\n")
        return gate(observation)

    def close():
        job.close_handle(telemetry["note"])
        if telemetry["query"]:
            telemetry["pdh_close"](telemetry["query"])

    def prelaunch():
        return gate(sample())

    return job, observe, prelaunch, close


# The API bridge below is the corresponding initialization block from the
# successful hosted SEMANTICA controller. The pressure law itself is imported.
TELEMETRY_INIT = r"""class Perf(c.Structure):
    _fields_=[("cb",w.DWORD)]+[(n,c.c_size_t) for n in ("commit","limit","peak","physical_total","available","cache","kernel_total","kernel_paged","kernel_nonpaged","page_size")]+[(n,w.DWORD) for n in ("handles","processes","threads")]
class ProcessMemory(c.Structure):
    _fields_=[("cb",w.DWORD),("faults",w.DWORD)]+[(n,c.c_size_t) for n in ("peak_ws","ws","peak_paged","paged","peak_nonpaged","nonpaged","commit","peak_commit","private_commit")]
class CounterValue(c.Structure):
    _fields_=[("status",w.DWORD),("value",c.c_double)]
def api(lib,name,result,*args):
    f=getattr(lib,name)
    f.restype,f.argtypes=result,args
    return f
kernel=c.WinDLL("kernel32",use_last_error=True)
psapi=c.WinDLL("psapi",use_last_error=True)
pdh=c.WinDLL("pdh",use_last_error=True)
get_perf=api(psapi,"GetPerformanceInfo",w.BOOL,c.POINTER(Perf),w.DWORD)
get_process=api(psapi,"GetProcessMemoryInfo",w.BOOL,w.HANDLE,c.POINTER(ProcessMemory),w.DWORD)
make_notice=api(kernel,"CreateMemoryResourceNotification",w.HANDLE,c.c_int)
query_notice=api(kernel,"QueryMemoryResourceNotification",w.BOOL,w.HANDLE,c.POINTER(w.BOOL))
pdh_open=api(pdh,"PdhOpenQueryW",w.LONG,w.LPCWSTR,c.c_size_t,c.POINTER(w.HANDLE))
pdh_add=api(pdh,"PdhAddEnglishCounterW",w.LONG,w.HANDLE,w.LPCWSTR,c.c_size_t,c.POINTER(w.HANDLE))
pdh_collect=api(pdh,"PdhCollectQueryData",w.LONG,w.HANDLE)
pdh_format=api(pdh,"PdhGetFormattedCounterValue",w.LONG,w.HANDLE,w.DWORD,c.c_void_p,c.POINTER(CounterValue))
pdh_close=api(pdh,"PdhCloseQuery",w.LONG,w.HANDLE)
note=job.require(make_notice(0))
query=w.HANDLE()
paging={}
if pdh_open(None,0,c.byref(query))==0:
    for label,name in (("page_reads_per_second","Page Reads/sec"),("pages_input_per_second","Pages Input/sec"),("pages_output_per_second","Pages Output/sec")):
        h=w.HANDLE()
        if pdh_add(query,"\\Memory\\"+name,0,c.byref(h))==0:
            paging[label]=h
    pdh_collect(query)
original=job
low_since=None
started=time.monotonic()
approval=dict(emergency_commit_headroom_bytes=512<<20,continuous_windows_low_memory_seconds=10)
"""
