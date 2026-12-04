"""Bind the registered fixture and existing Windows launcher to this hosted job."""
import ctypes as c
from ctypes import wintypes as w
import datetime as dt
import hashlib
import importlib.util
import json
import os
from pathlib import Path
import subprocess
import shutil
import tarfile
import sys
import time

tool_dir=Path(__file__).resolve().parent
work, baseline, r, rs=map(Path,sys.argv[1:5])
task=sys.argv[5] if len(sys.argv)>5 else "P2.B01"
limits={"P2.B01":1200,"P2.B04":1800,"P2.B05":1200,"P3.03":3600,"P3.04":10800,
        "P3.05-recovery":1800,"P3.05-tracked-parity":3600}
reference_n = os.environ.get("SEMANTICA_REFERENCE_N_DIAGNOSTIC") == "1"
final_packaging = os.environ.get("SEMANTICA_FINAL_PACKAGING") == "1"
binary_derivation = os.environ.get("SEMANTICA_BINARY_DERIVATION") == "1"
if binary_derivation:
    limits["BIN.derive"] = 300
if final_packaging:
    limits.update({"PKG.build":600,"PKG.install":300,"PKG.reference-n":300,
                   "P3.05-recovery":600,"P3.04":1800,"P3.05-tracked-parity":600})
elif reference_n:
    limits.update({"RN.smoke":1800,"RN.build":1800,"P3.04":1800,"RN.diagnose":1800,
                   "RN.controls":300,"RN.focused":1500,"P3.05-tracked-parity":1500})
    prior = {"RN.diagnose":"RN.smoke","P3.04":"RN.build",
             "P3.05-tracked-parity":"RN.focused"}.get(task)
    if prior:
        receipt = json.loads((work/"receipts"/(prior+".json")).read_text())
        assert receipt["status"] == "PASS"
        limits[task] -= int(receipt["elapsed_seconds"]) + 1
assert task in limits
timeout=limits[task]
assert timeout > 0
receipts=work/"receipts"
receipts.mkdir(exist_ok=True)
def sha(path):
    with Path(path).open("rb") as stream:
        return hashlib.file_digest(stream,"sha256").hexdigest()
def save(path, obj):
    with path.open("x",encoding="utf-8") as stream:
        json.dump(obj,stream,indent=2)
        stream.write("\n")
def git(*args):
    return subprocess.check_output(["git","--no-optional-locks","-C",str(baseline),*args],text=True).strip()
def run(command,cwd,expected=0):
    rc=subprocess.run([str(v) for v in command],cwd=cwd,check=False).returncode
    if rc!=expected:
        raise RuntimeError(f"command returned {rc}, expected {expected}: {Path(command[0]).name}")
def reproduce():
    base_commit="226f198789f27f1f03e94defe71f0ed7d5d541f6"
    assert git("rev-parse","HEAD")==base_commit and git("rev-parse","HEAD^{tree}")=="d9a32cd5a4ff7bddb08a85f42ba5eb4e1db1f4f0"
    assert not git("status","--porcelain=v1")
    artifacts=work/"artifacts"
    library=artifacts/"baseline-library"
    library.mkdir(parents=True)
    output=work/"restart-baseline"
    output.mkdir()
    run([r,"CMD","build","--no-build-vignettes",baseline],artifacts)
    archive,=artifacts.glob("SEMANTICA_*.tar.gz")
    archive_sha=sha(archive)
    run([r,"CMD","INSTALL","--library="+str(library),archive],artifacts)
    exports=receipts/"baseline-exports.txt"
    run([rs,"--vanilla",tool_dir/"installed_identity.R",library,exports],output)
    assert sha(exports)=="a0275964299d0956ab76bf56e4f315ff44f561c2ffe6966f0357eb37a0ec4e16"
    original=tool_dir/"public-restart.R"
    assert sha(original)=="7333db4b4a06f5da2a38bbab3771f712fb2ede2c7bc7d912d344723b3a0c1f58"
    code=original.read_text(encoding="utf-8-sig")
    for old,new in (
        ('rc <- "semantica_runs/content-first-v1-continuation/task-04"', "rc <- "+json.dumps(artifacts.as_posix())),
        ('lib <- normalizePath(file.path(rc, "isolated-library"), winslash = "/", mustWork = TRUE)',
         'lib <- normalizePath('+json.dumps(library.as_posix())+', winslash = "/", mustWork = TRUE)'),
        ('6c6dda26dfe0b61f38722e28b86e1b0b959e297d38442006bfc98042328b1762',archive_sha)):
        assert code.count(old)==1
        code=code.replace(old,new)
    fixture=output/"public-restart.R"
    fixture.write_text(code,encoding="utf-8",newline="\n")
    for mode, rc in (("interrupt",86),("restart",0),("reimport",0),("grade",0)):
        run([rs,"--vanilla",fixture,mode,output],output,rc)
    expected={"frozen-inputs.rds":"b0cf683db471b25e6c9caab401b2a55c4f7a045b6f159e037fba9778e3b2133a"}
    for mode in ("interrupt","restart"):
        expected[mode+"-request-1.rds"]="8f8d3e10c0a5681da863143427aa5a7796b9deac1e4e4267803bb81ea3285fae"
        expected[mode+"-request-2.rds"]="141e678d8f6929629f63851ea263264ca4e5b34a26042ec725339bbe77b15044"
    observed={name:sha(output/name) for name in expected}
    native=json.loads((output/"public-restart-result.json").read_text())
    predicates=dict(public_entry_point_exercised=True,independent_R_processes=True,
        documented_request_repetition=observed==expected and native["repeated_request_identities"]==2,
        zero_actual_provider_requests=native["provider_calls"]==0 and native["reimport_mock_calls"]==0)
    save(receipts/"P2.B01-observation.json",dict(predicates=predicates, exact_RDS_hashes=observed,
        native_receipt=native, archive_sha256=archive_sha, baseline_commit=base_commit, hosted_fixture_sha256=sha(fixture),
        r_version=subprocess.check_output([str(rs),"--version"],text=True,stderr=subprocess.STDOUT).strip(),
        installed_exports_sha256=sha(exports)))
    assert all(predicates.values())

def validate():
    candidate=work/"candidate"
    lib=work/"artifacts/candidate-library"
    results=work/"results"
    results.mkdir(exist_ok=True)
    outcome=results/(task+"-observation.json")
    if reference_n:
        spec=importlib.util.spec_from_file_location("reference_n_stages", tool_dir/"reference-n-stages.py")
        rn=importlib.util.module_from_spec(spec)
        spec.loader.exec_module(rn)
        assert git("rev-parse","HEAD")==rn.CANDIDATE and git("rev-parse","HEAD:R")==rn.R_TREE
    else:
        assert git("rev-parse","HEAD")==os.environ["GITHUB_SHA"]
    assert not git("status","--porcelain=v1")
    if binary_derivation and task == "BIN.derive":
        spec=importlib.util.spec_from_file_location("binary_derivation", tool_dir/"binary-derivation.py")
        binary=importlib.util.module_from_spec(spec)
        spec.loader.exec_module(binary)
        binary.execute(work=work, candidate=candidate, r=r, rs=rs, tools=tool_dir)
        assert all(json.loads(outcome.read_text(encoding="utf-8"))["predicates"].values())
        return
    if final_packaging and task.startswith("PKG."):
        spec=importlib.util.spec_from_file_location("packaging_stages", tool_dir/"packaging-stages.py")
        packaging=importlib.util.module_from_spec(spec)
        spec.loader.exec_module(packaging)
        packaging.execute(task=task, work=work, candidate=candidate, r=r, rs=rs, tools=tool_dir)
        if not all(json.loads(outcome.read_text(encoding="utf-8"))["predicates"].values()):
            raise RuntimeError("Final packaging gate failed; see observation")
        return
    if final_packaging:
        build = json.loads((results/"PKG.build-observation.json").read_text())
        install = json.loads((results/"PKG.install-observation.json").read_text())
        archive = work/"artifacts/SEMANTICA_0.2.1.tar.gz"
        assert all(build["predicates"].values()) and all(install["predicates"].values())
        assert sha(archive) == build["archive_sha256"] == install["archive_sha256"]
    if reference_n and task.startswith("RN."):
        rn.execute(task=task, work=work, candidate=candidate, r=r, rs=rs, tools=tool_dir)
        if not all(json.loads(outcome.read_text(encoding="utf-8"))["predicates"].values()):
            raise RuntimeError("Reference-N disposition requires stopping; see observation")
        return
    if task in ("P2.B05","P3.03","P3.05-tracked-parity"):
        if task=="P2.B05":
            files=["tests/testthat/test-reformulation-contracts.R"]
        elif task=="P3.03":
            files=json.loads((tool_dir/"focused-tests.json").read_text())
        else:
            files=["tests/testthat/test-"+name+".R" for name in (
                "reformulation-contracts","prepared-inputs","native-scoring-audit","scoring-correctness",
                "fit-reuse","reference-n")]
        mode="installed" if task=="P3.05-tracked-parity" else "source"
        run([rs,"--vanilla",tool_dir/"06_native_regression.R",mode,candidate,lib,outcome,*files],work)
    elif task in ("P2.B04","P3.05-recovery"):
        mode="source" if task=="P2.B04" else "installed"
        run([rs,"--vanilla",tool_dir/"05_public_restart.R",mode,candidate,lib,outcome,
             results/(task+"-cases.csv"),tool_dir/"06_native_regression.R"],work)
    else:
        protocol=work/"protocol"
        protocol.mkdir()
        scripts=work/"scripts"
        scripts.mkdir()
        (scripts/"installed_identity.R").write_bytes((tool_dir/"installed_identity.R").read_bytes())
        (work/"artifacts").mkdir(exist_ok=reference_n)
        exports=protocol/"baseline-exports.txt"
        exports.write_bytes((tool_dir/"baseline-exports.txt").read_text(encoding="ascii").replace("\n","\r\n").encode("ascii"))
        save(protocol/"config.json",dict(r=str(r),rscript=str(rs),git="git",
            baseline_exports=str(exports),skip_allowlist=str(tool_dir/"skip-allowlist.csv")))
        if reference_n:
            build_stage = "PKG.build" if final_packaging else "RN.build"
            build = json.loads((results/(build_stage+"-observation.json")).read_text())
            os.environ["SEMANTICA_REUSE_ARCHIVE_SHA"] = build["archive_sha256"]
        run([sys.executable,"-B",tool_dir/"07_installed_validation.py",work,candidate],work)
        if final_packaging:
            assert all(json.loads(outcome.read_text(encoding="utf-8"))["predicates"].values())
            return
        archive,=(work/"artifacts").glob("SEMANTICA_*.tar.gz")
        with tarfile.open(archive,"r:gz") as package:
            for member in package:
                filepath=Path(member.name)
                assert filepath.parts[0]=="SEMANTICA" and ".." not in filepath.parts
                assert not member.issym() and not member.islnk()
                assert not {"semantica_runs","simulation_results",".git",".github",".env",".credentials"} & set(filepath.parts)
                assert filepath.suffix.lower() not in {".key",".pem",".xlsx"}
        public=work/"cleared"
        public.mkdir()
        shutil.copyfile(archive,public/archive.name)
    assert all(json.loads(outcome.read_text(encoding="utf-8-sig"))["predicates"].values())

if os.environ.get("SEMANTICA_JOB_RELEASED")=="1":
    if task=="P2.B01":
        reproduce()
    else:
        validate()
    sys.exit(0)

def load_controller():
    source=tool_dir/"monitored-controller.py"
    spec=importlib.util.spec_from_file_location("monitored_controller",source)
    module=importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module

job=load_controller()
class Perf(c.Structure):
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
exec(compile((tool_dir/"monitor-windows-pressure.py").read_bytes(),"monitor-windows-pressure.py","exec"))
receipt=dict(task_id=task,status="BLOCKED",registered_worker_dispatches=0,
             provider_requests=0,original_rev2_dispatches=0,checkout_sha=git("rev-parse","HEAD"),
             workflow_sha=os.environ.get("GITHUB_SHA"))
try:
    samples=[sample()]
    deadline=time.monotonic()+10.05
    while not gate(samples[-1]) and time.monotonic()<deadline:
        time.sleep(max(0,min(1,deadline-time.monotonic())))
        samples.append(sample())
    save(receipts/("prelaunch-memory.json" if task=="P2.B01" else task+"-prelaunch.json"),{"samples":samples})
    stop=gate(samples[-1])
    if stop:
        receipt["reason"]=stop
    else:
        def observe(handle):
            try:
                observation=sample(handle)
                with (work/(task+"-memory.jsonl")).open("a",encoding="utf-8") as stream:
                    stream.write(json.dumps(observation)+"\n")
                return gate(observation)
            except OSError:
                return "WINDOWS_RESOURCE_TELEMETRY_LOST"
        def release():
            receipt["registered_worker_dispatches"]=1
            save(work/(task+"-reservation.json"),{"timeout_seconds":timeout,"tree_commit_bytes":4<<30,"stage":task})
        job.on_release=release
        env=dict(os.environ,SEMANTICA_JOB_RELEASED="1")
        outcome=job.execute([sys.executable,"-B",str(Path(__file__).resolve()),*sys.argv[1:]],str(work),
                            work/(task+".log"),timeout,4<<30,env,observe)
        receipt.update(outcome)
        proof=(receipts if task=="P2.B01" else work/"results")/(task+"-observation.json")
        if proof.is_file():
            receipt["observation_sha256"]=sha(proof)
        if outcome["exit_code"]==0 and outcome["cleanup_passed"] and proof.is_file() and all(json.loads(proof.read_text())["predicates"].values()):
            receipt["status"]="PASS"
        else:
            receipt["status"]="FAIL" if receipt["registered_worker_dispatches"] else "BLOCKED"
            receipt["reason"]=outcome.get("cleanup_failure_reason") or "FIXTURE_OR_PORTABILITY_PREDICATE_FAILED"
except (OSError,RuntimeError) as err:
    receipt["reason"]=str(err)
finally:
    job.close_handle(note)
    if query:
        pdh_close(query)
    save(receipts/(task+".json"),receipt)
    print(f'{task} {receipt["status"]}: {receipt.get("reason","registered mock defect reproduced")}')
sys.exit(0 if receipt["status"]=="PASS" else 1)
