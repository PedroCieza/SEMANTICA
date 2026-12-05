"""Inspect public Windows package archives and retain bounded acquisition evidence."""
from concurrent.futures import ThreadPoolExecutor
import hashlib
import json
import ntpath
import operator
from pathlib import Path, PurePosixPath
import re
import stat
import struct
from threading import Lock
from time import monotonic
from urllib.error import HTTPError
from urllib.parse import urlsplit
from urllib.request import HTTPRedirectHandler, Request, build_opener
from zipfile import ZipFile

MAX_ARCHIVE = 128 << 20
MAX_EXPANDED = 512 << 20
RESPONSE_FIELDS = ("Content-Length", "Content-Type", "ETag", "Last-Modified", "Date",
                   "Cache-Control", "X-Repository-Type")
VERSION = re.compile(r"[0-9]+(?:[.-][0-9]+)*")
COMPARISONS = {">=":operator.ge,"<=":operator.le,"==":operator.eq,
               ">":operator.gt,"<":operator.lt,"!=":operator.ne}


def require(ok, message):
    if not ok:
        raise ValueError(message)


def digest(path):
    with path.open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").hexdigest()


def write_json(path, value):
    interim = path.with_suffix(path.suffix + ".tmp")
    interim.write_text(json.dumps(value, indent=2) + "\n", encoding="utf-8")
    interim.replace(path)


def dcf(data):
    fields = {}
    current = None
    for line in data.splitlines():
        if line.startswith((" ", "\t")) and current:
            fields[current] += "\n" + line.strip()
        elif ":" in line:
            current, value = line.split(":", 1)
            require(current not in fields, f"duplicate DESCRIPTION field: {current}")
            fields[current] = value.strip()
    return fields


def version(value):
    require(VERSION.fullmatch(value), f"invalid dependency version: {value}")
    return tuple(map(int, re.split(r"[.-]",value)))


def dependencies(fields, registry, sections=("Depends","Imports")):
    required = {}
    for key in sections:
        for raw in fields.get(key,"").split(","):
            text = " ".join(raw.split())
            if not text:
                continue
            parsed = re.fullmatch(r"([A-Za-z][A-Za-z0-9.]*)\s*(?:\(\s*(>=|<=|==|!=|>|<)\s*([\d.-]+)\s*\))?", text)
            require(parsed, f"unparseable requirement: {text}")
            name, op, minimum = parsed.groups()
            actual = "4.5.3" if name == "R" else registry.get(name,[None])[0]
            require(actual is not None, f"unregistered dependency: {text}")
            if op:
                a,b = version(actual),version(minimum)
                length = max(len(a),len(b))
                require(COMPARISONS[op](a+(0,)*(length-len(a)),b+(0,)*(length-len(b))),
                        f"dependency {text} not met by {actual}")
            required.setdefault(key, []).append(text)
    return required


def pe_machine(stream):
    header = stream.read(64)
    require(len(header) == 64 and header[:2] == b"MZ", "missing DOS signature")
    offset = struct.unpack_from("<I",header,60)[0]
    require(64 <= offset <= 1 << 20, "invalid PE header offset")
    stream.read(offset-64)
    pe = stream.read(6)
    require(len(pe)==6 and pe[:4] == b"PE\0\0", "invalid PE signature")
    return int.from_bytes(pe[4:], "little")


def inspect_zip(path, name):
    metadata = {}
    with ZipFile(path) as archive:
        seen = set()
        expanded = 0
        for entry in archive.infolist():
            leaf = PurePosixPath(entry.filename)
            require(bool(leaf.parts) and leaf.parts[0] == name and
                    entry.filename.rstrip("/") == leaf.as_posix() and
                    all(part not in {".",".."} and not ntpath.isreserved(part) for part in leaf.parts) and
                    not stat.S_ISLNK(entry.external_attr >> 16) and not entry.flag_bits & 1,
                    f"unsafe ZIP member: {entry.filename}")
            key = leaf.as_posix().casefold()
            require(key not in seen, f"duplicate ZIP member: {entry.filename}")
            seen.add(key)
            expanded += entry.file_size
            require(expanded <= MAX_EXPANDED and len(seen) <= 30_000, "ZIP expansion bound exceeded")
        description = archive.getinfo(name + "/DESCRIPTION")
        require(description.file_size < 128 << 10, "oversized DESCRIPTION")
        raw = archive.read(description)
        try:
            text = raw.decode("utf-8")
        except UnicodeDecodeError:
            text = raw.decode("latin1")
        fields=dcf(text)
        members={}
        native={}
        for entry in archive.infolist():
            if entry.is_dir():
                continue
            with archive.open(entry) as stream:
                members[entry.filename]=hashlib.file_digest(stream,"sha256").hexdigest()
            if entry.filename.casefold().endswith((".dll",".exe")):
                with archive.open(entry) as stream:
                    native[entry.filename]=hex(pe_machine(stream))
    manifest_hash=hashlib.sha256(json.dumps(members,sort_keys=True,separators=(",",":")).encode()).hexdigest()
    return dict(description=text,fields=fields,file_inventory_sha256=manifest_hash,
                members=len(members),uncompressed_bytes=expanded,native_machines=native,
                native_sha256={member:members[member] for member in native})


class HttpsOnly(HTTPRedirectHandler):
    def redirect_request(self, req, fp, code, msg, hdrs, newurl):
        require(urlsplit(newurl).scheme == "https","redirect was not HTTPS")
        return super().redirect_request(req,fp,code,msg,hdrs,newurl)


class Limits:
    def __init__(self, seconds, octets):
        self.deadline = monotonic()+seconds
        self.octets = octets
        self.received = 0
        self.lock = Lock()

    def check(self):
        require(monotonic() < self.deadline, "acquisition deadline reached")

    def account(self, amount):
        self.check()
        with self.lock:
            self.received += amount
            require(self.received <= self.octets, "aggregate download limit reached")


def fetch(url, temporary, evidence, limits):
    require(urlsplit(url).scheme == "https", "acquisition URL was not HTTPS")
    limits.check()
    opener=build_opener(HttpsOnly())
    request=Request(url,headers={"User-Agent":"SEMANTICA-immutable-closure/1","Accept-Encoding":"identity"})
    digestor=hashlib.sha256()
    size=0
    try:
        with opener.open(request,timeout=18) as response, temporary.open("xb") as output:
            evidence.update(resolved_url=response.geturl(),http_status=response.status,
                response={key:response.headers[key] for key in RESPONSE_FIELDS if key in response.headers})
            length = response.headers.get("Content-Length")
            require(length is None or length.isdecimal() and int(length) <= MAX_ARCHIVE,
                    "individual archive transport bound exceeded")
            while chunk := response.read(256 << 10):
                limits.account(len(chunk))
                size+=len(chunk)
                require(size <= MAX_ARCHIVE,"individual archive transport bound exceeded")
                output.write(chunk)
                digestor.update(chunk)
            require(length is None or size == int(length), "HTTP response length mismatch")
            evidence["complete_response"]=True
    except HTTPError as error:
        evidence.update(http_status=error.code,resolved_url=error.geturl(),
            response={key:error.headers[key] for key in RESPONSE_FIELDS if key in error.headers})
        raise
    finally:
        if temporary.is_file():
            evidence.update(observed_size=size,observed_sha256=digestor.hexdigest())


def verify_metadata(package, expected, spec, registry, result):
    fields=result["fields"]
    result["observed_package"]=fields.get("Package")
    result["observed_version"]=fields.get("Version")
    result["observed_built"]=fields.get("Built")
    result["build_issues"]=[]
    if spec.get("expected_built") and fields.get("Built") != spec["expected_built"]:
        result["build_issues"].append("prospective full Built field differs")
    if spec.get("sha256") and spec["sha256"] != result["observed_sha256"]:
        result["build_issues"].append("ZIP SHA-256 differs")
    if spec.get("filesize") is not None and spec["filesize"] != result["observed_size"]:
        result["build_issues"].append("prospective ZIP size differs")
    result["linking_to_at_build_time"] = fields.get("LinkingTo")
    result["requirements"] = dependencies(fields,registry)
    require(fields.get("Package")==package, f"unexpected package identity: {fields.get('Package')}")
    require(fields.get("Version")==expected[0], f"package version drift: expected={expected[0]} observed={fields.get('Version')}")
    built=fields.get("Built","").split("; ")
    require(len(built)==4 and built[0]=="R "+expected[1] and built[1] in ("","x86_64-w64-mingw32","x86_64-w64-mingw32.static.posix")
            and built[3].casefold()=="windows", f"unexpected Windows build: {fields.get('Built')}")
    require(all(machine == "0x8664" for entry,machine in result["native_machines"].items()
                if entry.casefold().endswith(".dll")),
            "non-AMD64 native library in the archive")
    for key in ("resolved_url", "file_inventory_sha256", "native_sha256"):
        if key in spec and result[key] != spec[key]:
            result["build_issues"].append(f"prospective {key} differs")
    if result["build_issues"]:
        return "IDENTITY_MISMATCH"
    return "EXACT" if spec.get("sha256") else "PROSPECTIVE_ONLY"


def examine(archive, package, expected, spec, registry, result):
    result.update(inspect_zip(archive,package))
    return verify_metadata(package,expected,spec,registry,result)


def acquire(package, expected, spec, urls, registry, work, evidence_dir, limits):
    receipt=evidence_dir/(package+".json")
    result={"package":package,"registered_version":expected[0],"registered_build":expected[1],
        "expected_full_built":spec.get("expected_built"),"expected_sha256":spec.get("sha256"),
        "expected_size":spec.get("filesize"),"digest_basis":spec.get("digest_basis"),
        "attempts":[],"disposition":"UNAVAILABLE"}
    failure_order = {"UNAVAILABLE":0,"INVALID_ARCHIVE_OR_METADATA":1,"IDENTITY_MISMATCH":2,
                     "PROSPECTIVE_ONLY":3,"EXACT":4}
    for candidate in urls:
        attempt={"requested_url":str(candidate),"resolved_url":None,"http_status":None,
            "observed_size":None,"observed_sha256":None,"complete_response":False}
        temporary=work/(package+".part")
        try:
            if isinstance(candidate,Path):
                limits.check()
                observed_size=candidate.stat().st_size
                require(observed_size <= MAX_ARCHIVE, "cached archive exceeds size cap")
                attempt.update(observed_size=observed_size,observed_sha256=digest(candidate),
                               complete_response=True,source_kind="local_retained_public_archive")
                binary=candidate
            else:
                fetch(candidate,temporary,attempt,limits)
                binary=temporary
            status=examine(binary,package,expected,spec,registry,attempt)
            if status in ("EXACT","PROSPECTIVE_ONLY") and binary==temporary:
                saved=work/(package+"-"+attempt["observed_sha256"]+".zip")
                temporary.replace(saved)
                attempt["retained_archive"]=saved.name
        except Exception as error:
            status="INVALID_ARCHIVE_OR_METADATA" if attempt["complete_response"] else "UNAVAILABLE"
            attempt["error"]=f"{type(error).__name__}: {error}"
        finally:
            temporary.unlink(missing_ok=True)
        attempt["disposition"]=status
        result["attempts"].append(attempt)
        if failure_order[status]>=failure_order[result["disposition"]]:
            result["disposition"]=status
            result["best_attempt"]=len(result["attempts"])-1
        write_json(receipt,result)
        if status in ("EXACT","PROSPECTIVE_ONLY"):
            break
    return result
