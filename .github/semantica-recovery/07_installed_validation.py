import csv
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess
import sys

workspace, root = (Path(p).resolve() for p in sys.argv[1:3])
config = json.loads((workspace / "protocol/config.json").read_text())
artifacts = workspace / "artifacts"
candidate = workspace / "candidate"
package = artifacts / "candidate-library"
reuse = os.environ.get("SEMANTICA_REUSE_ARCHIVE_SHA")
if reuse:
    assert (package / "SEMANTICA").is_dir()
else:
    package.mkdir()
source_before = subprocess.check_output([config["git"], "status", "--porcelain"], cwd=candidate)
assert not source_before.strip()
commit = subprocess.check_output([config["git"], "rev-parse", "HEAD"], cwd=candidate).decode().strip()
existing = set(artifacts.glob("SEMANTICA_*.tar.gz"))


def perform(*args):
    subprocess.run(args, cwd=artifacts, check=True)


def sha(path):
    with path.open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").hexdigest()


def inventory(base):
    return {p.relative_to(base).as_posix(): sha(p) for p in sorted(base.rglob("*")) if p.is_file()}


if reuse:
    archive, = existing
else:
    perform(config["r"], "CMD", "build", "--no-build-vignettes", str(candidate))
    archive, = set(artifacts.glob("SEMANTICA_*.tar.gz")) - existing
archive_hash = sha(archive)
assert not reuse or archive_hash == reuse
perform(config["r"], "CMD", "check", "--no-manual", str(archive))
check = artifacts / "SEMANTICA.Rcheck"
log = (check / "00check.log").read_text(encoding="utf-8", errors="replace")
test_log = (check / "tests/testthat.Rout").read_text(encoding="utf-8", errors="replace")
old_skip_file = Path(config["skip_allowlist"])
with old_skip_file.open(newline="", encoding="utf-8-sig") as stream:
    allowed_skips = {row["test"] for row in csv.DictReader(stream)}
skip_block = test_log.partition("Skipped tests")[2].partition("[ FAIL")[0]
skipped = set(re.findall(r"'(test-[^'\r\n]+\.R:\d+:\d+)'", skip_block))
totals = re.findall(r"\[ FAIL (\d+) \| WARN (\d+) \| SKIP (\d+) \| PASS (\d+) \]", test_log)
test_totals = tuple(map(int, totals[-1])) if totals else None
assert test_totals is not None
if not reuse:
    perform(config["r"], "CMD", "INSTALL", "--library=" + str(package), str(archive))
baseline_exports = artifacts / "baseline-exports.txt"
candidate_exports = artifacts / "candidate-exports.txt"
identity = workspace / "scripts/installed_identity.R"
verified_exports = Path(config["baseline_exports"])
assert sha(verified_exports) == "a0275964299d0956ab76bf56e4f315ff44f561c2ffe6966f0357eb37a0ec4e16"
baseline_exports.write_bytes(verified_exports.read_bytes())
perform(config["rscript"], "--vanilla", str(identity), str(package), str(candidate_exports))
source_hash = hashlib.sha256(subprocess.check_output(
    [config["git"], "ls-tree", "-r", "HEAD"], cwd=candidate)).hexdigest()
predicates = {
    "zero_check_errors_warnings_or_notes": log.rstrip().endswith("Status: OK"),
    "zero_failed_or_warning_tests": test_totals[:2] == (0, 0) and test_totals[3] > 0,
    "mandatory_skips_classified": len(skipped) == test_totals[2] and skipped <= allowed_skips,
    "public_exports_identical": baseline_exports.read_bytes() == candidate_exports.read_bytes(),
    "installed_identity_matches": len(candidate_exports.read_text().splitlines()) == 134,
    "artifact_identity_stable": sha(archive) == archive_hash and subprocess.check_output(
        [config["git"], "status", "--porcelain"], cwd=candidate) == source_before,
}
(workspace / "results/installed-manifest.json").write_text(json.dumps(inventory(package / "SEMANTICA"), indent=2))
(workspace / "results/P3.04-observation.json").write_text(json.dumps({
    "predicates": predicates, "commit": commit, "archive": str(archive),
    "candidate_archive_sha256": archive_hash, "source_git_inventory_sha256": source_hash,
    "installed_manifest_sha256": sha(workspace / "results/installed-manifest.json"),
    "test_totals": test_totals, "skips": sorted(skipped),
}, indent=2) + "\n")
if not all(predicates.values()):
    sys.exit("WITHHOLD_CANDIDATE")
