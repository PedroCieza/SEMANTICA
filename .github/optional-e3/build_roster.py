"""Freeze a prospective roster from public rules and seed-only metadata."""

import csv
import hashlib
import json
from pathlib import Path

from dispatch import METHODS, require


TOOLS = Path(__file__).resolve().parent
ROOT = TOOLS.parents[1]
DOMAIN = "SEMANTICA-MC-SCOPE-V1/optional-E3/12-pool/v1"
GROUPS = (
    ("positive", "clean_positive", 6),
    ("weak", "correctly_grouped_weak_negative", 3),
    ("duplicate", "infeasible_duplicate_negative", 3),
)


def allocate(label):
    digest = hashlib.sha256(f"{DOMAIN}/{label}".encode("ascii")).digest()
    return 1_700_000_000 + int.from_bytes(digest[:8], "big") % 400_000_000


def historical_metadata():
    runs = ROOT / "semantica_runs"
    paths = {
        runs / "pre-mc-qualification-v2-r2/registration-proposal-01/allocation.csv",
        *runs.glob("e3-*/allocation.csv"),
        *(runs / "pre-mc-qualification-v2-r2/source-repair-01").glob("e3-*/allocation.csv"),
    }
    require(all(path.is_file() for path in paths) and len(paths) >= 9, "historical E3 metadata incomplete")
    # The inline historical pilot has a distinct stream seed and per-selector
    # seeds. Include its whole declared interval as well as the Rev2 smoke.
    seeds = set(range(83100, 83150)) | set(range(83200, 83250)) | {98101, 98102, 98103, 192803011, 193000001}
    ids = {f"rev2-fixture-{i}" for i in range(1, 4)}
    evidence = {}
    for path in sorted(paths):
        evidence[path.relative_to(ROOT).as_posix()] = hashlib.sha256(path.read_bytes()).hexdigest()
        with path.open(encoding="utf-8-sig", newline="") as stream:
            for record in csv.DictReader(stream):
                if record.get("stage", "E3") != "E3":
                    continue
                for key in ("seed", "aco_seed", "pool_seed"):
                    if record.get(key):
                        seeds.add(int(record[key]))
                for key in ("case_id", "pool_id"):
                    if record.get(key):
                        ids.add(record[key])
    return seeds, ids, evidence


def build():
    seeds, ids, evidence = historical_metadata()
    roster = []
    for group, scenario, count in GROUPS:
        for i in range(1, count + 1):
            name = f"optional-e3-v1-{group}-{i:02}"
            require(name not in ids, f"historical pool ID collision: {name}")
            ids.add(name)
            pool_seed = allocate(f"{name}/pool")
            method_seeds = {method: allocate(f"{name}/{method}") for method in METHODS}
            order_seed = allocate(f"{name}/arm-order")
            assigned = (pool_seed, *method_seeds.values(), order_seed)
            require(len(set(assigned)) == len(assigned) and not (set(assigned) & seeds),
                    f"seed collision: {name}")
            seeds.update(assigned)
            order = sorted(METHODS, key=lambda method: hashlib.sha256(f"{order_seed}/{method}".encode()).digest())
            roster.append({"id": name, "group": group, "scenario": scenario, "pool_seed": pool_seed,
                           "method_seeds": method_seeds, "order_seed": order_seed, "order": order})
    return roster, {"domain": DOMAIN, "metadata_sha256": evidence, "generated_any_pool": False}


if __name__ == "__main__":
    roster, proof = build()
    for name, payload in (("roster.json", roster), ("seed-provenance.json", proof)):
        with (TOOLS / name).open("x", encoding="utf-8", newline="\n") as stream:
            json.dump(payload, stream, indent=2)
            stream.write("\n")
