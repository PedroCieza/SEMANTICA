"""Account for the two native E3 proposal phases from the committed candidate trace."""
from collections import Counter
import math


def account(events, budget, native=None, *, infeasible=False):
    ants = budget["ants"]
    warmup = budget["warmup_passes"]
    search = budget["search_iterations"]
    limit = budget["proposal_limit"]
    if ants * (warmup + search) != limit:
        raise ValueError("Inconsistent registered ACO schedule")
    counts = Counter()
    failed = Counter()
    keys = set()
    constructed = 0
    malformed = False
    for event in events:
        kind = event.get("event")
        if kind == "constructed":
            constructed += 1
        if kind != "proposal_scored":
            continue
        phase = event.get("phase")
        iteration = event.get("iteration")
        key = event.get("form_key")
        if (phase not in ("warmup", "search") or type(iteration) is not int or iteration < 1
                or not isinstance(key, str) or not key):
            malformed = True
        if phase not in ("warmup", "search") or type(iteration) is not int:
            phase, iteration = "unknown", 0
        counts[phase, iteration] += 1
        if isinstance(key, str) and key:
            keys.add(key)
        score = event.get("score")
        if type(score) not in (int, float) or not math.isfinite(score):
            failed[phase] += 1

    warmup_count = sum(n for (phase, _), n in counts.items() if phase == "warmup")
    search_count = sum(n for (phase, _), n in counts.items() if phase == "search")
    total = sum(counts.values())
    excess = (max(total, constructed) > limit or warmup_count > ants * warmup or search_count > ants * search
              or any(n > ants or (phase == "warmup" and i > warmup)
                     or (phase == "search" and i > search) for (phase, i), n in counts.items()))
    complete = False
    warmup_errors = None
    if infeasible:
        complete = not malformed and total == constructed == 0
    elif native is not None:
        iterations = native["search_iterations"]
        warmup_errors = native["warmup_evaluation_errors"]
        if type(iterations) is int and 0 <= iterations <= search:
            schedule = {("warmup", i): ants for i in range(1, warmup + 1)}
            schedule.update({("search", i): ants for i in range(1, iterations + 1)})
            complete = (not malformed and counts == schedule and constructed == total
                        and native["warmup_evaluations"] == warmup_count
                        and native["search_evaluations"] == search_count
                        and type(warmup_errors) is int and 0 <= warmup_errors <= failed["warmup"])
        elif type(iterations) is int and iterations > search:
            excess = True
    return {
        "disposition": "budget_exceeded" if excess else "complete" if complete else "incomplete",
        "trace_complete": complete and not excess,
        "warmup_proposals": warmup_count,
        "search_proposals": search_count,
        "total_proposals": total,
        "constructed_candidates": constructed,
        "unique_forms_visited": len(keys),
        "evaluation_failures": {
            "score_missing_or_nonfinite": sum(failed.values()),
            "warmup_score_missing_or_nonfinite": failed["warmup"],
            "search_score_missing_or_nonfinite": failed["search"],
            "native_warmup_errors": warmup_errors,
        },
        "form_keys": sorted(keys),
    }
