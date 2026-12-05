"""Local all-pairs plan for 2–30 anonymous UTF-8 reports.

Example: python -m japhrase.report_all_pairs --threshold .90 --exclude template.txt a.txt b.txt
Pass files in the same order on retry. --from-pair R01 R02 starts at that pair;
earlier pairs remain unverified by the new run. Uses existing whole-line comparison.
One invocation keeps the existing edit-distance budget and 50-candidate cap.
A conservative size bound may stop early; remaining pairs are not cleared.
--work-windows 100 explicitly permits up to 100 consecutive bounded windows
in the same invocation, with identical in-memory inputs and one 50-item cap.
It does not continue past a pair the comparison itself cannot finish.
Use --expected-reports N with the independently planned count to catch omitted\nfiles before scanning. A matching count does not verify document membership.\nNo report contents, filenames, or plagiarism verdicts are returned.
"""
import argparse
import json
import math
from itertools import combinations

from . import report_candidates as core

MAX_REPORTS = 30
MAX_WORK_WINDOWS = 100


def plan_pairs(count):
    if not 2 <= count <= MAX_REPORTS:
        raise ValueError("invalid_report_count")
    return list(combinations((f"R{i:02}" for i in range(1, count + 1)), 2))


def new_result(plan):
    return {"status": "判定不能を含む", "pair_plan": plan, "completed_pairs": 0,
            "remaining_pairs": list(plan), "candidates": [], "not_assessed": []}


def scan_pairs(reports, plan, *, threshold=.90, exclusions=(), start=0, work_windows=1):
    outcome = new_result(plan)
    candidates, notes = outcome["candidates"], outcome["not_assessed"]
    # Every candidate unit is a normalized whole original line. The product
    # of total normalized characters bounds all edit-distance cell charges
    # even when the existing scanner excludes some lines or prunes pairs.
    sizes = [sum(len(core.normalize(line)) for line in text.splitlines()) for text in reports]
    available = core.MAX_CELLS
    completed = set()
    windows_used = 1
    if work_windows > 1:
        outcome["work_windows"] = {"allowed": work_windows, "used": windows_used}
    if start:
        notes.append({"reason": "earlier_pairs_not_in_this_run", "pairs": start})
    for index, pair in enumerate(plan[start:], start):
        i, j = (int(tag[1:]) - 1 for tag in pair)
        upper_bound = sizes[i] * sizes[j]
        # If a single pair has a pessimistic bound above the full budget,
        # it may spend the whole invocation budget (the core still enforces it).
        if index != start and upper_bound > available:
            if windows_used == work_windows:
                notes.append({"reason": "all_pairs_work_limit", "pair": pair})
                break
            windows_used += 1
            available = core.MAX_CELLS
            outcome["work_windows"]["used"] = windows_used
        available -= min(upper_bound, available)
        answer = core.scan([reports[i], reports[j]], threshold=threshold, exclusions=exclusions)
        for row in answer["candidates"][:core.MAX_CANDIDATES - len(candidates)]:
            candidates.append(dict(row, pair=pair))
        for note in answer["not_assessed"]:
            item = dict(note, pair=pair)
            if item.get("id") in ("R01", "R02"):
                item["id"] = pair[int(item["id"][1:]) - 1]
            notes.append(item)
        # A pair whose candidate list was pruned by the overall cap is not
        # recorded as complete, even if its own local scan finished.
        if len(candidates) == core.MAX_CANDIDATES:
            notes.append({"reason": "all_pairs_candidate_limit", "pair": pair})
            break
        if not answer["not_assessed"]:
            completed.add(pair)
        elif work_windows > 1:
            # Not a global-window stop: restarting the same pair unchanged
            # cannot resolve its own window/cell/candidate limitations.
            break
    outcome["completed_pairs"] = len(completed)
    outcome["remaining_pairs"] = [pair for pair in plan if pair not in completed]
    if not outcome["remaining_pairs"]:
        outcome["status"] = "候補抽出のみ"
    return outcome


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("files", nargs="+")
    parser.add_argument("--expected-reports", type=int, metavar="N",
                        help="independently planned report count (2–30)")
    parser.add_argument("--threshold", type=float, default=.90)
    parser.add_argument("--exclude", help="local template file")
    parser.add_argument("--encoding", default="utf-8-sig", metavar="{utf-8-sig,cp932}")
    parser.add_argument("--from-pair", nargs=2, metavar=("R01", "R02"))
    parser.add_argument("--work-windows", type=int, default=1, metavar="N",
                        help=f"explicitly run up to N bounded windows (1–{MAX_WORK_WINDOWS})")
    args = parser.parse_args(argv)
    outcome = new_result([])
    reports = []
    try:
        expected = args.expected_reports
        plan = plan_pairs(len(args.files) if expected is None else expected)
        outcome = new_result(plan)
        if expected is not None and expected != len(args.files):
            outcome["not_assessed"].append({"reason": "report_count_mismatch"})
            return finish(outcome, args, reports)
        if not math.isfinite(args.threshold) or not .5 <= args.threshold <= 1:
            raise ValueError("invalid_threshold")
        if args.encoding not in ("utf-8-sig", "cp932"):
            raise ValueError("invalid_encoding")
        if not 1 <= args.work_windows <= MAX_WORK_WINDOWS:
            raise ValueError("invalid_work_windows")
        start = plan.index(tuple(sorted(args.from_pair))) if args.from_pair else 0
        identities = {}
        for i, path in enumerate(args.files, 1):
            reports.append(core.read_text(path, identities=identities, position=f"R{i:02}",
                                          encoding=args.encoding))
        exclusions = (core.read_text(args.exclude, position="exclusions", encoding=args.encoding)
                      .splitlines() if args.exclude else ())
        outcome = scan_pairs(reports, plan, threshold=args.threshold, exclusions=exclusions, start=start,
                             work_windows=args.work_windows)
    except core.DuplicateReport as exc:
        outcome["not_assessed"].append({"reason": "duplicate_report_file", "inputs": exc.positions})
    except core.TextDecodeError as exc:
        outcome["not_assessed"].append({"reason": "decode_error", "input": exc.position,
                                        "encoding": exc.encoding})
    except (OSError, ValueError):
        outcome["not_assessed"].append({"reason": "invalid_or_unreadable_input"})
    return finish(outcome, args, reports)


def finish(outcome, args, reports):
    if args.expected_reports is not None:
        outcome["report_counts"] = {"planned": args.expected_reports,
                                    "provided": len(args.files), "accepted": len(reports)}
    print(json.dumps(outcome, ensure_ascii=False))
    return 2 if outcome["remaining_pairs"] or outcome["not_assessed"] else 0


if __name__ == "__main__":
    raise SystemExit(main())
