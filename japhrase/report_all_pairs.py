"""Local all-pairs plan for 2–30 anonymous UTF-8 reports.

Example: python -m japhrase.report_all_pairs --threshold .90 --exclude template.txt a.txt b.txt
Pass files in the same order on retry. --from-pair R01 R02 starts at that pair;
earlier pairs remain unverified by the new run. Uses existing whole-line comparison.
One invocation keeps the existing edit-distance budget and 50-candidate cap.
A conservative size bound may stop early; remaining pairs are not cleared.
--work-windows 100 explicitly permits up to 100 consecutive bounded windows
in the same invocation, with identical in-memory inputs and one 50-item cap.
Blank reports are set aside before scanning. It does not continue past a
nonblank pair the comparison itself cannot finish.
Use --expected-reports N with the independently planned count to catch omitted\nfiles before scanning. A matching count does not verify document membership.
--expected-roster PLAN reads an independently prepared, local JSON array of 2–30
lowercase SHA-256 strings, one per original file (repeats allowed). An exact
byte match is required before comparisons. This command never creates a plan or
verifies when one was made. Keep the plan local. `accepted` counts decoded
files, including blanks. A roster-checked run verifies membership in the supplied
plan only. Empty or whitespace-only reports leave their pairs unassessed.\nNo report contents, filenames, or plagiarism verdicts are returned.
"""
import argparse
import hashlib
import json
import math
import os
import re
from collections import Counter
from itertools import combinations

from . import report_candidates as core

MAX_REPORTS = 30
MAX_WORK_WINDOWS = 100
MAX_ROSTER_BYTES = 4096
SHA256 = re.compile(r"[0-9a-f]{64}")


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
    blank = {i for i, size in enumerate(sizes) if not size}
    notes.extend({"id": f"R{i + 1:02}", "reason": "blank_report"} for i in sorted(blank))
    available = core.MAX_CELLS
    completed = set()
    windows_used = 1
    if work_windows > 1:
        outcome["work_windows"] = {"allowed": work_windows, "used": windows_used}
    if start:
        notes.append({"reason": "earlier_pairs_not_in_this_run", "pairs": start})
    attempted = False
    for pair in plan[start:]:
        i, j = (int(tag[1:]) - 1 for tag in pair)
        if i in blank or j in blank:
            continue
        upper_bound = sizes[i] * sizes[j]
        # If a single pair has a pessimistic bound above the full budget,
        # it may spend the whole invocation budget (the core still enforces it).
        if attempted and upper_bound > available:
            if windows_used == work_windows:
                notes.append({"reason": "all_pairs_work_limit", "pair": pair})
                break
            windows_used += 1
            available = core.MAX_CELLS
            outcome["work_windows"]["used"] = windows_used
        attempted = True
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


def read_roster(path):
    with open(path, "rb") as handle:
        raw = handle.read(MAX_ROSTER_BYTES + 1)
    if len(raw) > MAX_ROSTER_BYTES:
        raise ValueError("roster exceeded byte limit")
    hashes = json.loads(raw)
    if not isinstance(hashes, list) or not 2 <= len(hashes) <= MAX_REPORTS or not all(
        isinstance(value, str) and SHA256.fullmatch(value) for value in hashes
    ):
        raise ValueError("invalid roster format")
    return hashes


def read_fingerprinted(path, identities, position, encoding):
    # Hash the exact same bounded bytes we decode into the comparison input.
    # A second open here would allow changes between checking and comparing.
    with open(path, "rb") as handle:
        stat = os.fstat(handle.fileno())
        if stat.st_ino:
            key = (stat.st_dev, stat.st_ino)
            if key in identities:
                raise core.DuplicateReport(identities[key], position)
            identities[key] = position
        data = handle.read(core.MAX_BYTES + 1)
    if len(data) > core.MAX_BYTES:
        raise ValueError("input_limit")
    try:
        report = data.decode(encoding, errors="strict")
    except UnicodeDecodeError:
        raise core.TextDecodeError(position, encoding) from None
    return report, hashlib.sha256(data).hexdigest()


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("files", nargs="+")
    parser.add_argument("--expected-reports", type=int, metavar="N",
                        help="independently planned report count (2–30)")
    parser.add_argument("--expected-roster", metavar="PLAN", help="local predeclared JSON array of SHA-256 strings")
    parser.add_argument("--threshold", type=float, default=.90)
    parser.add_argument("--exclude", help="local template file")
    parser.add_argument("--encoding", default="utf-8-sig", metavar="{utf-8-sig,cp932}")
    parser.add_argument("--from-pair", nargs=2, metavar=("R01", "R02"))
    parser.add_argument("--work-windows", type=int, default=1, metavar="N",
                        help=f"explicitly run up to N bounded windows (1–{MAX_WORK_WINDOWS})")
    args = parser.parse_args(argv)
    outcome = new_result([])
    reports = []
    expected = args.expected_reports
    remaining = None
    try:
        if args.expected_roster is not None:
            try:
                roster = read_roster(args.expected_roster)
            except (OSError, ValueError):
                outcome["not_assessed"].append({"reason": "invalid_or_unreadable_roster"})
                return finish(outcome, args, reports, expected)
            expected = len(roster)
            remaining = Counter(roster)
        plan = plan_pairs(len(args.files) if expected is None else expected)
        outcome = new_result(plan)
        if remaining is not None and args.expected_reports not in (None, expected):
            outcome["not_assessed"].append({"reason": "roster_count_conflict"})
            return finish(outcome, args, reports, expected)
        if expected is not None and expected != len(args.files):
            outcome["not_assessed"].append({"reason": "report_count_mismatch"})
            return finish(outcome, args, reports, expected)
        if not math.isfinite(args.threshold) or not .5 <= args.threshold <= 1:
            raise ValueError("invalid_threshold")
        if args.encoding not in ("utf-8-sig", "cp932"):
            raise ValueError("invalid_encoding")
        if not 1 <= args.work_windows <= MAX_WORK_WINDOWS:
            raise ValueError("invalid_work_windows")
        start = plan.index(tuple(sorted(args.from_pair))) if args.from_pair else 0
        identities = {}
        unexpected = []
        for i, path in enumerate(args.files, 1):
            position = f"R{i:02}"
            if remaining is None:
                reports.append(core.read_text(path, identities=identities, position=position,
                                              encoding=args.encoding))
                continue
            report, fingerprint = read_fingerprinted(path, identities, position, args.encoding)
            reports.append(report)
            if remaining[fingerprint]:
                remaining[fingerprint] -= 1
            else:
                unexpected.append(position)
        if unexpected:
            outcome["not_assessed"].append({"reason": "roster_mismatch", "unexpected_inputs": unexpected,
                                            "missing_count": sum(remaining.values())})
            return finish(outcome, args, reports, expected)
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
    return finish(outcome, args, reports, expected)


def finish(outcome, args, reports, expected):
    if args.expected_reports is not None or args.expected_roster is not None:
        outcome["report_counts"] = {"planned": expected,
                                    "provided": len(args.files), "accepted": len(reports)}
    print(json.dumps(outcome, ensure_ascii=False))
    return 2 if outcome["remaining_pairs"] or outcome["not_assessed"] else 0


if __name__ == "__main__":
    raise SystemExit(main())
