"""Run with: python -m examples.report_review_demo (synthetic data only)."""
import contextlib
import io
import json
from pathlib import Path
from tempfile import TemporaryDirectory

from japhrase.report_candidates import main as review_cli

MATCH = "観測地点を校庭の東側に設けて毎朝八時に気温と雲の割合を記録し前日との差を比べた。"
COMMON = "観察結果は授業で配布された課題の手順に従い所定の提出用紙で報告してください。"
QUOTE = "分類には形だけではなく観察された季節と地域の気候条件も参考にする必要がある。"
OTHER = "深海の堆積物について陸地から流入した成分と海底で生じた成分を分けて検討した。"
REPORTS = {
    "a.txt": COMMON + "\n> " + QUOTE + "\n" + MATCH,
    "b.txt": COMMON + "\n> " + QUOTE + "\n" + MATCH,
    "c.txt": COMMON + "\n> " + QUOTE + "\n" + MATCH[:16] + "\n" + MATCH[16:],
    "d.txt": COMMON + "\n> " + QUOTE + "\n" + OTHER,
    "template.txt": COMMON,
    "oversize.txt": "短い行\n" * 61,
    "repeat-a.txt": "\n".join([MATCH] * 52),
    "repeat-b.txt": "\n".join([MATCH] * 52),
}


def call(*args):
    output = io.StringIO()
    with contextlib.redirect_stdout(output):
        code = review_cli(list(map(str, args)))
    return code, json.loads(output.getvalue())


def exercise(paths):
    reports = [paths[f"{letter}.txt"] for letter in "abcd"]
    baseline_code, baseline = call("--threshold", "1", "--show-prevalence", *reports)
    common_hits = [row for row in baseline["candidates"] if row["lines"] == [1, 1]]
    review_code, reviewed = call("--threshold", "1", "--exclude", paths["template.txt"],
                                 "--show-prevalence", "--join-adjacent", *reports)
    pair_rows = {tuple(row["pair"]): row for row in reviewed["candidates"]}
    duplicate_code, duplicate = call(reports[0], reports[0])
    limit_code, limited = call(reports[0], paths["oversize.txt"])
    retry_reports = [paths["repeat-a.txt"], paths["repeat-b.txt"], paths["d.txt"]]
    retry_args = ("--pair", "R01", "R02", "--show-prevalence")
    cutoff_code, cutoff = call(*retry_args, *retry_reports)
    scoped_code, scoped = call(*retry_args, "--line-range", "51:51", "52:52", *retry_reports)
    checks = {
        "shared_template_four_of_four": baseline_code == 0 and len(common_hits) == 6
        and all(row["exact_line_documents"] == [4, 4] for row in common_hits),
        "template_and_quote_excluded": review_code == 0 and
        set(pair_rows) == {("R01", "R02"), ("R01", "R03"), ("R02", "R03")}
        and all(row["lines"] == [3, 3] for row in reviewed["candidates"]),
        "independent_equal_files_remain_review_candidates":
        pair_rows.get(("R01", "R02"), {}).get("exact_line_documents") == [2, 2]
        and pair_rows.get(("R01", "R02"), {}).get("status") == "要確認",
        "wrap_shift_keeps_original_line_range":
        pair_rows.get(("R01", "R03"), {}).get("line_ranges") == [[3, 3], [3, 4]],
        "same_file_stops_before_comparison": duplicate_code == 2 and not duplicate["candidates"]
        and duplicate["not_assessed"] == [
            {"reason": "duplicate_report_file", "inputs": ["R01", "R02"]},
        ],
        "oversize_not_reported_as_clear": limit_code == 2 and not limited["candidates"]
        and {"id": "R02", "reason": "input_limit"} in limited["not_assessed"],
        "candidate_cap_then_scoped_retry_still_leaves_other_lines_unassessed":
        cutoff_code == 2 and bool(cutoff["candidates"])
        and {"reason": "candidate_limit"} in cutoff["not_assessed"]
        and scoped_code == 0 and scoped.get("selected_pair") == ["R01", "R02"]
        and len(scoped["candidates"]) == 1 and scoped["candidates"][0]["lines"] == [51, 52]
        and cutoff.get("prevalence") == scoped.get("prevalence")
        and scoped.get("prevalence", {}).get("eligible_reports") == 3
        and scoped.get("comparison_scope") == {
            "kind": "selected_line_ranges", "line_ranges": {"R01": [51, 51], "R02": [52, 52]},
            "outside_selected_ranges": "not_assessed",
        },
        "outputs_contain_no_source_text_or_paths": all(
            value not in json.dumps((baseline, reviewed, duplicate, limited, cutoff, scoped), ensure_ascii=False)
            for value in (MATCH, COMMON, QUOTE, OTHER, *map(str, paths.values()))
        ),
    }
    return {
        "checks": checks, "review_candidates": reviewed["candidates"],
        "bounded_retry": {
            "initial": {"status": cutoff["status"], "candidate_count": len(cutoff["candidates"])},
            "retry": {"status": scoped["status"], "scope": scoped.get("comparison_scope"),
                      "candidates": scoped["candidates"]},
        },
        "note": "要確認は剽窃の判定ではありません。指定外の行は未照合です。",
    }


def main():
    with TemporaryDirectory() as directory:
        paths = {name: Path(directory) / name for name in REPORTS}
        for name, content in REPORTS.items():
            paths[name].write_text(content, encoding="utf-8")
        outcome = exercise(paths)
    print(json.dumps(outcome, ensure_ascii=False, indent=2))
    return 0 if all(outcome["checks"].values()) else 1


if __name__ == "__main__":
    raise SystemExit(main())
