import contextlib
import io
import json
import unittest
from types import SimpleNamespace
from unittest.mock import patch

from japhrase import report_candidates as tool


COPY = "校庭の東側にある観測地点で毎朝八時に気温と雲量を記録して日ごとの差を調べた。"
OTHER = "海岸植物の分布図を作成するため異なる岩場の標本を照合し形態ごとに分類した。"


class ReportCandidates(unittest.TestCase):
    def test_exact_copy_and_one_insertion(self):
        exact = tool.scan([COPY, COPY])["candidates"][0]
        near = tool.scan([COPY, COPY[:10] + "新" + COPY[10:]])["candidates"][0]
        self.assertEqual((exact["distance"], exact["score"], exact["status"]), (0, 1.0, "要確認"))
        self.assertEqual(near["distance"], 1)
        self.assertAlmostEqual(near["score"], len(COPY) / (len(COPY) + 1), places=6)
        self.assertEqual(tool.scan([COPY, COPY + "新"], threshold=1)["candidates"], [])

    def test_partial_copy_uses_original_line_numbers_without_text(self):
        out = tool.scan(["冒頭\n" + COPY, OTHER + "\n\n" + COPY])
        row = out["candidates"][0]
        self.assertEqual((row["pair"], row["lines"]), (["R01", "R02"], [2, 3]))
        self.assertNotIn(COPY, json.dumps(out, ensure_ascii=False))

    def test_short_template_quoted_and_unrelated_material(self):
        common = "次の指示に従って観察結果をまとめて所定の提出用紙に記入してください。"
        out = tool.scan([common + "\n短い句\n> " + COPY + "\n" + OTHER,
                         common + "\n短い句\n> " + COPY + "\n" + COPY],
                        exclusions=[common])
        self.assertEqual(out["candidates"], [])
        self.assertEqual(out["not_assessed"], [])

    def test_limits_are_unknown_not_clean(self):
        with patch.object(tool, "MAX_CELLS", 1):
            out = tool.scan([COPY, COPY + "追"])
        self.assertEqual(out["status"], "判定不能を含む")
        self.assertEqual(out["not_assessed"], [{"reason": "work_limit"}])

    def test_cli_no_file_paths_or_source_text(self):
        stdout = io.StringIO()
        with patch.object(tool, "read_text", return_value=COPY), contextlib.redirect_stdout(stdout):
            code = tool.main(["private-left.txt", "private-right.txt"])
        self.assertEqual(code, 0)
        self.assertNotIn("private-", stdout.getvalue())
        self.assertNotIn(COPY, stdout.getvalue())
        self.assertEqual(json.loads(stdout.getvalue())["candidates"][0]["pair"], ["R01", "R02"])


    def test_optional_window_recovers_wrap_shift_without_changing_default(self):
        left = COPY[:13] + "\n" + COPY[13:]
        right = COPY[:26] + "\n" + COPY[26:]
        self.assertEqual(tool.scan([left, right])["candidates"], [])
        hit = tool.scan([left, right], threshold=1, join_adjacent=True)["candidates"][0]
        self.assertEqual((hit["distance"], hit["line_ranges"]), (0, [[1, 2], [1, 2]]))
        ordinary = tool.scan([COPY, COPY])["candidates"][0]
        self.assertEqual(set(ordinary), {"pair", "lines", "distance", "score", "status"})
        self.assertEqual(ordinary["lines"], [1, 1])

    def test_window_does_not_join_across_blank_quote_or_excluded_lines(self):
        for delimiter in ("", "> quotation", "known template"):
            with self.subTest(delimiter=delimiter):
                wrapped = COPY[:16] + "\n" + delimiter + "\n" + COPY[16:]
                out = tool.scan([COPY, wrapped], threshold=1, join_adjacent=True,
                                exclusions=["known template"])
                self.assertEqual(out["candidates"], [])

    def test_wrapped_exclusion_stays_excluded_and_budget_still_applies(self):
        wrapped = COPY[:16] + "\n" + COPY[16:]
        self.assertEqual(tool.scan([COPY, wrapped], threshold=1, join_adjacent=True,
                                   exclusions=[COPY])["candidates"], [])
        with patch.object(tool, "MAX_CELLS", 1):
            out = tool.scan([COPY + "追", wrapped], join_adjacent=True)
        self.assertIn({"reason": "work_limit"}, out["not_assessed"])


    def test_prevalence_counts_reports_not_repeated_lines_and_never_filters(self):
        reports = [COPY + "\n" + COPY + "\n" + OTHER, COPY + "\n" + OTHER, COPY, COPY]
        base = tool.scan(reports, threshold=1)
        out = tool.scan(reports, threshold=1, show_prevalence=True)
        self.assertEqual(out["prevalence"], {"eligible_reports": 4, "input_reports": 4,
                                             "status": "context_only"})
        paired = [x for x in out["candidates"] if x["pair"] == ["R01", "R02"]]
        self.assertEqual({tuple(x["exact_line_documents"]) for x in paired}, {(4, 4), (2, 2)})
        self.assertEqual([{k: v for k, v in x.items() if k != "exact_line_documents"}
                          for x in out["candidates"]], base["candidates"])
        self.assertNotIn("prevalence", base)

    def test_prevalence_low_sample_and_filtered_quotes(self):
        out = tool.scan([COPY, COPY, "> " + COPY, OTHER], threshold=1,
                        exclusions=[OTHER], show_prevalence=True)
        self.assertEqual(out["prevalence"], {"eligible_reports": 2, "input_reports": 4,
                                             "status": "insufficient_reports"})
        self.assertEqual(out["candidates"][0]["exact_line_documents"], [2, 2])

    def test_prevalence_does_not_treat_joined_windows_as_lines(self):
        wrapped = COPY[:16] + "\n" + COPY[16:]
        out = tool.scan([COPY, wrapped, COPY], threshold=1,
                        join_adjacent=True, show_prevalence=True)
        hit = next(x for x in out["candidates"] if x["pair"] == ["R01", "R02"])
        self.assertEqual(hit["exact_line_documents"], [2, None])


    def test_file_identity_rejects_same_argument_and_alias_without_leaking_paths(self):
        for aliases in (("p.txt", "p.txt"), ("p.txt", "./p.txt"), ("p.txt", "link.txt")):
            with self.subTest(aliases=aliases):
                code, output = self.identity_cli(aliases, [11, 11])
                self.assertEqual(code, 2)
                self.assertEqual(output["candidates"], [])
                self.assertEqual(output["not_assessed"], [
                    {"reason": "duplicate_report_file", "inputs": ["R01", "R02"]},
                ])

    def test_distinct_files_with_identical_content_are_not_deduplicated(self):
        code, output = self.identity_cli(("p.txt", "q.txt", "r.txt"), [11, 12, 13])
        self.assertEqual(code, 0)
        self.assertEqual(output["prevalence"]["eligible_reports"], 3)
        self.assertEqual(len(output["candidates"]), 3)
        self.assertEqual(output["candidates"][0]["exact_line_documents"], [3, 3])

    def identity_cli(self, paths, inodes):
        handles = []
        for idx in range(len(inodes)):
            handle = io.BytesIO(COPY.encode("utf-8"))
            handle.fileno = lambda idx=idx: idx
            handles.append(handle)
        stdout = io.StringIO()
        with patch.object(tool, "open", side_effect=handles, create=True), patch.object(
            tool.os, "fstat", side_effect=lambda fd: SimpleNamespace(st_dev=7, st_ino=inodes[fd])
        ), contextlib.redirect_stdout(stdout):
            code = tool.main(["--show-prevalence", *paths])
        return code, json.loads(stdout.getvalue())


    def test_explicit_encoding_keeps_bom_defaults_and_accepts_cp932_strictly(self):
        for texts, args in (
            ([COPY.encode("utf-8"), COPY.encode("utf-8-sig")], []),
            ([COPY.encode("cp932"), COPY.encode("cp932")], ["--encoding", "cp932"]),
        ):
            with self.subTest(args=args):
                code, result = self.encoding_cli(texts, args)
                self.assertEqual(code, 0)
                self.assertEqual(result["candidates"][0]["distance"], 0)

    def test_decode_error_is_distinct_and_anonymous(self):
        for bad, encoding in ((COPY.encode("cp932"), "utf-8-sig"),
                              (b"\x82", "cp932"), ("あ".encode("utf-8"), "cp932")):
            with self.subTest(encoding=encoding, bad_len=len(bad)):
                code, result = self.encoding_cli([COPY.encode(encoding), bad],
                                                 ["--encoding", encoding])
                self.assertEqual(code, 2)
                self.assertEqual(result["candidates"], [])
                self.assertEqual(result["not_assessed"], [
                    {"reason": "decode_error", "input": "R02", "encoding": encoding},
                ])

    def test_exclusion_decode_error_has_no_path_and_io_keeps_generic_reason(self):
        code, result = self.encoding_cli([COPY.encode(), COPY.encode(), b"\xff"],
                                         ["--exclude", "private-template.txt"])
        self.assertEqual(code, 2)
        self.assertEqual(result["not_assessed"], [
            {"reason": "decode_error", "input": "exclusions", "encoding": "utf-8-sig"},
        ])
        stdout = io.StringIO()
        with patch.object(tool, "open", side_effect=OSError("private path"), create=True), \
             contextlib.redirect_stdout(stdout):
            self.assertEqual(tool.main(["p.txt", "q.txt"]), 2)
        self.assertNotIn("private", stdout.getvalue())
        self.assertEqual(json.loads(stdout.getvalue())["not_assessed"], [
            {"reason": "invalid_or_unreadable_input"},
        ])

    def encoding_cli(self, encoded, options):
        handles = []
        for idx, data in enumerate(encoded):
            handle = io.BytesIO(data)
            handle.fileno = lambda idx=idx: idx
            handles.append(handle)
        stdout = io.StringIO()
        with patch.object(tool, "open", side_effect=handles, create=True), patch.object(
            tool.os, "fstat", side_effect=lambda fd: SimpleNamespace(st_dev=7, st_ino=fd + 1)
        ), contextlib.redirect_stdout(stdout):
            code = tool.main([*options, "private-p.txt", "private-q.txt"])
        self.assertNotIn("private", stdout.getvalue())
        return code, json.loads(stdout.getvalue())


    def test_candidate_limit_classifies_completed_partial_and_unstarted_pairs(self):
        reports = [COPY, COPY, COPY + "\n" + COPY, COPY]
        with patch.object(tool, "read_text", side_effect=reports), patch.object(
            tool, "MAX_CANDIDATES", 2
        ), contextlib.redirect_stdout(io.StringIO()) as out:
            self.assertEqual(tool.main(["a.txt", "b.txt", "c.txt", "d.txt"]), 2)
        result = json.loads(out.getvalue())
        self.assertEqual([row["pair"] for row in result["candidates"]],
                         [["R01", "R02"], ["R01", "R03"]])
        self.assertEqual(result["pair_coverage"], {
            "scope": "eligible_units_only", "completed": [["R01", "R02"]],
            "partial": [["R01", "R03"]],
            "not_started": [["R01", "R04"], ["R02", "R03"], ["R02", "R04"], ["R03", "R04"]],
        })

    def test_budget_at_first_unit_does_not_count_as_started(self):
        reports = [COPY, COPY, COPY + "追"]
        with patch.object(tool, "read_text", side_effect=reports), patch.object(
            tool, "MAX_CELLS", 1
        ), contextlib.redirect_stdout(io.StringIO()) as out:
            self.assertEqual(tool.main(["a.txt", "b.txt", "c.txt"]), 2)
        result = json.loads(out.getvalue())
        self.assertEqual(len(result["candidates"]), 1)
        self.assertEqual(result["pair_coverage"], {
            "scope": "eligible_units_only", "completed": [["R01", "R02"]], "partial": [],
            "not_started": [["R01", "R03"], ["R02", "R03"]],
        })

    def test_cap_on_last_unit_records_pair_as_completed_without_muting_limit(self):
        with patch.object(tool, "MAX_CANDIDATES", 1):
            result = tool.scan([COPY, COPY])
        self.assertEqual(result["pair_coverage"]["completed"], [["R01", "R02"]])
        self.assertEqual(result["pair_coverage"]["partial"], [])
        self.assertEqual(result["not_assessed"], [{"reason": "candidate_limit"}])


    def test_selected_pair_preserves_positions_denominator_and_default(self):
        reports = [COPY, COPY, COPY, OTHER]
        baseline = tool.scan(reports, show_prevalence=True)
        with patch.object(tool, "read_text", side_effect=reports), contextlib.redirect_stdout(
            io.StringIO()
        ) as out:
            self.assertEqual(tool.main(["--show-prevalence", "--pair", "R03", "R02",
                                        "a.txt", "b.txt", "c.txt", "d.txt"]), 0)
        result = json.loads(out.getvalue())
        self.assertEqual(result["selected_pair"], ["R02", "R03"])
        self.assertEqual(result["prevalence"], baseline["prevalence"])
        self.assertEqual(result["prevalence"]["eligible_reports"], 4)
        self.assertEqual(result["candidates"], [
            row for row in baseline["candidates"] if row["pair"] == ["R02", "R03"]
        ])
        self.assertEqual(result["candidates"][0]["exact_line_documents"], [3, 3])
        self.assertNotIn("selected_pair", tool.scan(reports, pair=None))

    def test_invalid_selections_fail_without_reading_files(self):
        for pair in (("R01", "R01"), ("R01", "R03"), ("private", "R02")):
            with self.subTest(pair=pair), patch.object(tool, "read_text") as read, \
                 contextlib.redirect_stdout(io.StringIO()) as out:
                self.assertEqual(tool.main(["--pair", *pair, "a.txt", "b.txt"]), 2)
                read.assert_not_called()
                self.assertEqual(json.loads(out.getvalue())["not_assessed"],
                                 [{"reason": "invalid_pair"}])

    def test_a_selected_pair_can_still_exceed_its_budget(self):
        with patch.object(tool, "MAX_CELLS", 1):
            result = tool.scan([COPY, COPY, COPY + "追"], pair=("R02", "R03"))
        self.assertEqual(result["selected_pair"], ["R02", "R03"])
        self.assertEqual(result["status"], "判定不能を含む")
        self.assertEqual(result["pair_coverage"]["not_started"], [["R02", "R03"]])


    def test_line_ranges_keep_argument_pair_positions_original_lines_and_batch_counts(self):
        reports = [COPY, OTHER + "\n" + COPY + "\n" + OTHER, COPY + "\n" + OTHER]
        with patch.object(tool, "read_text", side_effect=reports), contextlib.redirect_stdout(
            io.StringIO()
        ) as out:
            self.assertEqual(tool.main(["--show-prevalence", "--pair", "R03", "R02",
                                        "--line-range", "1:1", "2:2", "a", "b", "c"]), 0)
        result = json.loads(out.getvalue())
        self.assertEqual(result["comparison_scope"], {
            "kind": "selected_line_ranges", "line_ranges": {"R02": [2, 2], "R03": [1, 1]},
            "outside_selected_ranges": "not_assessed",
        })
        self.assertEqual(result["candidates"][0]["lines"], [2, 1])
        self.assertEqual(result["candidates"][0]["exact_line_documents"], [3, 3])
        self.assertEqual(result["prevalence"]["eligible_reports"], 3)
        self.assertNotIn("comparison_scope", tool.scan(reports, pair=("R02", "R03")))

    def test_line_range_errors_and_ineligible_selection_are_not_clear(self):
        for args in (["--line-range", "1:1", "1:1"],
                     ["--pair", "R01", "R02", "--line-range", "2:1", "1:1"],
                     ["--pair", "R01", "R02", "--line-range", "1:2", "1:1"]):
            with self.subTest(args=args), patch.object(tool, "read_text", return_value=COPY), \
                 contextlib.redirect_stdout(io.StringIO()) as out:
                self.assertEqual(tool.main([*args, "a", "b"]), 2)
                self.assertEqual(json.loads(out.getvalue())["not_assessed"], [
                    {"reason": "invalid_line_range"},
                ])
        out = tool.scan(["短い\n" + COPY, COPY], pair=("R01", "R02"), line_ranges=("1:1", "1:1"))
        self.assertEqual(out["status"], "判定不能を含む")
        self.assertIn({"reason": "selected_pair_no_eligible_units"}, out["not_assessed"])

    def test_line_range_does_not_use_windows_crossing_an_edge(self):
        wrapped = COPY[:16] + "\n" + COPY[16:]
        out = tool.scan([COPY, wrapped], threshold=1, join_adjacent=True,
                        pair=("R01", "R02"), line_ranges=("1:1", "2:2"))
        self.assertEqual(out["candidates"], [])
        whole = tool.scan([COPY, wrapped], threshold=1, join_adjacent=True,
                          pair=("R01", "R02"), line_ranges=("1:1", "1:2"))
        self.assertEqual(whole["candidates"][0]["line_ranges"], [[1, 1], [1, 2]])
        self.assertEqual(whole["comparison_scope"]["outside_selected_ranges"], "none")


    def test_sentence_mode_catches_local_sentence_without_exposing_it(self):
        reports = [OTHER * 3 + COPY, ("別の材料の構造を調べてからその表を示した。" * 4) + COPY]
        self.assertEqual(tool.scan(reports)["candidates"], [])
        with patch.object(tool, "read_text", side_effect=reports), contextlib.redirect_stdout(
            io.StringIO()
        ) as out:
            self.assertEqual(tool.main(["--pair", "R01", "R02", "--sentences", "a", "b"]), 0)
        outcome = json.loads(out.getvalue())
        self.assertEqual(outcome["comparison_unit"], "sentence")
        self.assertEqual(len(outcome["candidates"]), 1)
        self.assertEqual(outcome["candidates"][0]["lines"], [1, 1])
        self.assertEqual(outcome["candidates"][0]["distance"], 0)
        self.assertNotIn(COPY, out.getvalue())

    def test_sentence_mode_keeps_exclusions_quotes_and_short_fragments_out(self):
        template = "観察した事柄は資料を出典とともに添付して所定の用紙で提出してください。"
        left = OTHER + "短い。" + template + "\n> " + COPY
        right = COPY + "短い。" + template + "\n> " + OTHER
        result = tool.scan([left, right], threshold=1, pair=("R01", "R02"), sentences=True,
                           exclusions=[template])
        self.assertEqual(result["candidates"], [])
        self.assertEqual(result["not_assessed"], [])

    def test_sentence_mode_requires_one_pair_and_reports_unit_cap(self):
        reports = [((COPY + OTHER) * 2 + "\n") * 16, COPY]
        with patch.object(tool, "read_text", side_effect=reports), contextlib.redirect_stdout(
            io.StringIO()
        ) as out:
            self.assertEqual(tool.main(["--pair", "R01", "R02", "--sentences", "a", "b"]), 2)
        result = json.loads(out.getvalue())
        self.assertIn({"id": "R01", "reason": "sentence_unit_limit"}, result["not_assessed"])
        self.assertEqual(len(result["candidates"]), 30)
        for opts in ([], ["--pair", "R01", "R02", "--join-adjacent"]):
            with patch.object(tool, "read_text") as read, contextlib.redirect_stdout(io.StringIO()) as out:
                self.assertEqual(tool.main(["--sentences", *opts, "a", "b"]), 2)
                read.assert_not_called()
                self.assertEqual(json.loads(out.getvalue())["not_assessed"], [
                    {"reason": "invalid_sentence_mode"},
                ])


if __name__ == "__main__":
    unittest.main()
