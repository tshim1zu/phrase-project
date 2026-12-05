"""Synthetic contract for the bounded cross-batch review entry point."""
import contextlib
import hashlib
import io
import json
import unittest
from types import SimpleNamespace
from unittest.mock import patch

from japhrase import report_all_pairs as tool


class AllPairReview(unittest.TestCase):
    def test_thirty_distinct_inputs_plan_all_unique_pairs_and_find_cross_batch_copy(self):
        reports = [chr(0x4e00 + i) * 40 for i in range(30)]
        reports[12] = reports[0]
        plan = tool.plan_pairs(len(reports))
        result = tool.scan_pairs(reports, plan, threshold=1)
        self.assertEqual(len(plan), 435)
        self.assertEqual(len(set(plan)), 435)
        self.assertEqual(result["completed_pairs"], 435)
        self.assertEqual(result["remaining_pairs"], [])
        self.assertEqual([row["pair"] for row in result["candidates"]], [("R01", "R13")])

    def test_blank_report_leaves_only_its_pairs_unassessed(self):
        for empty in ("", " \t\n\u3000"):
            for windows in (1, 2):
                with self.subTest(empty=empty, windows=windows):
                    result = tool.scan_pairs([empty, "晴" * 40, "晴" * 40], tool.plan_pairs(3),
                                             threshold=1, work_windows=windows)
                    self.assertEqual(result["status"], "判定不能を含む")
                    self.assertEqual(result["completed_pairs"], 1)
                    self.assertEqual(result["remaining_pairs"], [("R01", "R02"), ("R01", "R03")])
                    self.assertEqual([row["pair"] for row in result["candidates"]], [("R02", "R03")])
                    self.assertEqual(result["not_assessed"], [{"id": "R01", "reason": "blank_report"}])

    def test_exact_roster_does_not_clear_blank_comparison(self):
        inputs = {"synthetic.txt": "晴".encode() * 40, "blank.txt": "\u3000\n".encode("utf-8-sig")}
        plan = json.dumps([hashlib.sha256(raw).hexdigest() for raw in inputs.values()]).encode()
        raw_data = dict(inputs, plan=plan)
        class Bytes(io.BytesIO):
            def __init__(self, path):
                super().__init__(raw_data[path])
                self.fd = ord(path[0])

            def fileno(self):
                return self.fd

        output = io.StringIO()
        with patch.object(tool, "open", side_effect=lambda path, mode: Bytes(path), create=True), \
             patch.object(tool.os, "fstat", side_effect=lambda fd: SimpleNamespace(st_dev=0, st_ino=fd)), \
             contextlib.redirect_stdout(output):
            self.assertEqual(tool.main(["--expected-roster", "plan", *inputs]), 2)
        result = json.loads(output.getvalue())
        self.assertEqual(result["report_counts"], {"planned": 2, "provided": 2, "accepted": 2})
        self.assertEqual(result["completed_pairs"], 0)
        self.assertEqual(result["remaining_pairs"], [["R01", "R02"]])
        self.assertEqual(result["not_assessed"], [{"id": "R02", "reason": "blank_report"}])
        self.assertNotIn("blank.txt", output.getvalue())

    def test_expected_count_blocks_an_omission_before_reading(self):
        inputs = ["synthetic-first", "synthetic-second"]
        output = io.StringIO()
        with patch.object(tool.core, "read_text") as read, contextlib.redirect_stdout(output):
            self.assertEqual(tool.main(["--expected-reports", "3"] + inputs), 2)
            read.assert_not_called()
        result = json.loads(output.getvalue())
        self.assertEqual(result["report_counts"], {"planned": 3, "provided": 2, "accepted": 0})
        self.assertEqual(result["completed_pairs"], 0)
        self.assertEqual(len(result["remaining_pairs"]), 3)
        self.assertEqual(result["not_assessed"], [{"reason": "report_count_mismatch"}])
        self.assertNotIn("synthetic", output.getvalue())

    def test_expected_count_can_finish_or_report_a_read_failure(self):
        args = ["--expected-reports", "3", "a", "b", "c"]
        for texts, rc, accepted in (
            (["晴" * 40, "雨" * 40, "雪" * 40], 0, 3),
            (["晴" * 40, OSError()], 2, 1),
        ):
            with self.subTest(rc=rc):
                output = io.StringIO()
                with patch.object(tool.core, "read_text", side_effect=texts), contextlib.redirect_stdout(output):
                    self.assertEqual(tool.main(args), rc)
                result = json.loads(output.getvalue())
                self.assertEqual(result["report_counts"], {"planned": 3, "provided": 3, "accepted": accepted})
                self.assertEqual(result["completed_pairs"], 3 if rc == 0 else 0)
                self.assertEqual(result["candidates"], [])

    def test_expected_roster_uses_exact_input_bytes_without_reopening(self):
        rows = {name: (letter * 40).encode() for name, letter in zip("abcd", "晴雨雪雲")}
        for expected, selected, rc, compared in (
            ("abc", "abc", 0, 3),
            ("abc", "abd", 2, 0),
            ("aab", "aeb", 0, 3),
            ("abc", "aec", 2, 0),
        ):
            with self.subTest(expected=expected, selected=selected):
                data = {**rows, "e": rows["a"], "plan": json.dumps([
                    hashlib.sha256(rows[key]).hexdigest() for key in expected
                ]).encode()}
                names = []
                failed = io.StringIO()
                class Bytes(io.BytesIO):
                    def __init__(self, path):
                        super().__init__(data[path])
                        self.fd = ord(path[0])

                    def fileno(self):
                        return self.fd

                def local_open(path, mode):
                    names.append(path)
                    return Bytes(path)

                with patch.object(tool, "open", side_effect=local_open, create=True), patch.object(
                    tool.os, "fstat", side_effect=lambda fd: SimpleNamespace(st_dev=0, st_ino=fd)
                ), contextlib.redirect_stdout(failed):
                    self.assertEqual(tool.main(["--expected-roster", "plan", *selected]), rc)
                self.assertEqual(names, ["plan", *selected])
                result = json.loads(failed.getvalue())
                self.assertEqual(result["completed_pairs"], compared)
                for digest in json.loads(data["plan"]):
                    self.assertNotIn(digest, failed.getvalue())
                if rc:
                    self.assertEqual(result["not_assessed"][0]["reason"], "roster_mismatch")
                    self.assertEqual(result["not_assessed"][0]["missing_count"], 1)
                    self.assertEqual(result["not_assessed"][0]["unexpected_inputs"],
                                     ["R03" if selected == "abd" else "R02"])
                    self.assertEqual(len(result["remaining_pairs"]), 3)

    def test_conflicting_count_prevents_reading_reports(self):
        fingerprint = "a" * 64
        roster = json.dumps([fingerprint] * 3).encode()
        output = io.StringIO()
        with patch.object(tool, "open", return_value=io.BytesIO(roster), create=True) as read, \
                contextlib.redirect_stdout(output):
            self.assertEqual(tool.main(["--expected-roster", "plan", "--expected-reports", "2", "a", "b", "c"]), 2)
        read.assert_called_once_with("plan", "rb")
        result = json.loads(output.getvalue())
        self.assertEqual(result["report_counts"], {"planned": 3, "provided": 3, "accepted": 0})
        self.assertEqual(result["not_assessed"], [{"reason": "roster_count_conflict"}])

    def test_budget_does_not_turn_unreviewed_pairs_into_success(self):
        reports = ["晴" * 40, "晴" * 40, "雨" * 40]
        plan = tool.plan_pairs(len(reports))
        output = io.StringIO()
        with patch.object(tool.core, "read_text", side_effect=reports), patch.object(
            tool.core, "MAX_CELLS", 1600
        ), contextlib.redirect_stdout(output):
            self.assertEqual(tool.main(["private-a", "private-b", "private-c"]), 2)
        result = json.loads(output.getvalue())
        self.assertEqual(result["completed_pairs"], 1)
        self.assertEqual(result["remaining_pairs"], [["R01", "R03"], ["R02", "R03"]])
        self.assertNotIn("private", output.getvalue())
        self.assertEqual(result["pair_plan"], [list(pair) for pair in plan])

    def test_retry_keeps_ids_and_does_not_assume_earlier_pairs_finished(self):
        reports = ["晴" * 40, "雨" * 40, "雨" * 40]
        output = io.StringIO()
        with patch.object(tool.core, "read_text", side_effect=reports), contextlib.redirect_stdout(output):
            self.assertEqual(tool.main(["--from-pair", "R02", "R03", "a", "b", "c"]), 2)
        result = json.loads(output.getvalue())
        self.assertEqual(result["completed_pairs"], 1)
        self.assertEqual(result["candidates"][0]["pair"], ["R02", "R03"])
        self.assertEqual(result["remaining_pairs"], [["R01", "R02"], ["R01", "R03"]])

    def test_opt_in_multiple_windows_complete_long_inputs_and_default_does_not(self):
        reports = [chr(0x4e00 + i) * 600 for i in range(30)]
        reports[12] = reports[0]
        args = ["--threshold", "1"] + [f"synthetic-{i}" for i in range(30)]
        for extra, expected, remaining in (([], 2, 430), (["--work-windows", "2"], 2, 425),
                                            (["--work-windows", "100"], 0, 0)):
            output = io.StringIO()
            with patch.object(tool.core, "read_text", side_effect=reports) as read, contextlib.redirect_stdout(output):
                self.assertEqual(tool.main(extra + args), expected)
            result = json.loads(output.getvalue())
            self.assertEqual(read.call_count, 30)
            self.assertEqual(result["completed_pairs"], 435 - remaining)
            self.assertEqual(len(result["remaining_pairs"]), remaining)
            self.assertNotIn("synthetic-", output.getvalue())
            if not remaining:
                self.assertEqual(result["work_windows"], {"allowed": 100, "used": 87})
                self.assertEqual([row["pair"] for row in result["candidates"]], [["R01", "R13"]])

    def test_opt_in_does_not_continue_past_global_candidate_limit(self):
        reports = ["晴" * 40] * 12
        result = tool.scan_pairs(reports, tool.plan_pairs(12), threshold=1, work_windows=100)
        self.assertEqual(len(result["candidates"]), 50)
        self.assertEqual(result["completed_pairs"], 49)
        self.assertEqual(len(result["remaining_pairs"]), 17)
        self.assertEqual(result["not_assessed"][-1]["reason"], "all_pairs_candidate_limit")

    def test_opt_in_does_not_continue_past_a_pair_that_cannot_finish(self):
        reports = ["晴" * 40 + "\n" + "雨" * 40, "晴" * 40, "雲" * 40]
        with patch.object(tool.core, "MAX_CELLS", 1):
            result = tool.scan_pairs(reports, tool.plan_pairs(3), work_windows=10)
        self.assertEqual(result["completed_pairs"], 0)
        self.assertEqual(len(result["remaining_pairs"]), 3)
        self.assertEqual(result["work_windows"]["used"], 1)

    def test_exclusions_keep_the_existing_comparison_contract(self):
        template = "定型" * 20
        reports = [template + "\n" + "晴" * 40, template + "\n" + "雨" * 40]
        result = tool.scan_pairs(reports, tool.plan_pairs(2), threshold=1, exclusions=[template])
        self.assertEqual(result["completed_pairs"], 1)
        self.assertEqual(result["candidates"], [])


if __name__ == "__main__":
    unittest.main()
