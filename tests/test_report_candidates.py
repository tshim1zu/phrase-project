import contextlib
import io
import json
import unittest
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


if __name__ == "__main__":
    unittest.main()
