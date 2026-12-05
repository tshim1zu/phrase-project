"""Synthetic Word packages; no student files, macros, or external resources."""
import contextlib
import hashlib
import io
import json
import os
import tempfile
import unittest
import zipfile
from pathlib import Path
from unittest.mock import patch

from japhrase import report_docx as word

WNS = word.W[1:-1]


def package(body, extra=None, main_type=word.DOC):
    stream = io.BytesIO()
    with zipfile.ZipFile(stream, "w", compression=zipfile.ZIP_DEFLATED) as z:
        z.writestr("[Content_Types].xml", f'<Types xmlns="{word.CT[1:-1]}"><Override '
                   f'PartName="/word/document.xml" ContentType="{main_type}"/></Types>')
        z.writestr("_rels/.rels", f'<Relationships xmlns="{word.REL[1:-1]}"><Relationship '
                   f'Id="r1" Type="{word.OFFICE}" Target="word/document.xml"/></Relationships>')
        z.writestr("word/document.xml", f'<w:document xmlns:w="{WNS}"><w:body>'
                   + body + '<w:sectPr/></w:body></w:document>')
        if extra:
            z.writestr(extra, "<empty/>")
    return stream.getvalue()


def p(text):
    return f"<w:p><w:r><w:t>{text}</w:t></w:r></w:p>"


class WordTests(unittest.TestCase):
    def test_paragraph_and_line_positions(self):
        data = package(p("一") + "<w:p><w:r><w:t>二</w:t><w:br/><w:t>三</w:t>"
                       "<w:tab/><w:t>四</w:t></w:r></w:p>")
        self.assertEqual(word.paragraphs(data), "一\n二\n三\t四")

    def test_unsupported_and_macros(self):
        for body in ("<w:tbl/>", "<w:p><w:r><w:ruby/></w:r></w:p>",
                     "<w:p><w:del/></w:p>", "<w:p><w:hyperlink/></w:p>"):
            with self.subTest(body=body), self.assertRaises(word.WordInput):
                word.paragraphs(package(p("普通") + body))
        for part in ("word/footnotes.xml", "word/header1.xml", "word/comments.xml"):
            with self.subTest(part=part), self.assertRaises(word.WordInput):
                word.paragraphs(package(p("普通"), extra=part))
        with self.assertRaises(word.WordInput):
            word.paragraphs(package(p("普通"), main_type="application/other"))

    def test_cli_candidate_and_failure_no_paths_or_plaintext(self):
        line = "身近な観測から問いを立てて別の条件でも同じ結果になるかを調べました。"
        with tempfile.TemporaryDirectory() as root:
            paths = [Path(root)/f"private-name-{i}.docx" for i in range(3)]
            paths[0].write_bytes(package(p("短い前文")+p(line)))
            paths[1].write_bytes(package(p("別の前文")+p(line.replace("別の", "他の"))))
            paths[2].write_bytes(b"not a Word file")
            def invoke(args):
                buf = io.StringIO()
                with contextlib.redirect_stdout(buf):
                    code = word.main([str(a) for a in args])
                raw = buf.getvalue()
                self.assertNotIn("private-name", raw)
                self.assertNotIn("身近な観測", raw)
                return code, json.loads(raw)
            code, result = invoke(paths[:2])
            self.assertEqual((code, result["completed_pairs"]), (0, 1))
            self.assertEqual(len(result["candidates"]), 1)
            self.assertEqual(result["candidates"][0]["pair"], ["R01", "R02"])
            for third in (paths[2], paths[0]):
                code, result = invoke([*paths[:2], third])
                self.assertEqual((code, result["completed_pairs"], result["candidates"]), (2, 0, []))
                self.assertEqual(result["not_assessed"][0]["input"], "R03")
            paths[2].write_bytes(package(p(line) + "<w:tbl/>"))
            code, result = invoke(paths)
            self.assertEqual(code, 2)
            self.assertEqual(result["not_assessed"], [{"input":"R03","reason":"unsupported_docx_body"}])

    def test_opt_in_preserves_original_ids_and_coverage(self):
        import random
        rng = random.Random(145)
        lines = ["".join(rng.choices("あいうえおかきくけこさしすせそたちつてと", k=30))
                 for _ in range(30)]
        lines[12] = lines[0]
        with tempfile.TemporaryDirectory() as root:
            paths = [Path(root)/f"private-name-{i}.docx" for i in range(30)]
            for i, path in enumerate(paths):
                path.write_bytes(package(p(lines[i]) + ("<w:tbl/>" if i == 5 else "")))
            def run(flags):
                output = io.StringIO()
                with contextlib.redirect_stdout(output):
                    code = word.main([*flags, *map(str, paths)])
                return code, json.loads(output.getvalue())
            code, strict = run([])
            self.assertEqual((code, strict["completed_pairs"]), (2, 0))
            code, partial = run(["--skip-unsupported"])
            self.assertEqual((code, partial["completed_pairs"]), (2, 406))
            self.assertEqual(len(partial["pair_plan"]), 435)
            self.assertEqual(len(partial["remaining_pairs"]), 29)
            self.assertTrue(all("R06" in pair for pair in partial["remaining_pairs"]))
            self.assertEqual([row["pair"] for row in partial["candidates"]], [["R01", "R13"]])
            self.assertEqual(partial["not_assessed"], [{"input":"R06","reason":"unsupported_docx_body"}])
            paths[5].write_bytes(b"not a Word file")
            code, corrupt = run(["--skip-unsupported"])
            self.assertEqual((code, corrupt["completed_pairs"]), (2, 0))

    def test_blank_word_body_can_be_set_aside_without_skipping_damage_or_size(self):
        line = "身近な観測から問いを立てて別の条件でも同じ結果になるかを調べました。"
        with tempfile.TemporaryDirectory() as root:
            paths = [Path(root) / f"synthetic-{i}.docx" for i in range(3)]
            for i in (0, 2):
                paths[i].write_bytes(package(p(line)))

            def run(flags, middle):
                paths[1].write_bytes(middle)
                out = io.StringIO()
                with contextlib.redirect_stdout(out):
                    status = word.main([*flags, *map(str, paths)])
                self.assertNotIn("synthetic-", out.getvalue())
                self.assertNotIn(line, out.getvalue())
                return status, json.loads(out.getvalue())

            for body in ("", p(" \u3000 ")):
                rc, strict = run([], package(body))
                self.assertEqual((rc, strict["completed_pairs"]), (2, 0))
                self.assertEqual(strict["not_assessed"], [{"input": "R02", "reason": "empty_docx_body"}])
                rc, partial = run(["--skip-unsupported", "--work-windows", "2"], package(body))
                self.assertEqual((rc, partial["completed_pairs"]), (2, 1))
                self.assertEqual(partial["not_assessed"], strict["not_assessed"])
                self.assertEqual(partial["remaining_pairs"], [["R01", "R02"], ["R02", "R03"]])
                self.assertEqual([row["pair"] for row in partial["candidates"]], [["R01", "R03"]])

            for data, reason in (
                (package(p(" " * (word.core.MAX_BYTES + 1))), "docx_body_limit"),
                (b"damaged zip", "invalid_or_unreadable_docx_input"),
            ):
                rc, result = run(["--skip-unsupported"], data)
                self.assertEqual((rc, result["completed_pairs"], result["candidates"]), (2, 0, []))
                self.assertEqual(result["not_assessed"], [{"input": "R02", "reason": reason}])

    def test_mixed_roster_verifies_same_raw_bytes_before_parsing_or_skipping(self):
        line = "身近な観測から問いを立てて別の条件でも同じ結果になるかを調べました。"
        docx = package(p(line))
        # Exact same visible text, but a different original package.
        replaced = package(p(line), extra="docProps/core.xml")
        blank = package(p("　"))
        text = line.encode("cp932")

        with tempfile.TemporaryDirectory() as root:
            doc, txt, empty, plan = (Path(root) / name for name in
                                     ("private.docx", "private.txt", "empty.docx", "roster.json"))
            doc.write_bytes(docx)
            txt.write_bytes(text)
            empty.write_bytes(blank)

            def declare(*items):
                plan.write_text(json.dumps([hashlib.sha256(raw).hexdigest() for raw in items]),
                                encoding="utf-8")

            def invoke(*paths, flags=()):
                out = io.StringIO()
                with contextlib.redirect_stdout(out):
                    status = word.main(["--mixed", "--text-encoding", "cp932", "--expected-roster",
                                        str(plan), *flags, *map(str, paths)])
                raw = out.getvalue()
                for private in ("private", "empty.docx", "roster.json", line, hashlib.sha256(docx).hexdigest()):
                    self.assertNotIn(private, raw)
                return status, json.loads(raw)

            declare(text, docx)  # Plan order differs from CLI order.
            with patch.object(word, "read_input_bytes", wraps=word.read_input_bytes) as read, \
                 patch.object(word, "paragraphs", wraps=word.paragraphs) as parse:
                rc, matched = invoke(doc, txt)
                self.assertEqual(read.call_count, 2)
                parse.assert_called_once_with(docx)
            self.assertEqual((rc, matched["completed_pairs"]), (0, 1))
            self.assertEqual(matched["roster_counts"], {"planned": 2, "provided": 2, "fingerprinted": 2})

            with patch.object(word, "read_input_bytes") as read:
                rc, short = invoke(doc)
                read.assert_not_called()
            self.assertEqual((rc, short["completed_pairs"]), (2, 0))
            self.assertEqual(short["not_assessed"], [{"reason": "report_count_mismatch"}])
            self.assertEqual(short["remaining_pairs"], [["R01", "R02"]])

            declare(text, docx, blank)
            with patch.object(word, "paragraphs") as parse:
                doc.write_bytes(replaced)
                rc, mismatch = invoke(doc, empty, txt, flags=["--skip-unsupported"])
                parse.assert_not_called()
            self.assertEqual((rc, mismatch["completed_pairs"], mismatch["candidates"]), (2, 0, []))
            self.assertEqual(mismatch["not_assessed"],
                             [{"reason": "roster_mismatch", "missing_count": 1, "unexpected_count": 1}])
            self.assertEqual(len(mismatch["remaining_pairs"]), 3)

            doc.write_bytes(docx)
            rc, partial = invoke(doc, empty, txt, flags=["--skip-unsupported"])
            self.assertEqual((rc, partial["completed_pairs"]), (2, 1))
            self.assertEqual(partial["remaining_pairs"], [["R01", "R02"], ["R02", "R03"]])
            self.assertEqual(partial["not_assessed"], [{"input": "R02", "reason": "empty_docx_body"}])
            self.assertEqual([r["pair"] for r in partial["candidates"]], [["R01", "R03"]])

            # Separate files with identical bytes occupy separate plan slots.
            empty.write_bytes(docx)
            declare(docx, text, docx)
            rc, copies = invoke(doc, txt, empty)
            self.assertEqual((rc, copies["completed_pairs"]), (0, 3))

    def test_mixed_compares_across_formats_with_template_and_stable_ids(self):
        common = "提出のときは以下の課題について自分の言葉で十分に説明してください。"
        answer = "身近な観測から問いを立てて別の条件でも同じ結果になるかを調べました。"
        with tempfile.TemporaryDirectory() as root:
            paths = [Path(root)/name for name in ("name.docx", "skip.docx", "name.txt", "prompt.txt")]
            paths[0].write_bytes(package(p(common) + p(answer)))
            paths[1].write_bytes(package("<w:tbl/>"))
            paths[2].write_text(common+"\n"+answer.replace("観測", "実験"), encoding="utf-8")
            paths[3].write_text(common, encoding="utf-8")
            def run(flags, inputs):
                out = io.StringIO()
                with contextlib.redirect_stdout(out):
                    status = word.main([*flags, "--exclude", str(paths[3]), *map(str, inputs)])
                self.assertNotIn("name.", out.getvalue())
                return status, json.loads(out.getvalue())
            code, both = run(["--mixed"], [paths[0], paths[2]])
            self.assertEqual((code, both["completed_pairs"]), (0, 1))
            self.assertEqual([(x["pair"], x["lines"]) for x in both["candidates"]],
                             [(["R01","R02"], [2,2])])
            code, partial = run(["--mixed","--skip-unsupported"], paths[:3])
            self.assertEqual((code, partial["completed_pairs"]), (2, 1))
            self.assertEqual(partial["candidates"][0]["pair"], ["R01","R03"])
            self.assertEqual(partial["remaining_pairs"], [["R01","R02"],["R02","R03"]])
            old = Path(root)/"old.doc"
            old.write_bytes(paths[0].read_bytes())
            code, bad = run(["--mixed","--skip-unsupported"], [old, paths[2]])
            self.assertEqual((code, bad["completed_pairs"]), (2, 0))
            self.assertEqual(bad["not_assessed"][0]["reason"], "unsupported_file_extension")
            paths[0].write_bytes(b"broken zip")
            code, bad = run(["--mixed","--skip-unsupported"], [paths[0], paths[2]])
            self.assertEqual((code, bad["completed_pairs"]), (2, 0))

    def test_cp932_is_explicit_and_only_decodes_mixed_txt_reports(self):
        common = "これは提出者全員に配布した共通の課題文です。"
        line = "身近な観測から問いを立てて別の条件でも同じ結果になるかを調べました。"
        with tempfile.TemporaryDirectory() as root:
            doc, txt, tpl = (Path(root)/p for p in ("a.docx", "b.txt", "template.txt"))
            doc.write_bytes(package(p(common)+p(line)))
            txt.write_bytes((common+"\n"+line).encode("cp932"))
            tpl.write_text(common, encoding="utf-8")
            def run(flags):
                out = io.StringIO()
                with contextlib.redirect_stdout(out):
                    rc = word.main([*flags, "--exclude", str(tpl), str(doc), str(txt)])
                return rc, json.loads(out.getvalue())
            rc, result = run(["--mixed"])
            self.assertEqual((rc, result["completed_pairs"]), (2, 0))
            self.assertEqual(result["not_assessed"][0]["input"], "R02")
            rc, result = run(["--mixed", "--text-encoding", "cp932"])
            self.assertEqual((rc, result["completed_pairs"]), (0, 1))
            self.assertEqual([(x["lines"],x["distance"]) for x in result["candidates"]], [([2,2],0)])
            txt.write_bytes(b"\x81")
            rc, result = run(["--mixed", "--text-encoding", "cp932"])
            self.assertEqual((rc, result["completed_pairs"]), (2, 0))
            self.assertEqual(result["not_assessed"][0]["input"], "R02")
