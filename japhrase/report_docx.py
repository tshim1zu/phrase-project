"""Compare local Word body paragraphs without saving plaintext or opening Word.

python -m japhrase.report_docx --threshold .90 --work-windows 100 A.docx B.docx
Only plain transitional .docx body paragraphs are supported. Paragraphs and
manual line breaks become comparison lines; tabs become whitespace. Positions
are extracted text lines, not page numbers. This is not a rendered-page audit.
Headers/footers, notes, comments, tracked changes, tables, ruby, fields, drawings
and hyperlinks are not compared: if present in the supported body/package
checks the entire batch is declined by default. --skip-unsupported also sets
aside Word reports with empty or whitespace-only body text, leaving their pairs
unassessed. Oversize and damaged inputs still stop the batch. Metadata and style
definitions are never compared. Verify any candidate in the original document.
"""
import argparse
import io
import json
import math
import os
from pathlib import Path
import stat
import xml.etree.ElementTree as ET
import zipfile
import zlib

from . import report_all_pairs as pairs
from . import report_candidates as core

W = "{http://schemas.openxmlformats.org/wordprocessingml/2006/main}"
CT = "{http://schemas.openxmlformats.org/package/2006/content-types}"
REL = "{http://schemas.openxmlformats.org/package/2006/relationships}"
OFFICE = "http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument"
DOC = "application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"
MAX_PACKAGE = 8 * 1024 * 1024
MAX_PART = 1024 * 1024


class WordInput(ValueError):
    pass


def _xml(archive, name):
    item = archive.getinfo(name)
    if item.file_size > MAX_PART:
        raise WordInput("docx_part_limit")
    data = archive.read(item).decode("utf-8-sig")
    if "<!DOCTYPE" in data or "<!ENTITY" in data:
        raise WordInput("unsupported_docx_xml")
    return ET.fromstring(data)


def paragraphs(raw):
    with zipfile.ZipFile(io.BytesIO(raw)) as archive:
        names = archive.namelist()
        if len(names) > 256 or len(set(names)) != len(names):
            raise WordInput("unsupported_docx_package")
        if any(n.lower().startswith(("word/footnote", "word/endnote", "word/header",
                                     "word/footer", "word/comment", "word/vbaproject"))
               for n in names):
            raise WordInput("unsupported_docx_parts")
        types = _xml(archive, "[Content_Types].xml")
        rels = _xml(archive, "_rels/.rels")
        mains = [x for x in types.findall(CT+"Override")
                 if x.get("PartName") == "/word/document.xml"]
        roots = [x for x in rels.findall(REL+"Relationship") if x.get("Type") == OFFICE]
        if (types.tag != CT+"Types" or len(mains) != 1 or mains[0].get("ContentType") != DOC
                or rels.tag != REL+"Relationships" or len(roots) != 1
                or roots[0].get("TargetMode", "Internal") != "Internal"
                or roots[0].get("Target") not in ("word/document.xml", "/word/document.xml")):
            raise WordInput("not_supported_word_document")
        doc = _xml(archive, "word/document.xml")
    if doc.tag != W+"document" or [el.tag for el in doc] != [W+"body"]:
        raise WordInput("unsupported_docx_structure")
    body = doc[0]
    if any(el.tag in {W+x for x in ("vanish", "webHidden", "specVanish", "ins", "del",
                                      "moveFrom", "moveTo", "headerReference", "footerReference")}
           or el.tag.endswith("PrChange") for el in body.iter()):
        raise WordInput("unsupported_docx_markup")
    lines = []
    for par in body:
        if par.tag == W+"sectPr":
            continue
        if par.tag != W+"p":
            raise WordInput("unsupported_docx_body")
        words = []
        for run in par:
            if run.tag in (W+"pPr", W+"proofErr", W+"bookmarkStart", W+"bookmarkEnd"):
                continue
            if run.tag != W+"r":
                raise WordInput("unsupported_docx_paragraph")
            for node in run:
                if node.tag == W+"rPr":
                    continue
                if node.tag == W+"t" and not len(node):
                    words.append(node.text or "")
                elif node.tag in (W+"br", W+"cr"):
                    words.append("\n")
                elif node.tag == W+"tab":
                    words.append("\t")
                else:
                    raise WordInput("unsupported_docx_run")
        lines.append("".join(words))
    text = "\n".join(lines)
    if len(text.encode("utf-8")) > core.MAX_BYTES:
        raise WordInput("docx_body_limit")
    if not text.strip():
        raise WordInput("empty_docx_body")
    return text


def read_word(path, seen, position):
    with open(path, "rb") as handle:
        info = os.fstat(handle.fileno())
        if not stat.S_ISREG(info.st_mode) or not 0 < info.st_size <= MAX_PACKAGE:
            raise WordInput("invalid_or_oversize_docx")
        key = (info.st_dev, info.st_ino)
        if info.st_ino and key in seen:
            raise WordInput("duplicate_report_file")
        if info.st_ino:
            seen[key] = position
        raw = handle.read(MAX_PACKAGE+1)
    if len(raw) > MAX_PACKAGE:
        raise WordInput("invalid_or_oversize_docx")
    return paragraphs(raw)


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("files", nargs="+")
    parser.add_argument("--threshold", type=float, default=.90)
    parser.add_argument("--exclude", help="UTF-8 plain text, one template line per line")
    parser.add_argument("--work-windows", type=int, default=1)
    parser.add_argument("--skip-unsupported", action="store_true",
                        help="leave pairs with unsupported markup or empty Word body text unassessed")
    parser.add_argument("--mixed", action="store_true",
                        help="also read .txt reports; keep one shared pair plan")
    parser.add_argument("--text-encoding", choices=("utf-8-sig", "cp932"), default="utf-8-sig",
                        help="encoding for all mixed .txt reports only; template remains UTF-8")
    opts = parser.parse_args(argv)
    result = pairs.new_result([])
    position = "settings"
    try:
        plan = pairs.plan_pairs(len(opts.files))
        result = pairs.new_result(plan)
        if (not math.isfinite(opts.threshold) or not .5 <= opts.threshold <= 1
                or not 1 <= opts.work_windows <= pairs.MAX_WORK_WINDOWS
                or (not opts.mixed and opts.text_encoding != "utf-8-sig")):
            raise WordInput("invalid_settings")
        reports, ids, rejected, seen = [], [], [], {}
        for i, path in enumerate(opts.files, 1):
            position = f"R{i:02}"
            try:
                suffix = Path(path).suffix.lower() if opts.mixed else ".docx"
                if suffix == ".txt":
                    report = core.read_text(path, identities=seen, position=position,
                                            encoding=opts.text_encoding)
                elif suffix == ".docx":
                    report = read_word(path, seen, position)
                else:
                    raise WordInput("unsupported_file_extension")
                reports.append(report)
                ids.append(position)
            except WordInput as exc:
                reason = str(exc)
                if not opts.skip_unsupported or not (
                    reason.startswith("unsupported_docx_") or reason == "empty_docx_body"
                ):
                    raise
                rejected.append({"input": position, "reason": reason})
        position = "exclusions"
        exclude = core.read_text(opts.exclude).splitlines() if opts.exclude else ()
        if not rejected:
            result = pairs.scan_pairs(reports, plan, threshold=opts.threshold, exclusions=exclude,
                                      work_windows=opts.work_windows)
        else:
            result["not_assessed"].extend(rejected)
            if len(reports) >= 2:
                partial = pairs.scan_pairs(reports, pairs.plan_pairs(len(reports)),
                                           threshold=opts.threshold, exclusions=exclude,
                                           work_windows=opts.work_windows)
                def original(tag):
                    return ids[int(tag[1:]) - 1]
                def original_pair(pair):
                    return tuple(map(original, pair))
                still_pending = set(map(original_pair, partial["remaining_pairs"]))
                allowed = set(ids)
                result["remaining_pairs"] = [pair for pair in plan
                    if not set(pair) <= allowed or pair in still_pending]
                result["completed_pairs"] = partial["completed_pairs"]
                for key in ("candidates", "not_assessed"):
                    for row in partial[key]:
                        item = dict(row)
                        if "pair" in item:
                            item["pair"] = original_pair(item["pair"])
                        if "id" in item:
                            item["id"] = original(item["id"])
                        result[key].append(item)
                if "work_windows" in partial:
                    result["work_windows"] = partial["work_windows"]
    except core.DuplicateReport as exc:
        result["not_assessed"].append({"reason": "duplicate_report_file", "inputs": exc.positions})
    except WordInput as exc:
        result["not_assessed"].append({"input": position, "reason": str(exc)})
    except (ValueError, OSError, KeyError, ET.ParseError, zipfile.BadZipFile,
            RuntimeError, NotImplementedError, EOFError, zlib.error):
        result["not_assessed"].append({"input": position, "reason": "invalid_or_unreadable_docx_input"})
    result["scope"] = (("utf8_plain_text_and_word_body_lines_only" if opts.text_encoding == "utf-8-sig"
                        else "cp932_plain_text_and_word_body_lines_only") if opts.mixed
                       else "plain_body_paragraphs_and_manual_breaks_only")
    print(json.dumps(result, ensure_ascii=False))
    return 2 if result["remaining_pairs"] or result["not_assessed"] else 0


if __name__ == "__main__":
    raise SystemExit(main())
