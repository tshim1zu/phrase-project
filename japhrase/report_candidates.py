"""Local, small-batch similarity triage, not a plagiarism verdict.

Run: python -m japhrase.report_candidates --threshold .90 --exclude template.txt a.txt b.txt
UTF-8 (including BOM) by default, or explicitly --encoding cp932 for all inputs.
Mixed encodings are unsupported; no auto-detection or replacement is used.
Reports are identified as R01, R02, ...; output contains no text or paths.
Repeated references to the same identifiable local file stop the batch; resubmit it
once. Separate files with identical contents are still compared.
Default: compare whole original lines only. --join-adjacent also compares two
consecutive lines without joining across blank, excluded, or quote lines.
--show-prevalence reports exact normalized single-line document counts as context
only. It never excludes common material; counts below three eligible reports offer
too little context. Joined windows do not have a single-line prevalence count.
On a comparison or candidate limit, pair_coverage distinguishes completed,
partly checked and unstarted pairs of eligible reports. Completed means only
the eligible comparison units were examined or safely pruned, not the whole report.
--pair R01 R02 compares only that anonymous pair; pass the original files in
the original order to preserve report numbers and prevalence across the batch.
With --pair, --line-range START:END START:END limits comparison to inclusive
original line ranges in pair-argument order. Anything outside is not assessed.
--sentences requires --pair and compares only 。-delimited sentence units (up to
60 per selected report). It does not find arbitrary snippets within a sentence.
NFC, case-folding and whitespace removal hide encoding, case and spacing differences;
punctuation and width are otherwise retained. Exclusions use exact normalized lines,
plus Markdown quote lines starting with > after leading spaces. Unmarked or edited
quotations and common templates can still be flagged; verify sources manually.
"""
import argparse
import json
import math
import os
import re
import unicodedata
from collections import Counter
from functools import lru_cache
from itertools import combinations

from .similarity import SimilarityAnalyzer

MAX_REPORTS = 12
MAX_BYTES = 24_000
MAX_LINES = 60
MAX_CHARS = 600
MIN_CHARS = 24
MAX_CELLS = 2_000_000
MAX_CANDIDATES = 50


def normalize(line):
    return "".join(unicodedata.normalize("NFC", line).casefold().split())


@lru_cache(maxsize=MAX_CHARS)
def _max_distance(longest, threshold):
    """Use the same floating-point comparison as the unbounded scorer."""
    lo, hi = 0, longest
    while lo < hi:
        mid = (lo + hi + 1) // 2
        if 1 - mid / longest >= threshold:
            lo = mid
        else:
            hi = mid - 1
    return lo


def _bounded_distance(a, b, cutoff):
    """Exact distance through cutoff; otherwise return cutoff + 1."""
    failure = cutoff + 1
    previous = {j: j for j in range(min(len(b), cutoff) + 1)}
    for i, char in enumerate(a, 1):
        current = {0: i} if i <= cutoff else {}
        for j in range(max(1, i - cutoff), min(len(b), i + cutoff) + 1):
            value = min(previous.get(j, failure) + 1,
                        current.get(j - 1, failure) + 1,
                        previous.get(j - 1, failure) + (char != b[j - 1]))
            if value <= cutoff:
                current[j] = value
        if not current:
            return failure
        previous = current
    return previous.get(len(b), failure)


def _select_scorer(threshold):
    try:
        import Levenshtein  # noqa: F401  preserve the native route when available
    except ImportError:
        def score(a, b):
            longest = max(len(a), len(b))  # scan only passes non-empty units
            distance = _bounded_distance(a, b, _max_distance(longest, threshold))
            return 1 - distance / longest
        return score
    return SimilarityAnalyzer(method="levenshtein").similarity_levenshtein


class InvalidPair(ValueError):
    pass


def select_pair(pair, report_count):
    if pair is None:
        return None
    valid_ids = {f"R{i:02}" for i in range(1, report_count + 1)}
    if len(pair) != 2 or pair[0] == pair[1] or any(tag not in valid_ids for tag in pair):
        raise InvalidPair("expected two distinct anonymous IDs from the input batch")
    return tuple(sorted(pair))


class InvalidLineRange(ValueError):
    pass


def select_line_ranges(pair, ranges):
    if ranges is None:
        return None
    if pair is None or len(ranges) != 2:
        raise InvalidLineRange("line ranges require a pair and two ranges")
    chosen = {}
    for tag, value in zip(pair, ranges):
        match = re.fullmatch(r"([0-9]{1,2}):([0-9]{1,2})", value)
        if match is None:
            raise InvalidLineRange("expected START:END")
        start, end = map(int, match.groups())
        if not 1 <= start <= end <= MAX_LINES:
            raise InvalidLineRange("invalid line range")
        chosen[tag] = (start, end)
    return chosen


class InvalidSentenceMode(ValueError):
    pass


def check_sentence_mode(sentences, pair, join_adjacent):
    if sentences and (pair is None or join_adjacent):
        raise InvalidSentenceMode("sentences requires --pair and excludes --join-adjacent")


def scan(reports, *, threshold=0.90, exclusions=(), join_adjacent=False,
         show_prevalence=False, pair=None, line_ranges=None, sentences=False):
    if not math.isfinite(threshold) or not 0.5 <= threshold <= 1:
        raise ValueError("threshold must be between 0.50 and 1.00")
    if not 2 <= len(reports) <= MAX_REPORTS:
        raise ValueError("expected 2 to 12 reports")
    selected = select_pair(pair, len(reports))
    check_sentence_mode(sentences, selected, join_adjacent)
    requested = select_line_ranges(pair, line_ranges)
    if requested is not None:
        lengths = {tag: len(reports[int(tag[1:]) - 1].splitlines()) for tag in selected}
        if any(requested[tag][1] > lengths[tag] for tag in selected):
            raise InvalidLineRange("range extends past the original report")
    excluded = {normalize(line) for line in exclusions}
    documents, notes = [], []
    line_counts = Counter()
    eligible_reports = 0
    for i, text in enumerate(reports, 1):
        tag = f"R{i:02}"
        if len(text.encode("utf-8")) > MAX_BYTES or len(text.splitlines()) > MAX_LINES:
            notes.append({"id": tag, "reason": "input_limit"})
            continue
        lines, windows, sentence_units = [], [], []
        sentence_limited = False
        selected_for_sentences = sentences and tag in selected
        previous = None
        for number, raw in enumerate(text.splitlines(), 1):
            line = normalize(raw)
            if not line or raw.lstrip().startswith(">") or line in excluded:
                previous = None
                continue
            if len(line) > MAX_CHARS:
                notes.append({"id": tag, "line": number, "reason": "line_limit"})
                previous = None
                continue
            if len(line) >= MIN_CHARS:
                lines.append((number, number, line))
            if selected_for_sentences and not sentence_limited and (
                requested is None or requested[tag][0] <= number <= requested[tag][1]
            ):
                for sentence in re.findall(r"[^。]+(?:。|$)", line):
                    if len(sentence) < MIN_CHARS or sentence in excluded:
                        continue
                    if len(sentence_units) == MAX_LINES:
                        sentence_limited = True
                        notes.append({"id": tag, "reason": "sentence_unit_limit"})
                        break
                    sentence_units.append((number, number, sentence))
            if join_adjacent and previous is not None:
                start, prior = previous
                joined = prior + line
                if MIN_CHARS <= len(joined) <= MAX_CHARS and joined not in excluded:
                    windows.append((start, number, joined))
                elif len(joined) > MAX_CHARS:
                    notes.append({"id": tag, "lines": [start, number], "reason": "line_limit"})
            previous = (number, line) if join_adjacent else None
        if show_prevalence and lines:
            eligible_reports += 1
            line_counts.update({line for _, _, line in lines})
        if selected_for_sentences:
            lines = sentence_units
        lines.extend(windows)
        if not lines:
            notes.append({"id": tag, "reason": "no_eligible_lines"})
        documents.append((tag, lines))
    score_similarity = _select_scorer(threshold)
    candidates = []
    cells = 0
    pairs = list(combinations((doc for doc in documents if doc[1]), 2))
    if selected is not None:
        pairs = [p for p in pairs if (p[0][0], p[1][0]) == selected]
        if requested is not None:
            pairs = [tuple(
                (tag, [line for line in units if requested[tag][0] <= line[0]
                       and line[1] <= requested[tag][1]])
                for tag, units in p
            ) for p in pairs]
            pairs = [p for p in pairs if p[0][1] and p[1][1]]
        if not pairs:
            notes.append({"reason": "selected_pair_no_eligible_units"})

    def stop(reason, index, pair_state):
        notes.append({"reason": reason})
        outcome = finish()
        ids = [[left, right] for (left, _), (right, _) in pairs]
        complete_end = index + (pair_state == "completed")
        unstarted_begin = index + (pair_state != "not_started")
        outcome["pair_coverage"] = {
            "scope": "eligible_units_only",
            "completed": ids[:complete_end],
            "partial": ids[index:index + 1] if pair_state == "partial" else [],
            "not_started": ids[unstarted_begin:],
        }
        return outcome

    def finish():
        outcome = result(candidates, notes)
        if selected is not None:
            outcome["selected_pair"] = list(selected)
        if sentences:
            outcome["comparison_unit"] = "sentence"
        if requested is not None:
            outside = any(requested[tag] != (1, lengths[tag]) for tag in selected)
            outcome["comparison_scope"] = {
                "kind": "selected_line_ranges",
                "line_ranges": {tag: list(requested[tag]) for tag in selected},
                "outside_selected_ranges": "not_assessed" if outside else "none",
            }
        if show_prevalence:
            outcome["prevalence"] = {
                "eligible_reports": eligible_reports,
                "input_reports": len(reports),
                "status": "insufficient_reports" if eligible_reports < 3 else "context_only",
            }
        return outcome

    for index, ((left, a_lines), (right, b_lines)) in enumerate(pairs):
        for ia, (i, i_end, a) in enumerate(a_lines):
            for ib, (j, j_end, b) in enumerate(b_lines):
                longest = max(len(a), len(b))
                # Exact upper bound on similarity, even with substitutions.
                if 1 - abs(len(a) - len(b)) / longest < threshold:
                    continue
                if a == b:
                    score = 1.0
                else:
                    cost = len(a) * len(b)
                    if cells + cost > MAX_CELLS:
                        return stop("work_limit", index, "partial" if ia or ib else "not_started")
                    cells += cost
                    score = score_similarity(a, b)
                if score >= threshold:
                    candidate = {"pair": [left, right], "lines": [i, j],
                                 "distance": round((1 - score) * longest),
                                 "score": round(score, 6), "status": "要確認"}
                    if join_adjacent:
                        candidate["line_ranges"] = [[i, i_end], [j, j_end]]
                    if show_prevalence:
                        candidate["exact_line_documents"] = [
                            line_counts[a] if not sentences and i == i_end else None,
                            line_counts[b] if not sentences and j == j_end else None,
                        ]
                    candidates.append(candidate)
                    if len(candidates) == MAX_CANDIDATES:
                        last = ia == len(a_lines) - 1 and ib == len(b_lines) - 1
                        return stop("candidate_limit", index, "completed" if last else "partial")
    return finish()


def result(candidates, notes):
    candidates.sort(key=lambda row: (-row["score"], row["pair"], row["lines"]))
    return {"status": "判定不能を含む" if notes else "候補抽出のみ",
            "candidates": candidates, "not_assessed": notes}


class DuplicateReport(ValueError):
    def __init__(self, first, second):
        super().__init__("duplicate_report_file")
        self.positions = [first, second]


class TextDecodeError(ValueError):
    def __init__(self, position, encoding):
        super().__init__("decode_error")
        self.position = position
        self.encoding = encoding


def read_text(path, *, identities=None, position=None, encoding="utf-8-sig"):
    with open(path, "rb") as handle:
        if identities is not None:
            stat = os.fstat(handle.fileno())
            # A zero inode gives no reliable file identity on some filesystems.
            if stat.st_ino:
                key = (stat.st_dev, stat.st_ino)
                if key in identities:
                    raise DuplicateReport(identities[key], position)
                identities[key] = position
        data = handle.read(MAX_BYTES + 1)
    if len(data) > MAX_BYTES:
        raise ValueError("input_limit")
    try:
        return data.decode(encoding, errors="strict")
    except UnicodeDecodeError:
        raise TextDecodeError(position, encoding) from None


def main(argv=None):
    cli = argparse.ArgumentParser(description=__doc__)
    cli.add_argument("files", nargs="+", help="local reports, anonymized by argument order")
    cli.add_argument("--threshold", type=float, default=0.90)
    cli.add_argument("--exclude", help="known template or quotation lines in the selected encoding")
    cli.add_argument("--encoding", default="utf-8-sig", metavar="{utf-8-sig,cp932}",
                     help="explicit encoding for all inputs (default: utf-8-sig)")
    cli.add_argument("--join-adjacent", action="store_true", help="also compare adjacent two-line windows")
    cli.add_argument("--show-prevalence", action="store_true",
                     help="include exact normalized line document counts; never filter")
    cli.add_argument("--pair", nargs=2, metavar=("R01", "R02"),
                     help="compare only two original anonymous positions")
    cli.add_argument("--line-range", nargs=2, metavar=("START:END", "START:END"),
                     help="inclusive original lines in --pair argument order")
    cli.add_argument("--sentences", action="store_true",
                     help="compare only 。-delimited sentences in one selected pair")
    args = cli.parse_args(argv)
    try:
        if args.encoding not in ("utf-8-sig", "cp932"):
            raise ValueError("unsupported_encoding")
        if not 2 <= len(args.files) <= MAX_REPORTS:
            raise ValueError("report_count")
        selected = select_pair(args.pair, len(args.files))
        check_sentence_mode(args.sentences, selected, args.join_adjacent)
        select_line_ranges(args.pair, args.line_range)
        identities = {}
        reports = [read_text(path, identities=identities, position=f"R{i:02}",
                             encoding=args.encoding)
                   for i, path in enumerate(args.files, 1)]
        exclusions = read_text(args.exclude, position="exclusions", encoding=args.encoding).splitlines() if args.exclude else ()
        outcome = scan(reports, threshold=args.threshold, exclusions=exclusions,
                       join_adjacent=args.join_adjacent, show_prevalence=args.show_prevalence,
                       pair=args.pair, line_ranges=args.line_range, sentences=args.sentences)
    except InvalidSentenceMode:
        outcome = result([], [{"reason": "invalid_sentence_mode"}])
    except InvalidLineRange:
        outcome = result([], [{"reason": "invalid_line_range"}])
    except InvalidPair:
        outcome = result([], [{"reason": "invalid_pair"}])
    except DuplicateReport as exc:
        outcome = result([], [{"reason": "duplicate_report_file", "inputs": exc.positions}])
    except TextDecodeError as exc:
        outcome = result([], [{"reason": "decode_error", "input": exc.position,
                               "encoding": exc.encoding}])
    except (OSError, UnicodeError, ValueError):
        outcome = result([], [{"reason": "invalid_or_unreadable_input"}])
    print(json.dumps(outcome, ensure_ascii=False))
    return 2 if outcome["not_assessed"] else 0


if __name__ == "__main__":
    raise SystemExit(main())
