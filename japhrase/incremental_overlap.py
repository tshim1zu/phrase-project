# coding: utf-8
"""
Generic incremental shared-span & recurrence detector for arbitrary discrete sequences.

Works identically on:
  - str (Japanese/English documents -> shared passages, boilerplate, plagiarism candidates)
  - Sequence[Hashable] (e.g. musical note/rhythm token lists, research log event sequences)

Core design:
  - Processes one sequence at a time via add(seq_id, seq); never re-scans the full corpus.
  - Maintains an inverted index of fixed-length seed k-grams -> posting lists.
  - Caps posting lists at max_postings so ultra-frequent boilerplate seeds cannot trigger
    quadratic blowups; tracks how many seeds were capped.
  - On each new sequence, extends seed hits left & right against candidate prior sequences
    to recover exact maximal shared spans of arbitrary length (no upper length limit).
  - Domain-specific policies (anonymization, quote/reference stripping, plagiarism judgment)
    intentionally live OUTSIDE this module.
"""
from __future__ import annotations

from collections import defaultdict
from dataclasses import dataclass, field
import json
from pathlib import Path
from typing import Any, Dict, Hashable, List, Optional, Sequence, Tuple, Union

from .utils import atomic_write_text

TokenSeq = Union[str, Sequence[Hashable]]


@dataclass
class SpanMatch:
    """One exact maximal shared span between the newly added sequence and a prior sequence."""

    start_new: int
    start_other: int
    length: int
    tokens: Any  # str if input was str, else list of tokens


@dataclass
class PairOverlap:
    """Aggregated non-overlapping match summary between the new sequence and one prior sequence."""

    other_id: str
    max_span_len: int
    covered_tokens: int
    overlap_ratio: float
    n_spans: int
    spans: List[SpanMatch] = field(default_factory=list)


@dataclass
class AddReport:
    """Result returned immediately after adding one sequence."""

    seq_id: str
    seq_len: int
    n_indexed_seeds: int
    n_capped_seeds_skipped: int
    overlaps: List[PairOverlap] = field(default_factory=list)


class IncrementalOverlapIndex:
    """Incremental exact maximal shared-span index over arbitrary discrete sequences."""

    def __init__(
        self,
        seed_len: int = 15,
        min_match_len: Optional[int] = None,
        max_postings: int = 32,
        stride: int = 1,
    ):
        if seed_len < 1:
            raise ValueError("seed_len must be >= 1")
        if stride < 1:
            raise ValueError("stride must be >= 1")
        self.seed_len = int(seed_len)
        self.min_match_len = int(min_match_len if min_match_len is not None else seed_len)
        self.max_postings = int(max_postings)
        self.stride = int(stride)

        self._seqs: Dict[str, Any] = {}
        self._is_str: Dict[str, bool] = {}
        # seed_key -> list of (seq_id, start_pos); None marks a capped (too-frequent) seed
        self._postings: Dict[Any, Optional[List[Tuple[str, int]]]] = {}
        self._capped_count: int = 0

    @property
    def num_sequences(self) -> int:
        return len(self._seqs)

    @property
    def num_active_seeds(self) -> int:
        return sum(1 for v in self._postings.values() if v is not None)

    @property
    def num_capped_seeds(self) -> int:
        return self._capped_count

    def _seed_key(self, seq: Any, pos: int, is_str: bool) -> Any:
        sub = seq[pos : pos + self.seed_len]
        return sub if is_str else tuple(sub)

    @staticmethod
    def _extend_maximal(
        seq_new: Any, pos_new: int, seq_old: Any, pos_old: int, seed_len: int
    ) -> Tuple[int, int, int]:
        """Extend an exact seed match left & right to its maximal shared span."""
        l = 0
        while pos_new - l - 1 >= 0 and pos_old - l - 1 >= 0 and seq_new[pos_new - l - 1] == seq_old[pos_old - l - 1]:
            l += 1
        r = seed_len
        len_new = len(seq_new)
        len_old = len(seq_old)
        while pos_new + r < len_new and pos_old + r < len_old and seq_new[pos_new + r] == seq_old[pos_old + r]:
            r += 1
        return pos_new - l, pos_old - l, l + r

    def add(self, seq_id: str, seq: TokenSeq) -> AddReport:
        """Add one sequence incrementally and immediately return overlaps with prior sequences."""
        if seq_id in self._seqs:
            raise ValueError(f"Duplicate seq_id: {seq_id}")
        is_str = isinstance(seq, str)
        stored = seq if is_str else list(seq)
        n = len(stored)

        # 1. Query existing postings to collect candidate maximal spans per prior seq_id
        # Track (start_new, start_old, length) per other_id to avoid redundant extensions
        cand_spans: Dict[str, set] = defaultdict(set)
        seen_diags: Dict[str, set] = defaultdict(set)
        n_capped_skipped = 0
        new_seeds: List[Tuple[Any, int]] = []

        if n >= self.seed_len:
            for pos in range(0, n - self.seed_len + 1, self.stride):
                key = self._seed_key(stored, pos, is_str)
                new_seeds.append((key, pos))
                plist = self._postings.get(key)
                if key in self._postings and plist is None:
                    n_capped_skipped += 1
                    continue
                if not plist:
                    continue
                for other_id, pos_old in plist:
                    diag = pos - pos_old
                    if diag in seen_diags[other_id]:
                        # Check if already covered by an existing span on the same diagonal
                        if any(
                            sn <= pos and pos + self.seed_len <= sn + ln and (sn - so) == diag
                            for (sn, so, ln) in cand_spans[other_id]
                        ):
                            continue
                    sn, so, ln = self._extend_maximal(stored, pos, self._seqs[other_id], pos_old, self.seed_len)
                    if ln >= self.min_match_len:
                        cand_spans[other_id].add((sn, so, ln))
                        seen_diags[other_id].add(sn - so)

        # 2. Build PairOverlap summaries (deduplicated coverage on the new sequence)
        overlaps: List[PairOverlap] = []
        for other_id, raw_spans in cand_spans.items():
            # Sort longest first
            sorted_spans = sorted(raw_spans, key=lambda t: (-t[2], t[0], t[1]))
            mask = bytearray(n)
            span_objs: List[SpanMatch] = []
            for sn, so, ln in sorted_spans:
                for k in range(sn, sn + ln):
                    mask[k] = 1
                toks = stored[sn : sn + ln] if is_str else list(stored[sn : sn + ln])
                span_objs.append(SpanMatch(start_new=sn, start_other=so, length=ln, tokens=toks))
            cov = sum(mask)
            denom = max(1, min(n, len(self._seqs[other_id])))
            overlaps.append(
                PairOverlap(
                    other_id=other_id,
                    max_span_len=sorted_spans[0][2],
                    covered_tokens=cov,
                    overlap_ratio=round(cov / denom, 4),
                    n_spans=len(span_objs),
                    spans=span_objs,
                )
            )
        overlaps.sort(key=lambda o: (-o.overlap_ratio, -o.max_span_len, -o.covered_tokens, o.other_id))

        # 3. Insert this sequence's seeds into postings (capping overly frequent seeds)
        self._seqs[seq_id] = stored
        self._is_str[seq_id] = is_str
        n_indexed = 0
        for key, pos in new_seeds:
            if key not in self._postings:
                self._postings[key] = [(seq_id, pos)]
                n_indexed += 1
            else:
                plist = self._postings[key]
                if plist is None:
                    continue
                if len(plist) >= self.max_postings:
                    self._postings[key] = None
                    self._capped_count += 1
                else:
                    plist.append((seq_id, pos))
                    n_indexed += 1

        return AddReport(
            seq_id=seq_id,
            seq_len=n,
            n_indexed_seeds=n_indexed,
            n_capped_seeds_skipped=n_capped_skipped,
            overlaps=overlaps,
        )

    def save(self, path: Union[str, Path]) -> None:
        """Persist sequences and index configuration atomically (rebuilds postings cleanly on load)."""
        payload = {
            "version": 1,
            "seed_len": self.seed_len,
            "min_match_len": self.min_match_len,
            "max_postings": self.max_postings,
            "stride": self.stride,
            "sequences": [
                {"id": sid, "is_str": self._is_str[sid], "seq": self._seqs[sid]}
                for sid in self._seqs
            ],
        }
        atomic_write_text(Path(path), json.dumps(payload, ensure_ascii=False))

    @classmethod
    def load(cls, path: Union[str, Path]) -> "IncrementalOverlapIndex":
        """Reload an index from disk so new sequences can continue incrementally."""
        data = json.loads(Path(path).read_text(encoding="utf-8"))
        idx = cls(
            seed_len=data["seed_len"],
            min_match_len=data["min_match_len"],
            max_postings=data["max_postings"],
            stride=data["stride"],
        )
        for item in data["sequences"]:
            idx.add(item["id"], item["seq"])
        return idx
