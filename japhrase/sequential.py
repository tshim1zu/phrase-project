# coding: utf-8
"""
逐次テキスト解析の統計 — 文章を1つ読むたびに、数を差分で足していく。

全部の文章を集めてから数え直すことはしない。1つの文章で変わる数だけを足すので、
1つずつ渡しても、まとめて渡しても、読む順が同じなら同じ状態になる。

覚えること（n-gram ごと）:
    出てきた回数、出てきた文章の数、最初と最後に見た文章の番号、
    左右のつながり（回数 N と Σ c・log c。この2つから分岐エントロピーがすぐ出る）

覚える量の上限（max_entries）:
    上限に達したら、回数の少ない物・長く見ていない物から忘れる（lossy counting の考え方）。
    忘れた物の回数の最大値を floor に持ち、あとから覚え直した物には error=floor を付ける。
    したがって、いつでも  count <= 本当の回数 <= count + error  が成り立ち、
    覚えていない物の本当の回数は floor 以下である。
"""

from __future__ import annotations

import math
from typing import Any, Dict, Iterable, List, Optional, Sequence, Tuple

# 1つの連なり: (つなげた文字列, 各単位の開始位置, 各単位の終了位置)
Run = Tuple[str, Sequence[int], Sequence[int]]

_CLOGC = [0.0] + [c * math.log(c) for c in range(1, 4097)]


def _clogc(c: int) -> float:
    return _CLOGC[c] if c < 4097 else c * math.log(c)


class GramEntry:
    """1つの n-gram について覚えていること。"""

    __slots__ = ("n", "count", "error", "docs", "first", "last", "recent",
                 "left_n", "left_s", "right_n", "right_s", "flags")

    def __init__(self, n: int, error: int, first: int):
        self.n = n              # 単位の数
        self.count = 0          # 数えた回数（本当の回数の下限）
        self.error = error      # 忘れたせいで数え落としたかもしれない回数の上限
        self.docs = 0           # 出てきた文章の数
        self.first = first      # 最初に見た文章の番号（1から）
        self.last = 0           # 最後に見た文章の番号
        self.recent = 0.0       # 最近の文章ほど重くした、出てきた文章の数
        self.left_n = 0         # 左に別の単位が続いた回数（文の端は含まない）
        self.left_s = 0.0       # 左の単位ごとの回数 c についての Σ c・log c
        self.right_n = 0
        self.right_s = 0.0
        self.flags = 0          # 解析器が使う目印

    def to_list(self) -> List[Any]:
        return [self.n, self.count, self.error, self.docs, self.first, self.last, self.recent,
                self.left_n, self.left_s, self.right_n, self.right_s, self.flags]

    @classmethod
    def from_list(cls, values: Sequence[Any]) -> "GramEntry":
        if len(values) != len(cls.__slots__):
            raise ValueError("保存ファイルの項目の数が合いません")
        entry = cls(values[0], values[2], values[4])
        (_, entry.count, _, entry.docs, _, entry.last, entry.recent, entry.left_n, entry.left_s,
         entry.right_n, entry.right_s, entry.flags) = values
        return entry


class SequentialStatistics:
    """n-gram の回数と左右のつながりを、文章ごとに差分で足す。"""

    def __init__(self, max_n: int, max_entries: Optional[int] = None, window: float = 200.0):
        """
        Parameters:
            max_n: 数える n-gram の最大の長さ（単位の数）
            max_entries: 覚える n-gram の数の上限（None なら忘れない）
            window: recent の重みが 1/e になるまでの文章の数
        """
        if max_n < 1:
            raise ValueError("max_n は 1 以上にしてください")
        if max_entries is not None and max_entries < 4 * max_n:
            raise ValueError(f"max_entries は {4 * max_n} 以上にしてください")
        if window <= 0:
            raise ValueError("window は 0 より大きくしてください")
        self.max_n = max_n
        self.max_entries = max_entries
        self.window = float(window)
        self.entries: Dict[str, GramEntry] = {}
        self.total_texts = 0
        self.total_units = 0
        self.floor = 0          # 覚えていない n-gram の、本当の回数の上限
        self.forgotten = 0      # これまでに忘れた数（のべ）
        self.peak_entries = 0

    def add(self, runs: Iterable[Run], weight: int = 1, watch: int = 0) -> Dict[str, GramEntry]:
        """1つの文章を足す。回数が watch 以上になった n-gram を返す（watch=0 なら集めない）。"""
        self.total_texts += 1
        text_no = self.total_texts
        entries, max_n = self.entries, self.max_n
        limit = None if self.max_entries is None else self.max_entries - max_n
        touched: Dict[str, GramEntry] = {}
        for joined, starts, ends in runs:
            previous: List[GramEntry] = []
            for i, end in enumerate(ends):
                current: List[GramEntry] = []
                suffix = None
                for n in range(1, min(max_n, i + 1) + 1):
                    key = joined[starts[i - n + 1]:end]
                    entry = entries.get(key)
                    if entry is None:
                        entry = entries[key] = GramEntry(n, self.floor, text_no)
                    before = entry.count
                    after = entry.count = before + weight
                    if entry.last != text_no:
                        entry.docs += 1
                        entry.recent = 1.0 + entry.recent * math.exp((entry.last - text_no) / self.window)
                        entry.last = text_no
                    if suffix is not None:
                        gain = _clogc(after) - _clogc(before)
                        prefix = previous[n - 2]
                        prefix.right_n += weight
                        prefix.right_s += gain
                        suffix.left_n += weight
                        suffix.left_s += gain
                    if watch and after >= watch:
                        touched[key] = entry
                    current.append(entry)
                    suffix = entry
                self.total_units += weight
                previous = current
                if limit is not None and len(entries) > limit:
                    self._forget(joined, starts, ends, i)
        if len(entries) > self.peak_entries:
            self.peak_entries = len(entries)
        return touched

    def _forget(self, joined, starts, ends, i) -> None:
        """回数の少ない物、長く見ていない物、長い物の順に、上限の3/4まで忘れる。"""
        entries = self.entries
        self.peak_entries = max(self.peak_entries, len(entries))
        # いま読んでいる場所の n-gram は、次の1文字の親になるので残す
        keep = {joined[starts[i - n + 1]:ends[i]] for n in range(1, min(self.max_n, i + 1) + 1)}
        order = sorted(
            (key for key in entries if key not in keep),
            key=lambda k: (entries[k].count + entries[k].error, entries[k].last, -entries[k].n),
        )
        drop = order[:len(entries) - (self.max_entries * 3) // 4]
        for key in drop:
            entry = entries.pop(key)
            upper = entry.count + entry.error
            if upper > self.floor:
                self.floor = upper
        self.forgotten += len(drop)

    # ---- 統計から計算するもの -------------------------------------------
    @staticmethod
    def entropy(total: int, s: float) -> float:
        """N と Σ c・log c からエントロピーを出す（自然対数）。"""
        return max(0.0, math.log(total) - s / total) if total > 0 else 0.0

    def branching_entropy(self, phrase: str) -> Tuple[float, float]:
        """左右の分岐エントロピー（文の端は数えない）。長さ max_n - 1 までの物に使う。"""
        entry = self.entries.get(phrase)
        if entry is None:
            return 0.0, 0.0
        return self.entropy(entry.left_n, entry.left_s), self.entropy(entry.right_n, entry.right_s)

    # ---- 保存 -----------------------------------------------------------
    def to_dict(self) -> Dict[str, Any]:
        return {
            "max_n": self.max_n, "max_entries": self.max_entries, "window": self.window,
            "total_texts": self.total_texts, "total_units": self.total_units,
            "floor": self.floor, "forgotten": self.forgotten, "peak_entries": self.peak_entries,
            "fields": list(GramEntry.__slots__),
            "entries": {key: entry.to_list() for key, entry in self.entries.items()},
        }

    @classmethod
    def from_dict(cls, data: Dict[str, Any]) -> "SequentialStatistics":
        if data.get("fields") != list(GramEntry.__slots__):
            raise ValueError("保存ファイルの項目が、この版の japhrase と合いません")
        stats = cls(data["max_n"], data["max_entries"], data["window"])
        for name in ("total_texts", "total_units", "floor", "forgotten", "peak_entries"):
            setattr(stats, name, data[name])
        stats.entries = {key: GramEntry.from_list(v) for key, v in data["entries"].items()}
        return stats
