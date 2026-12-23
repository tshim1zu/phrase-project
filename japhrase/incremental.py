# coding: utf-8
"""
Incremental phrase extraction state.

This keeps cumulative counts and allows resuming from disk without
reprocessing prior inputs.

IncrementalAnalyzer reads running text one document at a time: it segments,
reports new and rising phrases, and learns, with bounded memory.
IncrementalPhraseState counts whole comma-separated tags (that is what
PhraseExtracter.count_phrases does), not phrases inside running text.

Concurrency note: save()/load() are individually atomic (a crash mid-write
cannot corrupt the file), but the save-to-a-shared-path workflow as a whole
is a plain read-modify-write with no locking. Two processes that both
load() the same state_path, update() independently, then save() will race:
whichever save() lands last silently overwrites the other's update with no
error raised. Do not point multiple concurrent runs at the same
state_path. See tests/test_incremental.py for a regression test that
documents this known limitation.
"""

from __future__ import annotations

from dataclasses import asdict, dataclass, field
from typing import Any, Dict, Iterable, List, Optional, Sequence, Tuple
import json
import math
from pathlib import Path

from .corpus_terms import _BAD_START, _LEFT_STOP, _RIGHT_STOP, _is_hiragana, _script_class
from .sequential import GramEntry, Run, SequentialStatistics, _clogc
from .tokenizers import EnglishTokenizer, MixedTokenizer
from .utils import atomic_write_text


STATE_VERSION = 1
PARSER_VERSION = 1


@dataclass
class IncrementalPhraseState:
    """Serializable state for incremental phrase extraction."""

    counts: Dict[str, int] = field(default_factory=dict)
    total_texts: int = 0
    min_length: int = 1
    parser_version: int = PARSER_VERSION
    state_version: int = STATE_VERSION

    @classmethod
    def from_extractor(cls, extractor: Any) -> "IncrementalPhraseState":
        """Create state from an extractor instance.
        
        Args:
            extractor: Phrase extractor instance with min_length attribute.
        
        Returns:
            New IncrementalPhraseState initialized with extractor's min_length.
        """
        return cls(min_length=int(getattr(extractor, "min_length", 1)))

    def update(self, extractor: Any, texts: Iterable[str]) -> None:
        """Update state by processing new batch of texts.
        
        Accumulates phrase counts from the new texts and increments total text count.
        Validates extractor configuration matches state.
        
        Args:
            extractor: Phrase extractor instance to use for counting.
            texts: Iterable of text strings to process.
        
        Returns:
            None (modifies state in place).
        """
        self._validate(extractor)
        texts_list = list(texts)
        phrase_counts = extractor.count_phrases(texts_list)
        for phrase, count in phrase_counts.items():
            self.counts[phrase] = self.counts.get(phrase, 0) + int(count)
        self.total_texts += len(texts_list)

    def to_df(self, extractor: Any):
        """Convert accumulated phrase counts to DataFrame format.
        
        Uses extractor's method to convert counts dictionary to DataFrame.
        Validates extractor configuration matches state.
        
        Args:
            extractor: Phrase extractor instance with df_from_counts method.
        
        Returns:
            DataFrame representation of accumulated phrase counts.
        """
        self._validate(extractor)
        return extractor.df_from_counts(self.counts)

    def to_dict(self) -> Dict[str, Any]:
        """Convert state to dictionary for serialization.
        
        Returns:
            Dictionary with keys: state_version, parser_version, min_length,
            total_texts, counts.
        """
        return {
            "state_version": self.state_version,
            "parser_version": self.parser_version,
            "min_length": self.min_length,
            "total_texts": self.total_texts,
            "counts": self.counts,
        }

    @classmethod
    def from_dict(cls, data: Dict[str, Any]) -> "IncrementalPhraseState":
        """Create state from serialized dictionary.
        
        Args:
            data: Dictionary with state data (from to_dict() or JSON).
        
        Returns:
            IncrementalPhraseState instance reconstructed from dictionary.
        """
        if data.get("format") == ANALYZER_FORMAT:
            raise ValueError("これは IncrementalAnalyzer の保存ファイルです。IncrementalAnalyzer.load で読んでください")
        return cls(
            counts=dict(data.get("counts", {})),
            total_texts=int(data.get("total_texts", 0)),
            min_length=int(data.get("min_length", 1)),
            parser_version=int(data.get("parser_version", PARSER_VERSION)),
            state_version=int(data.get("state_version", STATE_VERSION)),
        )

    def save(self, path: str) -> None:
        """Save state to JSON file.

        Creates parent directories if needed. Overwrites existing file.
        Uses UTF-8 encoding.

        The write is atomic (temp file + os.replace) so a crash mid-write
        cannot leave a truncated/corrupt state file. Note this does not by
        itself prevent a lost update if two processes load-modify-save the
        same path concurrently — see IncrementalPhraseState's module docs.

        Args:
            path: File path to save state to.

        Returns:
            None.
        """
        atomic_write_text(path, json.dumps(self.to_dict(), ensure_ascii=True))

    @classmethod
    def load(cls, path: str) -> "IncrementalPhraseState":
        """Load state from JSON file.
        
        Reads and parses state from JSON file, then reconstructs IncrementalPhraseState.
        
        Args:
            path: File path to load state from.
        
        Returns:
            IncrementalPhraseState instance loaded from file.
        
        Raises:
            FileNotFoundError: If file does not exist.
            json.JSONDecodeError: If file is not valid JSON.
        """
        with Path(path).open("r", encoding="utf-8") as f:
            data = json.load(f)
        return cls.from_dict(data)

    def _validate(self, extractor: Any) -> None:
        """Validate that extractor configuration matches state.
        
        Checks that extractor's min_length matches state's min_length.
        Raises error if mismatch, preventing state corruption from incompatible extractor.
        
        Args:
            extractor: Extractor instance to validate.
        
        Returns:
            None.
        
        Raises:
            ValueError: If extractor min_length differs from state min_length.
        """
        extractor_min_length = int(getattr(extractor, "min_length", 1))
        if self.min_length != extractor_min_length:
            raise ValueError(
                "Incremental state min_length mismatch: "
                f"{self.min_length} != {extractor_min_length}"
            )


# ---------------------------------------------------------------------------
# 逐次テキスト解析
# ---------------------------------------------------------------------------

ANALYZER_FORMAT = "japhrase-incremental-analyzer"
ANALYZER_VERSION = 1

_KNOWN = 1   # new_phrases として知らせた
_RISING = 2  # rising として知らせ、まだ落ち着いていない

# 区切りの点数（正なら切る）。字種の並びごとの出発点と、PMI の重み。
# tests/fixtures/segmentation_gold.txt の奇数番目の文だけで選んだ値。
_GAP_PRIOR = {"KK": -2.5, "HK": 1.0, "HH": -3.0, "KH": -0.5, "TT": -2.5}
_GAP_PRIOR_OTHER = -1.0
_GAP_ENTROPY_SCALE = 6.0    # ばらつきは読んだ量の対数で増えるので、ln(読んだ単位の数) がこれを超えたら割り引く
_GAP_PMI_WEIGHT = 0.5
_WORD_GAP_PRIOR = 3.5       # 英単語の間は、もともと切れている
_WORD_GAP_PMI_WEIGHT = 1.5
_GAP_CONTEXT = 4            # 切れ目の左右で見る長さ（単位）

_SURPRISE_CONTEXT = 4       # 予想に使う直前の長さ（単位）
_SURPRISE_BASE = 1e-4       # 一度も見ていない単位の出やすさ


@dataclass
class PhraseRecord:
    """覚えた言葉1つ分の数字。"""

    phrase: str
    count: int            # 数えた回数。本当の回数は count 以上 count + error 以下
    error: int            # 忘れたことによる数え落としの上限（上限なしなら 0）
    docs: int             # 出てきた文章の数（忘れた分は含まない）
    first: int            # 最初に見た文章の番号（1から。忘れて覚え直したら、覚え直した所）
    last: int             # 最後に見た文章の番号
    pmi: float            # どこで2つに割っても残る結びつきの強さ（自然対数の PMI の最小）
    left_entropy: float   # 左に来る物のばらつき。文の端は毎回違う物とみなす
    right_entropy: float
    score: float          # 並べ替え用の点


@dataclass
class TextResult:
    """文章を1つ読むたびに返る結果。"""

    index: int                        # 何番目の文章か（1から）
    segments: List[str]               # この文章を読む前に覚えていたことで区切ったもの（記号は含まない）
    spans: List[Tuple[int, int]]      # segments の、もとの文章での位置
    new_phrases: List[PhraseRecord]   # この文章で初めて言葉と認めたもの
    rising: List[PhraseRecord]        # ふだんより急に増えたもの
    surprise: float                   # 1単位あたりの予想外さ（ビット）。読む前の統計で計算

    def to_dict(self) -> Dict[str, Any]:
        """JSON にできる辞書にする。"""
        return asdict(self)


class IncrementalAnalyzer:
    """文章を1つずつ読み、区切り・新しい言葉・急に増えた言葉を返しながら覚えていく。

    使用例:
        >>> a = IncrementalAnalyzer()
        >>> r = a.add("図書館の返却期限は二週間です。")
        >>> r.segments, r.new_phrases, r.rising, r.surprise
        >>> a.phrases(top=10)
        >>> a.save("state.json"); a = IncrementalAnalyzer.load("state.json")

    日本語は1文字、英語は1語を単位に数える（1つの文章に混ざっていてよい）。
    読む順が同じなら、1つずつでも、まとめてでも、途中で保存しても結果は同じになる。
    """

    def __init__(
        self,
        min_count: int = 3,
        max_length: int = 12,
        max_entries: Optional[int] = 300_000,
        window: float = 200.0,
        min_entropy: float = 0.6,
        min_pmi: float = 1.0,
        edge_filter: bool = True,
    ):
        """
        Parameters:
            min_count: 言葉と認める最小の回数
            max_length: 言葉の最大の長さ（日本語は文字数、英語は単語数）
            max_entries: 覚える n-gram の数の上限。None なら忘れない（数は正確だが増え続ける）
            window: 「最近」とみなす文章の数の目安（急に増えた言葉の判定用）
            min_entropy: 左右のばらつきがこれ未満なら、長い言葉の切れ端とみなす
            min_pmi: 結びつきがこれ未満なら、たまたま並んだとみなす
            edge_filter: ひらがなで始まる物・助詞で終わる物、英語の the や of などで始まる・終わる物を
                言葉として出さない（数えるのは全部数える）
        """
        if min_count < 2:
            raise ValueError("min_count は 2 以上にしてください")
        if max_length < 2:
            raise ValueError("max_length は 2 以上にしてください")
        self.min_count = min_count
        self.max_length = max_length
        self.min_entropy = min_entropy
        self.min_pmi = min_pmi
        self.edge_filter = edge_filter
        self._tokenizer = MixedTokenizer()
        # 左右のつながりを知るため、言葉の最大の長さより1つ長く数える
        self.statistics = SequentialStatistics(max_length + 1, max_entries, window)
        # 読んだファイル -> 読み終えた行数（CLI が続きの行から読むために使う）
        self.sources: Dict[str, int] = {}

    # ---- 読む -----------------------------------------------------------
    def add(self, text: str) -> TextResult:
        """文章を1つ読み、結果を返して、覚えた中身を更新する。"""
        if not isinstance(text, str):
            raise TypeError(f"text は文字列にしてください（実際の型: {type(text).__name__}）")
        stats = self.statistics
        segments: List[str] = []
        spans: List[Tuple[int, int]] = []
        runs = []
        bits, units_total = 0.0, 0
        for units, positions in self._tokenizer.runs(text):
            run = self._join(units)
            runs.append(run)
            begin = 0
            for cut in self._cuts(units, run) + [len(units)]:
                span = (positions[begin][0], positions[cut - 1][1])
                spans.append(span)
                segments.append(text[span[0]:span[1]])
                begin = cut
            bits += self._run_bits(run)
            units_total += len(units)

        touched = stats.add(runs, watch=self.min_count)
        new_phrases, rising = [], []
        for phrase, entry in touched.items():
            if not entry.flags & _KNOWN:
                record = self._record(phrase, entry)
                if record is not None:
                    entry.flags |= _KNOWN
                    new_phrases.append(record)
            elif self._is_rising(entry):
                record = self._record(phrase, entry)
                if record is not None:
                    rising.append(record)
        order = lambda r: (-r.score, r.phrase)  # noqa: E731
        return TextResult(
            index=stats.total_texts, segments=segments, spans=spans,
            new_phrases=sorted(new_phrases, key=order), rising=sorted(rising, key=order),
            surprise=bits / units_total if units_total else 0.0,
        )

    def add_many(self, texts: Iterable[str]) -> List[TextResult]:
        """文章を順に読む。add() を1つずつ呼ぶのと同じ。"""
        if isinstance(texts, str):
            raise TypeError("add_many には文字列の並びを渡してください（1つの文章なら add）")
        return [self.add(text) for text in texts]

    # ---- 聞く -----------------------------------------------------------
    def phrases(self, top: Optional[int] = None) -> List[PhraseRecord]:
        """いま覚えている言葉を、点の高い順に返す。"""
        records = []
        for phrase, entry in self.statistics.entries.items():
            if entry.count >= self.min_count:
                record = self._record(phrase, entry)
                if record is not None:
                    records.append(record)
        records.sort(key=lambda r: (-r.score, r.phrase))
        return records if top is None else records[:top]

    def count(self, phrase: str) -> Tuple[int, int]:
        """本当の回数の (下限, 上限) を返す。max_length + 1 より長い物は数えていないので ValueError。"""
        units = self._tokenizer.split_key(phrase.lower())
        if not units or len(units) > self.statistics.max_n:
            raise ValueError(f"1〜{self.statistics.max_n} 単位の言葉を渡してください")
        entry = self.statistics.entries.get(self._join(units)[0])
        if entry is None:
            return 0, self.statistics.floor
        return entry.count, entry.count + entry.error

    def memory(self) -> Dict[str, Any]:
        """覚えている量と、忘れたことによる誤差の上限。"""
        stats = self.statistics
        return {
            "texts": stats.total_texts, "units": stats.total_units,
            "entries": len(stats.entries), "peak_entries": stats.peak_entries,
            "max_entries": stats.max_entries,
            "forgotten": stats.forgotten, "max_count_error": stats.floor,
        }

    # ---- 保存 -----------------------------------------------------------
    def save(self, path: str) -> None:
        """覚えた中身を JSON に保存する（書きかけのファイルは残らない）。"""
        data = {
            "format": ANALYZER_FORMAT, "version": ANALYZER_VERSION,
            "settings": {
                "min_count": self.min_count, "max_length": self.max_length,
                "max_entries": self.statistics.max_entries, "window": self.statistics.window,
                "min_entropy": self.min_entropy, "min_pmi": self.min_pmi,
                "edge_filter": self.edge_filter,
            },
            "sources": self.sources,
            "statistics": self.statistics.to_dict(),
        }
        atomic_write_text(path, json.dumps(data, ensure_ascii=True, separators=(",", ":")))

    @classmethod
    def load(cls, path: str) -> "IncrementalAnalyzer":
        """保存した中身を読み、続きから使えるようにする。

        IncrementalPhraseState が保存した古いファイルも読める。古いファイルには文章が
        残っていないので、「数えてあったタグを、その回数だけ読んだ」ものとして始める。
        """
        with Path(path).open("r", encoding="utf-8") as f:
            data = json.load(f)
        if not isinstance(data, dict):
            raise ValueError("逐次解析の保存ファイルではありません")
        if "counts" in data and "format" not in data:
            return cls._from_old_state(IncrementalPhraseState.from_dict(data))
        if data.get("format") != ANALYZER_FORMAT:
            raise ValueError("逐次解析の保存ファイルではありません")
        if data.get("version") != ANALYZER_VERSION:
            raise ValueError(f"保存ファイルの版 {data.get('version')} は、この版の japhrase では読めません")
        analyzer = cls(**data["settings"])
        analyzer.statistics = SequentialStatistics.from_dict(data["statistics"])
        analyzer.sources = dict(data.get("sources", {}))
        return analyzer

    @classmethod
    def _from_old_state(cls, state: "IncrementalPhraseState") -> "IncrementalAnalyzer":
        analyzer = cls()
        stats = analyzer.statistics
        for tag, count in state.counts.items():
            if count > 0:
                stats.add([analyzer._join(u) for u, _ in analyzer._tokenizer.runs(tag)], weight=int(count))
        # いつ出てきたかは古いファイルに無い。すべて「これまでのどこか」とみなす
        stats.total_texts = max(state.total_texts, 0)
        for entry in stats.entries.values():
            entry.docs = min(entry.count, stats.total_texts)
            entry.first, entry.last, entry.recent = 1, stats.total_texts, 0.0
        return analyzer

    # ---- 中の計算 -------------------------------------------------------
    def _join(self, units: Sequence[str]) -> Run:
        """単位の列を、位置つきの1本の文字列にする（英単語の間だけ空白を入れる）。"""
        pieces: List[str] = []
        starts: List[int] = []
        ends: List[int] = []
        at, previous_word = 0, False
        for unit in units:
            word = self._tokenizer.is_word(unit)
            if word and previous_word:
                pieces.append(" ")
                at += 1
            starts.append(at)
            pieces.append(unit)
            at += len(unit)
            ends.append(at)
            previous_word = word
        return "".join(pieces), starts, ends

    def _cuts(self, units: Sequence[str], run: Run) -> List[int]:
        """連なりの中の切れ目（何単位目の後で切るか）。

        左の並びの次に来る物のばらつき + 右の並びの前に来る物のばらつき - またぐ結びつき に、
        字種の並び（漢字→ひらがな など）ごとの出発点を足し、正なら切る。
        new_phrases で知らせた言葉の内側は切らない（長い言葉を優先する）。
        """
        stats = self.statistics
        get, total = stats.entries.get, stats.total_units
        joined, starts, ends = run
        size = len(units)
        scale = min(1.0, _GAP_ENTROPY_SCALE / math.log(total + 2))
        words = [self._tokenizer.is_word(u) for u in units]
        kinds = [_script_class(u[0]) for u in units]
        inside = [False] * (size + 1)
        for i in range(size):
            for n in range(min(self.max_length, size - i), 1, -1):
                entry = get(joined[starts[i]:ends[i + n - 1]])
                if entry is not None and entry.flags & _KNOWN:
                    inside[i + 1:i + n] = [True] * (n - 1)
                    break
        cuts = []
        for k in range(1, size):
            if inside[k]:
                continue
            left = right = 0.0
            for n in range(1, min(_GAP_CONTEXT, k) + 1):
                entry = get(joined[starts[k - n]:ends[k - 1]])
                if entry is None or entry.count < 2:
                    break
                left = stats.entropy(entry.count, entry.right_s)
            for n in range(1, min(_GAP_CONTEXT, size - k) + 1):
                entry = get(joined[starts[k]:ends[k + n - 1]])
                if entry is None or entry.count < 2:
                    break
                right = stats.entropy(entry.count, entry.left_s)
            pmi = 0.0
            pair = get(joined[starts[k - 1]:ends[k]])
            if pair is not None:
                a, b = get(joined[starts[k - 1]:ends[k - 1]]), get(joined[starts[k]:ends[k]])
                if a is not None and b is not None:
                    pmi = math.log(pair.count * total / (a.count * b.count))
            if words[k - 1] and words[k]:
                prior, weight = _WORD_GAP_PRIOR, _WORD_GAP_PMI_WEIGHT
            else:
                prior, weight = _GAP_PRIOR.get(kinds[k - 1] + kinds[k], _GAP_PRIOR_OTHER), _GAP_PMI_WEIGHT
            if prior + scale * (left + right) - weight * pmi > 0:
                cuts.append(k)
        return cuts

    def _run_bits(self, run: Run) -> float:
        """直前の並びから次の単位を予想し、外れ方（-log2 確率）を足す。

        短い並びの予想を下敷きに、長い並びで見た回数を重ねる（見ていない物も確率 0 にしない）。
        """
        get, total = self.statistics.entries.get, self.statistics.total_units
        joined, starts, ends = run
        bits = 0.0
        for i, end in enumerate(ends):
            entry = get(joined[starts[i]:end])
            p = ((entry.count if entry else 0) + _SURPRISE_BASE) / (total + 1)
            for n in range(1, min(_SURPRISE_CONTEXT, i) + 1):
                context = get(joined[starts[i - n]:ends[i - 1]])
                if context is None or not context.right_n:
                    break
                entry = get(joined[starts[i - n]:end])
                p = ((entry.count if entry else 0) + p) / (context.right_n + 1)
            bits -= math.log2(p)
        return bits

    def _record(self, phrase: str, entry: GramEntry) -> Optional[PhraseRecord]:
        """言葉と認められるなら数字を付けて返す。切れ端やたまたまの並びなら None。"""
        if entry.n < 2 or entry.n > self.max_length:
            return None
        stats = self.statistics
        # 文の端と、忘れた続きは「毎回違う物が来た」とみなす
        left = stats.entropy(entry.count, entry.left_s)
        right = stats.entropy(entry.count, entry.right_s)
        if not self.edge_filter and min(left, right) < self.min_entropy:
            return None
        units = self._tokenizer.split_key(phrase)
        if self.edge_filter:
            first, last = units[0], units[-1]
            if (first in EnglishTokenizer.STOP_WORDS or last in EnglishTokenizer.STOP_WORDS
                    or _is_hiragana(first[0]) or first in _BAD_START or last in _RIGHT_STOP):
                return None
            # いつも「の」や the が付く言葉を、長い言葉の切れ端と取り違えない
            if left < self.min_entropy:
                left = self._entropy_without_particles(phrase, entry, units[0], True)
            if right < self.min_entropy:
                right = self._entropy_without_particles(phrase, entry, units[-1], False)
            if min(left, right) < self.min_entropy:
                return None
        joined, starts, ends = self._join(units)
        pmi = math.inf
        for k in range(1, len(units)):
            a, b = stats.entries.get(joined[:ends[k - 1]]), stats.entries.get(joined[starts[k]:])
            if a is not None and b is not None:
                pmi = min(pmi, math.log(entry.count * stats.total_units / (a.count * b.count)))
        if pmi is math.inf or pmi < self.min_pmi:
            return None
        score = (math.log(1 + entry.count) + math.log(entry.n)) * (1 + pmi) * (1 + min(left, right))
        return PhraseRecord(
            phrase=phrase, count=entry.count, error=entry.error, docs=entry.docs,
            first=entry.first, last=entry.last, pmi=pmi,
            left_entropy=left, right_entropy=right, score=score,
        )

    def _entropy_without_particles(self, phrase: str, entry: GramEntry, edge: str, on_left: bool) -> float:
        """助詞や the などは「毎回違う物が来た」とみなして、左右どちらかのばらつきを出し直す。

        それらが付いた形は edge_filter で言葉にならないので、切れ端の証拠にはならない。
        """
        get = self.statistics.entries.get
        s = entry.left_s if on_left else entry.right_s
        neighbours = list(_LEFT_STOP if on_left else _RIGHT_STOP)
        if self._tokenizer.is_word(edge):
            neighbours += [w + " " if on_left else " " + w for w in EnglishTokenizer.STOP_WORDS]
        for x in neighbours:
            extended = get(x + phrase if on_left else phrase + x)
            if extended is not None:
                s -= _clogc(extended.count)
        return self.statistics.entropy(entry.count, s)

    def _is_rising(self, entry: GramEntry) -> bool:
        """最近出てきた文章の数が、これまでの割合から見込まれる数を大きく超えたか。

        一度知らせたら、落ち着くまでは繰り返し知らせない。
        """
        stats = self.statistics
        texts, decay = stats.total_texts, math.exp(-1.0 / stats.window)
        recent_texts = (1.0 - decay ** texts) / (1.0 - decay)
        expected = min(1.0, (entry.docs + entry.error) / texts) * recent_texts
        excess = (entry.recent - expected) / math.sqrt(expected + 1.0)
        if entry.flags & _RISING:
            if excess < 1.0:
                entry.flags &= ~_RISING
            return False
        if entry.recent >= self.min_count and excess >= 3.0:
            entry.flags |= _RISING
            return True
        return False
