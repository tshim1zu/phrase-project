# coding: utf-8
"""逐次テキスト解析（IncrementalAnalyzer / SequentialStatistics / stream コマンド）のテスト

合格の線:
1. 1つずつ・5つずつ・まとめて、の3通りで同じ結果。上限なしなら、全部を数え直した答えとも完全に一致。
   上限ありなら、本当の回数が示した範囲に入る。
2. 途中で保存→読み込み→続き、が通しの結果と一致。
3. 覚える量が上限を超えない。1文章あたりの時間が、読んだ量が10倍になっても増え続けない。
4. 手で区切った文で、今の segmenter より悪くない。
5. 日本語・英語・空文字・絵文字・改行だけ・とても長い1行でも止まらない。
"""

import json
import math
import random
import time
from collections import Counter
from pathlib import Path

import pytest
from click.testing import CliRunner

from japhrase import IncrementalAnalyzer, PhraseExtracter, StreamingPhraseExtracter, TextSegmenter
from japhrase.cli import cli
from japhrase.incremental import IncrementalPhraseState
from japhrase.tokenizers import MixedTokenizer

FIXTURE = Path(__file__).parent / "fixtures" / "segmentation_gold.txt"


def _gold():
    lines = FIXTURE.read_text(encoding="utf-8").splitlines()
    return [line for line in lines if line and not line.startswith("#")]


def _plain(gold):
    return gold.replace("|", " " if gold[0].isascii() else "")


def _corpus(n, seed=0):
    """自作の部品を組み合わせた、日本語と英語の混ざった文章。"""
    rng = random.Random(seed)
    who = ["図書館", "パン屋", "始発電車", "天気予報", "利用者カード", "Tokyo Station", "machine learning"]
    what = ["返却期限", "小麦粉", "時刻表", "気象データ", "weather forecast", "窓口", "温度"]
    do = ["を確かめる。", "が変わった！", "はまだ届かない", "を2回調べた。\nそのあと休む。", " is late today."]
    return [
        rng.choice(who) + rng.choice(["の", "と", "、"]) + rng.choice(what) + rng.choice(do) + str(rng.randrange(n))
        for _ in range(n)
    ]


def _recount(texts, max_n):
    """全部の文章を集めてから数え直した答え（逐次の計算を使わない）。"""
    tok, counts, docs = MixedTokenizer(), Counter(), Counter()
    for text in texts:
        seen = set()
        for units, _ in tok.runs(text):
            for i in range(len(units)):
                key = ""
                for j in range(i, min(i + max_n, len(units))):
                    if j > i and tok.is_word(units[j - 1]) and tok.is_word(units[j]):
                        key += " "
                    key += units[j]
                    counts[key] += 1
                    seen.add(key)
        docs.update(seen)
    return counts, docs


def _state(analyzer):
    return analyzer.statistics.to_dict(), analyzer.phrases()


@pytest.mark.parametrize("max_entries", [None, 1500])
def test_same_result_however_the_texts_are_handed_over(max_entries):
    texts = _corpus(600)
    outcomes = []
    for size in (1, 5, len(texts)):
        analyzer = IncrementalAnalyzer(max_entries=max_entries)
        results = []
        for i in range(0, len(texts), size):
            results += analyzer.add_many(texts[i:i + size])
        outcomes.append((results, _state(analyzer)))
    assert outcomes[0] == outcomes[1] == outcomes[2]


def test_unbounded_counts_equal_a_full_recount():
    texts = _corpus(600)
    analyzer = IncrementalAnalyzer(max_entries=None)
    analyzer.add_many(texts)
    counts, docs = _recount(texts, analyzer.statistics.max_n)
    entries = analyzer.statistics.entries
    assert {k: e.count for k, e in entries.items()} == counts
    assert {k: e.docs for k, e in entries.items()} == docs
    assert all(e.error == 0 for e in entries.values())
    assert analyzer.memory()["max_count_error"] == 0


@pytest.mark.parametrize("max_entries", [300, 1500])
def test_bounded_counts_stay_inside_the_stated_error(max_entries):
    texts = _corpus(1500)
    analyzer = IncrementalAnalyzer(max_entries=max_entries)
    analyzer.add_many(texts)
    memory = analyzer.memory()
    assert memory["peak_entries"] <= max_entries and memory["forgotten"] > 0
    counts, _ = _recount(texts, analyzer.statistics.max_n)
    entries = analyzer.statistics.entries
    for phrase, true_count in counts.items():
        low, high = analyzer.count(phrase)
        assert low <= true_count <= high, phrase
        assert high - low <= memory["max_count_error"]
    assert set(entries) <= set(counts)
    # 範囲が広すぎて何も言っていない、ということがない
    if max_entries == 1500:
        assert memory["max_count_error"] < max(counts.values()) / 4


def test_pmi_and_entropy_match_phrase_extracter():
    """差分で足した統計から出す値が、PhraseExtracter の全件走査の値と同じになる。"""
    texts = ["図書館の返却期限", "図書館で借りた本の返却期限", "町の図書館へ行く", "駅の図書館が休む"]
    analyzer = IncrementalAnalyzer(max_entries=None)
    analyzer.add_many(texts)
    extracter = PhraseExtracter(verbose=0)
    phrases = ["図書館", "返却期限", "の", "図書"]
    expected = extracter.calculate_branching_entropy(texts, phrases)
    for phrase in phrases:
        assert analyzer.statistics.branching_entropy(phrase) == pytest.approx(expected[phrase][:2])


@pytest.mark.parametrize("max_entries", [None, 1500])
def test_resume_from_disk_equals_an_uninterrupted_run(tmp_path, max_entries):
    texts = _corpus(600)
    whole = IncrementalAnalyzer(max_entries=max_entries)
    expected = whole.add_many(texts)
    part = IncrementalAnalyzer(max_entries=max_entries)
    results = []
    for i in range(0, len(texts), 170):
        results += part.add_many(texts[i:i + 170])
        part.save(str(tmp_path / "state.json"))
        part = IncrementalAnalyzer.load(str(tmp_path / "state.json"))
    assert results == expected
    assert _state(part) == _state(whole)


def test_time_per_text_and_memory_stay_flat():
    """1,000件目のあたりと10,000件目のあたりで、1文章あたりの時間が大きく変わらない。

    ほかの処理の混み具合に左右されないよう、CPU 時間で、100件ずつの中央値を比べる。
    """
    texts = _corpus(11000)
    analyzer = IncrementalAnalyzer(max_entries=20000)
    blocks = []
    for i in range(0, len(texts), 100):
        begin = time.thread_time()
        for text in texts[i:i + 100]:
            analyzer.add(text)
        blocks.append(time.thread_time() - begin)
    early, late = sum(blocks[5:15]), sum(blocks[95:105])
    assert late < 3 * early + 0.05, (early, late)
    assert analyzer.memory()["peak_entries"] <= 20000


def _boundary_f1(cuts, golds):
    hit = found = wanted = 0
    for cut, gold in zip(cuts, golds):
        true, at = set(), 0
        for piece in gold.split("|")[:-1]:
            at += len(piece)
            true.add(at)
            at += gold[0].isascii()
        hit, found, wanted = hit + len(cut & true), found + len(cut), wanted + len(true)
    return 2 * hit / (found + wanted)


def _old_cuts(text, threshold, min_chunk_length):
    segments = TextSegmenter().smart_split(text, threshold=threshold, min_chunk_length=min_chunk_length)
    cuts, at = set(), 0
    for segment in segments[:-1]:
        at = text.index(segment, at) + len(segment)
        cuts.add(len(text[:at].rstrip()))
    return cuts


def test_segmentation_is_not_worse_than_the_existing_segmenter():
    """設定を選ぶのに使っていない偶数番目の文で比べる。"""
    golds = _gold()
    analyzer = IncrementalAnalyzer()
    new = [{end for _, end in analyzer.add(_plain(g)).spans[:-1]} for g in golds]
    even = slice(1, None, 2)
    new_f1 = _boundary_f1(new[even], golds[even])
    old_f1 = max(
        _boundary_f1([_old_cuts(_plain(g), t, m) for g in golds[even]], golds[even])
        for t in (None, 0.0, 0.05, 0.1) for m in (1, 2, 3, 10)
    )
    tok = MixedTokenizer()
    everywhere = _boundary_f1(
        [{end for _, spans in tok.runs(_plain(g)) for _, end in spans[:-1]} for g in golds[even]], golds[even])
    assert new_f1 > old_f1 + 0.1
    assert new_f1 > everywhere + 0.1
    assert new_f1 > 0.85


def test_new_phrase_is_reported_once_when_it_becomes_a_phrase():
    analyzer = IncrementalAnalyzer()
    texts = ["図書館の返却期限を見る", "本の返却期限は明日", "返却期限が過ぎた", "次の返却期限も書く"]
    reported = [[p.phrase for p in r.new_phrases] for r in analyzer.add_many(texts)]
    assert "返却期限" in reported[2]
    assert sum("返却期限" in names for names in reported) == 1
    assert not any("却期限" in names or "返却期" in names for names in reported)
    assert analyzer.phrases(1)[0].phrase == "返却期限"


def test_english_phrases_and_segments_keep_the_original_text():
    analyzer = IncrementalAnalyzer()
    texts = ["Machine learning needs data.", "She reads about machine learning, slowly.", "Machine Learning is fun."]
    results = analyzer.add_many(texts)
    assert [p.phrase for p in results[2].new_phrases] == ["machine learning"]
    last = analyzer.add("Why Machine Learning? No idea.")
    assert "Machine Learning" in last.segments
    text = "Why Machine Learning? No idea."
    assert [text[a:b] for a, b in last.spans] == last.segments


def test_rising_is_reported_for_a_burst_but_not_for_steady_use():
    analyzer = IncrementalAnalyzer(window=50)
    who = ["駅", "町", "朝", "店"]
    rising = []
    for i in range(600):
        # 「天気予報」は10回に1回ずっと出る。「返却期限」はまばらに出て、400番目から急に増える
        word = "天気予報" if i % 10 == 0 else "返却期限" if i % 97 == 5 or i >= 400 and i % 3 == 0 else "散歩"
        result = analyzer.add(f"{who[i % 4]}の{word}{'をはがも'[i // 4 % 4]}{who[i // 3 % 4]}")
        rising += [(i, p.phrase) for p in result.rising]
    burst = [i for i, phrase in rising if phrase == "返却期限"]
    assert len(burst) == 1 and 400 <= burst[0] < 430
    assert "天気予報" not in [phrase for _, phrase in rising]


def test_surprise_falls_for_familiar_text_and_uses_the_past_only():
    analyzer = IncrementalAnalyzer()
    first = analyzer.add("図書館の返却期限").surprise
    assert first == pytest.approx(math.log2(1 / 1e-4))
    for _ in range(5):
        familiar = analyzer.add("図書館の返却期限").surprise
    assert familiar < 1.0 < analyzer.add("冷蔵庫と小麦粉").surprise


@pytest.mark.parametrize("text", ["", "\n\n\r\n", "   ", "😀🎉👨‍👩‍👧", "。、！？", "\ud800", "a", "あ", "é\u0301", "\x00"])
def test_odd_input_does_not_stop(text, tmp_path):
    analyzer = IncrementalAnalyzer(min_count=2)
    for _ in range(3):
        result = analyzer.add(text)
        assert math.isfinite(result.surprise)
    analyzer.phrases()
    analyzer.save(str(tmp_path / "s.json"))
    assert _state(IncrementalAnalyzer.load(str(tmp_path / "s.json"))) == _state(analyzer)


def test_very_long_line_stays_within_the_limit():
    rng = random.Random(3)
    text = "".join(rng.choice("図書館駅町朝店のはが") for _ in range(30000))
    analyzer = IncrementalAnalyzer(max_entries=5000)
    analyzer.add("あ" * 5000)
    result = analyzer.add(text)
    assert "".join(result.segments) == text
    assert analyzer.memory()["peak_entries"] <= 5000


def test_wrong_types_and_settings_are_refused():
    with pytest.raises(TypeError):
        IncrementalAnalyzer().add(None)
    with pytest.raises(TypeError):
        IncrementalAnalyzer().add_many("1つの文章")
    with pytest.raises(ValueError):
        IncrementalAnalyzer(max_entries=5)


def test_old_state_file_can_be_continued(tmp_path):
    path = str(tmp_path / "old.json")
    old = IncrementalPhraseState(min_length=1)
    old.counts = {"図書館": 4, "図書館の本": 2}
    old.total_texts = 5
    old.save(path)
    analyzer = IncrementalAnalyzer.load(path)
    assert analyzer.count("図書館") == (6, 6)
    assert analyzer.add("図書館へ行く").index == 6
    assert analyzer.count("図書館") == (7, 7)
    # 新しい形式を古い部品で開いても、黙って空の状態にはしない
    analyzer.save(path)
    with pytest.raises(ValueError):
        IncrementalPhraseState.load(path)


def test_streaming_extracter_no_longer_depends_on_chunk_size():
    base = (Path(__file__).parent / "fixtures" / "test_ja.txt").read_text(encoding="utf-8-sig").split("\n")
    texts = [t for t in base if t] * 3
    outcomes = []
    for size in (1, 5, len(texts)):
        ex = StreamingPhraseExtracter(min_count=3, min_length=2, max_length=10)
        for i in range(0, len(texts), size):
            ex.add_chunk(texts[i:i + size], return_results=False)
        df = ex.finalize()
        outcomes.append(list(zip(df["seqchar"], df["freq"])))
    assert outcomes[0] == outcomes[1] == outcomes[2]
    whole = PhraseExtracter(min_count=3, min_length=2, max_length=10, verbose=0).extract(texts)
    assert dict(outcomes[0]) == dict(zip(whole["seqchar"], whole["freq"]))
    assert dict(outcomes[0])["機械学習"] == 24


class TestStreamCommand:
    def _run(self, *args, **kwargs):
        return CliRunner().invoke(cli, ["stream", *map(str, args)], **kwargs)

    def test_stdin_gives_one_line_per_text(self):
        text = "図書館の返却期限\n\n本の返却期限\nこの返却期限😀\n"
        result = self._run("--format", "jsonl", input=text.encode("utf-8"))
        assert result.exit_code == 0, result.output
        rows = [json.loads(line) for line in result.stdout.splitlines()]
        assert [row["line"] for row in rows] == [1, 3, 4]
        assert [p["phrase"] for p in rows[-1]["new_phrases"]] == ["返却期限"]

    @pytest.mark.parametrize("encoding", ["utf-8", "utf-8-sig", "cp932"])
    def test_resume_reads_only_the_lines_added_since(self, tmp_path, encoding):
        texts = [t.replace("\n", "") for t in _corpus(60)]
        source, state = tmp_path / "log.txt", tmp_path / "state.json"
        source.write_text("\n".join(texts[:40]) + "\n", encoding=encoding)
        assert self._run(source, "--state-path", state).exit_code == 0
        source.write_text("\n".join(texts) + "\n", encoding=encoding)
        second = self._run(source, "--state-path", state, "--resume", "--save-every", 7)
        assert second.exit_code == 0, second.output
        assert second.stdout.splitlines()[0].startswith("41\t")
        whole = IncrementalAnalyzer()
        whole.add_many(texts)
        assert _state(IncrementalAnalyzer.load(str(state))) == _state(whole)

    def test_mistakes_are_reported(self, tmp_path):
        broken = tmp_path / "broken.json"
        broken.write_text("{}", encoding="utf-8")
        assert self._run("--resume", input="a").exit_code == 1
        assert self._run("--state-path", broken, "--resume", input="a").exit_code == 1
        assert broken.read_text(encoding="utf-8") == "{}"
