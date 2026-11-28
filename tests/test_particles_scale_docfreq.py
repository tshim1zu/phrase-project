# coding: utf-8
"""助詞断片の減点・コーパス規模連動・文書頻度列のテスト（辞書・形態素解析なし）。"""
import pytest

from japhrase import PhraseExtracter
from japhrase.parameter_optimizer import ParameterOptimizer, recommend_params_by_scale


# ---- 1. ひらがなだけの短い断片の減点 ----

def _kana_corpus():
    # 前後の語を毎回変え、助詞『から』『では』だけが繰り返される（漢字入りの決め台詞は6回）
    pool = "山川花鳥風月雪空海森星雲石道橋城村畑船"
    lines = []
    for i in range(30):
        a = pool[i % len(pool)] + pool[(i * 3 + 1) % len(pool)] + pool[(i * 7 + 2) % len(pool)]
        b = pool[(i * 5 + 3) % len(pool)] + pool[(i * 11 + 4) % len(pool)]
        lines.append(f"{a}から{b}では")
    return lines


def test_short_kana_penalty_demotes_particles():
    lines = _kana_corpus()
    off = PhraseExtracter(verbose=0, min_count=3, short_kana_penalty=0, doc_freq=False).get_dfphrase(lines)
    on = PhraseExtracter(verbose=0, min_count=3, doc_freq=False).get_dfphrase(lines)
    seq_off, seq_on = list(off["seqchar"]), list(on["seqchar"])
    assert seq_off[0] in ("から", "では")           # 減点なしでは助詞が先頭
    assert seq_on[0] not in ("から", "では")        # 減点ありでは助詞が先頭に来ない
    assert seq_on.index("から") > seq_off.index("から")


def test_penalty_scores():
    pe = PhraseExtracter(verbose=0)
    assert pe._kana_fragment_penalty("から") == pe.short_kana_penalty
    assert pe._kana_fragment_penalty("あなた") == pe.short_kana_penalty * 0.5
    assert pe._kana_fragment_penalty("かもしれない") == 0.0   # 4字以上は引かない
    assert pe._kana_fragment_penalty("リス") == 0.0           # カタカナは対象外
    assert pe._kana_fragment_penalty("言語") == 0.0           # 漢字は対象外
    assert PhraseExtracter(verbose=0, short_kana_penalty=0)._kana_fragment_penalty("から") == 0.0


def test_english_unaffected():
    assert PhraseExtracter(verbose=0, lang="en")._kana_fragment_penalty("ab") == 0.0


# ---- 2. コーパス規模への連動 ----

def test_scale_formula_values():
    assert recommend_params_by_scale(10, 5000) == (2, 4)
    assert recommend_params_by_scale(10, 10000) == (3, 4)
    assert recommend_params_by_scale(10, 40000) == (5, 4)
    assert recommend_params_by_scale(2, 40000) == (5, 3)       # 文書数が少ない
    assert recommend_params_by_scale(10, 10**9) == (15, 4)     # 上限
    assert recommend_params_by_scale(0, 0) == (2, 3)           # 空でも落ちない


def test_scale_is_monotone_in_total_chars():
    prev = 0
    for chars in [1, 100, 1000, 5000, 20000, 10**5, 10**6, 10**7, 10**9]:
        mc, ml = recommend_params_by_scale(5, chars)
        assert 2 <= mc <= 15 and mc >= prev
        prev = mc


def test_optimizer_min_count_follows_total_chars():
    opt = ParameterOptimizer()
    few_long = ["あ" * 1000 + "い" * 1000] * 40          # 40文書・8万字
    few_short = ["あいうえお"] * 40                       # 40文書・200字
    assert opt.recommend_parameters(few_long).min_count > opt.recommend_parameters(few_short).min_count


# ---- 3. 文書頻度の列 ----

def test_docfreq_column_separates_catchphrase_and_theme():
    docs = [
        "ここで決め台詞を言うぞ。決め台詞だぞ",
        "決め台詞の時間です",
        "決め台詞を聞いて",
        "テーマ語テーマ語テーマ語テーマ語テーマ語",
    ]
    df = PhraseExtracter(verbose=0, min_count=2, min_length=3, short_kana_penalty=0).get_dfphrase(docs)
    assert "docfreq" in df.columns
    row = df.set_index("seqchar")
    assert row.loc["決め台詞", "docfreq"] == 3          # 3文書に出る
    theme = "テーマ語テーマ語テーマ語"
    assert row.loc[theme, "docfreq"] == 1               # 1文書に集中
    assert row.loc[theme, "freq"] >= 3


def test_docfreq_can_be_disabled():
    df = PhraseExtracter(verbose=0, min_count=2, doc_freq=False).get_dfphrase(["決め台詞決め台詞", "決め台詞"])
    assert "docfreq" not in df.columns
