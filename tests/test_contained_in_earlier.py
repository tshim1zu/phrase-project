"""上位のフレーズに含まれる候補を除く処理が、総当たりと同じ答えを、短い時間で出すこと。"""
import random
import time

import numpy as np
import pandas as pd

from japhrase import PhraseExtractor


def _brute_force(phrases):
    return [any(p in earlier for earlier in phrases[:i]) for i, p in enumerate(phrases)]


def test_same_answer_as_brute_force():
    rng = random.Random(20261223)
    for _ in range(3000):
        phrases = ["".join(rng.choice("あいう ") for _ in range(rng.randint(0, 6)))
                   for _ in range(rng.randint(0, 14))]
        assert PhraseExtractor._contained_in_earlier(phrases) == _brute_force(phrases), phrases


def _old_hold_higherrank(pe, df):
    """2026-12-23 に置き換える前の hold_higherrank（既定の設定で通る部分）をそのまま写したもの。"""
    base_score = pe.weight_freq * np.log(1 + df[pe.clm_freq].astype(float)) \
        + pe.weight_len * np.log(df[pe.clm_length].astype(float))
    if pe.short_kana_penalty > 0:
        base_score = base_score - df[pe.clm_seqchar].astype(str).map(pe._kana_fragment_penalty)
    df[pe.clm_sc] = base_score
    df[pe.clm_knowns] = df[pe.clm_seqchar].astype(str).apply(lambda x: x in pe.knowns)
    df = df.sort_values(by=[pe.clm_knowns, pe.clm_sc], ascending=False).reset_index()
    dups = []
    for i, row in df.iterrows():
        flags = [(row[pe.clm_seqchar] in higher_phrase)
                 for higher_phrase in df.loc[:i-1, pe.clm_seqchar].values]
        dups.append(any(flags))
    if len(df):
        df = df.loc[~np.array(dups)]
    return df


def test_whole_table_matches_old_code_including_ties_and_order():
    """同点の多い表でも、残る行・行の順・番号・全部の列が、前の書き方と一致する。"""
    rng = random.Random(7)
    pe = PhraseExtractor(verbose=0)
    tied_tables = 0
    for _ in range(150):
        phrases = ["".join(rng.choice("機械学習あ") for _ in range(rng.randint(1, 5)))
                   for _ in range(rng.randint(0, 25))]
        table = pd.DataFrame({
            pe.clm_seqchar: pd.Series(phrases, dtype=object),
            pe.clm_freq: pd.Series([rng.randint(2, 3) for _ in phrases], dtype=float),
            pe.clm_length: pd.Series([len(x) for x in phrases], dtype=int),
        })
        expected = _old_hold_higherrank(pe, table.copy())
        actual = pe.hold_higherrank(table.copy())
        pd.testing.assert_frame_equal(actual, expected, check_exact=True)
        tied_tables += int(expected[pe.clm_sc].duplicated().any())
    assert tied_tables > 50  # 同点を実際に試していること


def test_many_candidates_finish_quickly():
    rng = random.Random(1)
    phrases = ["".join(rng.choice("あいうえおかきくけこ") for _ in range(rng.randint(2, 16)))
               for _ in range(20000)]
    start = time.process_time()
    PhraseExtractor._contained_in_earlier(phrases)
    # 総当たりだと2億回の比較になる。混んだ機械でも落ちないよう、CPU時間で余裕をもって見る。
    assert time.process_time() - start < 20
