# coding: utf-8
"""Tests for generic IncrementalOverlapIndex (text + integer token sequences + save/load)."""
import pytest
from japhrase.incremental_overlap import IncrementalOverlapIndex


def test_text_exact_maximal_extension():
    idx = IncrementalOverlapIndex(seed_len=8, min_match_len=10, max_postings=16)
    r1 = idx.add("D1", "前置き。心理学における記憶の仕組みについて具体的な実験例を挙げて考察する。結論。")
    assert r1.overlaps == []

    r2 = idx.add("D2", "導入文。心理学における記憶の仕組みについて具体的な実験例を挙げて考察する。終わり。")
    assert len(r2.overlaps) == 1
    ov = r2.overlaps[0]
    assert ov.other_id == "D1"
    assert ov.max_span_len == len("。心理学における記憶の仕組みについて具体的な実験例を挙げて考察する。")
    assert ov.spans[0].tokens == "。心理学における記憶の仕組みについて具体的な実験例を挙げて考察する。"


def test_discrete_int_sequence_music_tokens():
    """Works identically on non-text discrete sequences (e.g. musical note tokens)."""
    idx = IncrementalOverlapIndex(seed_len=4, min_match_len=6, max_postings=16)
    motif = [60, 62, 64, 67, 65, 64, 62, 60]
    assert idx.add("S1", [0, 0] + motif + [1, 1]).overlaps == []
    r2 = idx.add("S2", [55, 57] + motif + [72, 74])
    assert len(r2.overlaps) == 1
    assert r2.overlaps[0].other_id == "S1"
    assert r2.overlaps[0].max_span_len == 8
    assert r2.overlaps[0].spans[0].tokens == motif


def test_max_postings_cap_prevents_boilerplate_blowup():
    idx = IncrementalOverlapIndex(seed_len=5, min_match_len=5, max_postings=2)
    idx.add("A", "XXXXX11111")
    idx.add("B", "XXXXX22222")
    # 3rd doc triggers cap on "XXXXX"
    idx.add("C", "XXXXX33333")
    r4 = idx.add("D", "XXXXX44444")
    assert idx.num_capped_seeds >= 1
    assert r4.n_capped_seeds_skipped >= 1
    assert r4.overlaps == []


def test_save_and_load_resume(tmp_path):
    p = tmp_path / "ov_state.json"
    idx = IncrementalOverlapIndex(seed_len=6, min_match_len=8, max_postings=16)
    idx.add("R1", "これは共通する長いテスト文章のサンプルです。")
    idx.save(p)

    idx2 = IncrementalOverlapIndex.load(p)
    assert idx2.num_sequences == 1
    r2 = idx2.add("R2", "冒頭が違う。これは共通する長いテスト文章のサンプルです。末尾も違う。")
    assert len(r2.overlaps) == 1
    assert r2.overlaps[0].other_id == "R1"
    assert r2.overlaps[0].max_span_len == len("これは共通する長いテスト文章のサンプルです。")
