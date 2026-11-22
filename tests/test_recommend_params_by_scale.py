# coding: utf-8
"""規模連動: 文書数・総文字数 -> (min_count, min_length)。規模が大きいほど値は非減少。"""
from japhrase.parameter_optimizer import recommend_params_by_scale as f


def test_small_medium_large_values():
    assert f(5, 1_000) == (2, 2)
    assert f(50, 100_000) == (6, 4)
    assert f(500, 1_000_000) == (8, 5)


def test_monotone_in_scale():
    prev = (0, 0)
    for chars in [100, 1_000, 5_000, 10_000, 100_000, 1_000_000, 10_000_000, 10**9]:
        cur = f(10_000, chars)
        assert cur[0] >= prev[0] and cur[1] >= prev[1], (chars, cur, prev)
        prev = cur


def test_bounds_and_degenerate_inputs():
    mc, ml = f(10**6, 10**12)
    assert mc == 15 and ml == 5
    assert f(0, 0) == (2, 2)
    assert f(1, 10**6)[0] == 2   # 文書が1本なら min_count は2止まり
