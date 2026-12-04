"""Preserve report-candidate semantics with threshold-bounded Python distance."""
import importlib.util
import sys
import unittest
from itertools import product
from types import SimpleNamespace
from unittest.mock import Mock, patch

from japhrase import report_candidates as tool
from japhrase.similarity import SimilarityAnalyzer

BASE = "a" * 40
AT = "b" * 4 + "a" * 36
BELOW = "b" * 5 + "a" * 35


class ReportCandidateBoundedFallbackTests(unittest.TestCase):
    def test_bounded_distance_matches_full_distance_on_short_normalized_unicode(self):
        full = SimilarityAnalyzer(method="levenshtein")._levenshtein_pure_python
        tokens = sorted({tool.normalize("".join(word))
                         for size in range(1, 5)
                         for word in product(("あ", "é", "e\u0301"), repeat=size)})
        for a, b in product(tokens, repeat=2):
            distance = full(a, b)
            longest = max(len(a), len(b))
            for threshold in (0.5, 0.74, 0.9, 0.925, 1.0, 1 - distance / longest):
                if threshold < 0.5:
                    continue
                cutoff = tool._max_distance(longest, threshold)
                got = tool._bounded_distance(a, b, cutoff)
                self.assertEqual(got, min(distance, cutoff + 1))
                self.assertEqual(1 - got / longest >= threshold,
                                 1 - distance / longest >= threshold)

    def test_fallback_preserves_threshold_order_and_budget(self):
        fixtures = [[BASE, BASE], [BASE, AT], [BASE, BELOW], [BASE, "a" * 24],
                    ["", ""], [BASE, BELOW + "\n" + AT]]
        full = SimilarityAnalyzer(method="levenshtein")
        with patch.dict(sys.modules, {"Levenshtein": None}):
            for budget in (1599, 1600, 3200):
                with patch.object(tool, "MAX_CELLS", budget):
                    with patch.object(tool, "_select_scorer", return_value=full.similarity_levenshtein):
                        original = [tool.scan(f) for f in fixtures]
                    bounded = [tool.scan(f) for f in fixtures]
                    self.assertEqual(bounded, original)
                    if budget == 1600:
                        self.assertEqual(bounded[-1]["not_assessed"], [{"reason": "work_limit"}])
                        self.assertEqual(bounded[-1]["candidates"], [])
                    if budget == 3200:
                        self.assertEqual(bounded[-1]["candidates"][0]["distance"], 4)
            self.assertEqual(tool.scan([BASE, AT])["candidates"][0]["score"], 0.9)
            self.assertEqual(tool.MAX_REPORTS, 12)
            with self.assertRaisesRegex(ValueError, "expected 2 to 12 reports"):
                tool.scan([BASE] * 13)

    def test_importable_native_module_keeps_the_original_dispatch(self):
        distance = Mock(return_value=4)
        with patch.dict(sys.modules, {"Levenshtein": SimpleNamespace(distance=distance)}):
            result = tool.scan([BASE, AT])
        distance.assert_called_once_with(BASE, AT)
        self.assertEqual(result["candidates"][0]["score"], 0.9)

    @unittest.skipUnless(importlib.util.find_spec("Levenshtein"), "native Levenshtein is not installed")
    def test_native_route_and_python_fallback_return_same_candidates(self):
        for fixture in ([BASE, AT + "\n" + BELOW], [BASE, BASE], ["", ""]):
            native = tool.scan(fixture)
            with patch.dict(sys.modules, {"Levenshtein": None}):
                fallback = tool.scan(fixture)
            self.assertEqual(native, fallback)
