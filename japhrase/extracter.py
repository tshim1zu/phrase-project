"""
日本語フレーズ抽出モジュール
"""

__author__ = "Takeshi SHIMIZU"
__copyright__ = "Copyright 2023"

import numpy as np
import pandas as pd
from collections import Counter
import re
import logging
from typing import List, Dict, Any, Optional, Union
try:
    from tqdm import tqdm
except ImportError:
    def tqdm(iterable, **kwargs):
        """Fallback implementation of tqdm for progress bar when not installed.
        
        Args:
            iterable: Iterable to wrap (returned as-is if tqdm not available).
            **kwargs: Additional keyword arguments (ignored).
        
        Returns:
            The input iterable unchanged.
        """
        return iterable

from .constants import DEFAULT_REMOVES, DEFAULT_UNNECESSARY
from .patterns import get_positive_patterns, get_negative_patterns

logger = logging.getLogger(__name__)

# Optional dependency for optimized Levenshtein distance
try:
    import Levenshtein
    HAS_LEVENSHTEIN = True
except ImportError:
    HAS_LEVENSHTEIN = False

# Lazy import to avoid circular dependency
_similarity_analyzer = None

def _get_similarity_analyzer():
    """Get or create SimilarityAnalyzer instance (lazy initialization)"""
    global _similarity_analyzer
    if _similarity_analyzer is None:
        from .similarity import SimilarityAnalyzer
        _similarity_analyzer = SimilarityAnalyzer(method='levenshtein')
    return _similarity_analyzer


# Evidence-based presets from Optuna optimization experiments
PRESETS = {
    'sns': {
        'min_count': 6,
        'max_length': 9,
        'min_length': 5,
        'threshold_originality': 0.52,
        'description': 'SNS/Twitter向け最適化パラメータ（短文、頻出フレーズ）',
    },
    'news': {
        'min_count': 5,
        'max_length': 10,
        'min_length': 3,
        'threshold_originality': 0.64,
        'description': 'ニュース/記事向け最適化パラメータ（やや長文、専門用語）',
    },
    'novel': {
        'min_count': 4,
        'max_length': 16,
        'min_length': 3,
        'threshold_originality': 0.6,
        'description': '小説向けパラメータ（繰り返し表現、情緒的フレーズ）',
    },
    'report': {
        'min_count': 10,
        'max_length': 24,
        'min_length': 4,
        'threshold_originality': 0.78,
        'description': 'レポート/論文採点向けパラメータ（定型表現、学術用語）',
    },
    'default': {
        'min_count': 6,
        'max_length': 16,
        'min_length': 4,
        'threshold_originality': 0.5,
        'description': 'デフォルト設定（汎用的なバランス型）',
    },
    # --- English presets (word-level N-gram) ---
    'en_default': {
        'min_count': 3,
        'max_length': 5,
        'min_length': 2,
        'threshold_originality': 0.5,
        'lang': 'en',
        'description': 'English default (general-purpose)',
    },
    'en_academic': {
        'min_count': 3,
        'max_length': 6,
        'min_length': 2,
        'threshold_originality': 0.6,
        'use_pmi': True,
        'lang': 'en',
        'description': 'English academic (multi-word terms)',
    },
}


class PhraseExtracter:
    """
    日本語テキストから頻出フレーズを抽出するクラス

    N-gramベースの頻度分析により、テキスト中で頻繁に出現するフレーズを検出します。
    SNSトレンド分析、ニュース話題抽出、頻出キーワード発見などに適しています。

    注意: このツールは「頻出フレーズ検出」であり、厳密な「新語判定」ではありません。

    使用例:
        >>> extractor = PhraseExtracter(min_count=6, max_length=16)
        >>> df_result = extractor.get_dfphrase(sentences)

    チューニング:
        >>> pe = PhraseExtractor()
        >>> pe.tune(texts)              # テキストに合わせてパラメータ最適化
        >>> pe.show_params()            # パラメータ確認（コピペ用コード付き）
        >>> pe.save_params("p.json")    # 保存（明示的）
        >>> pe = PhraseExtractor.load_params("p.json")  # 復元（明示的）
    """

    # 列名
    clm_seqchar = "seqchar"
    clm_sc = "sc_index"
    clm_freq = "freq"
    clm_length = "length"
    clm_originality = "originality"
    clm_knowns = "knowns"
    clm_periodic = "periodic"

    # lang='en'指定時、max_lengthが明示されなければこの値を使う
    # （英語は単語レベルN-gramのため、文字レベル前提の既定値16語では
    #   文丸ごとに近い長さまで候補が生成されてしまう）
    _DEFAULT_MAX_LENGTH_BY_LANG = {"en": 5, "eng": 5, "english": 5}

    def __init__(
        self,
        min_count=2,
        max_length=None,
        min_length=2,
        weight_freq=1.0,
        weight_len=1.0,
        removes=DEFAULT_REMOVES,
        unnecessary=DEFAULT_UNNECESSARY,
        threshold_originality=0.5,
        size_sentence=5000,
        knowns=None,
        selection=0,
        verbose=1,
        positive=None,
        negative=None,
        use_pmi=False,
        use_branching_entropy=False,
        pmi_weight=1.0,
        entropy_weight=1.0,
        lang="ja",
        short_kana_penalty=3.0,
        doc_freq=True,
    ):
        """
        Parameters:
            min_count (int): フレーズ出現回数の最小閾値
            max_length (int): フレーズの最大文字数（lang='en' の場合は最大単語数）。
                Noneの場合、lang='ja'なら16、lang='en'系なら5を使う。
            min_length (int): フレーズの最小文字数（lang='en' の場合は最小単語数）
            weight_freq (float): 頻度への重み
            weight_len (float): 長さへの重み
            removes (str): 走査前に除去する文字（lang='en' では未使用）
            unnecessary (list): 走査後に除去する文字列
            threshold_originality (float): 類似フレーズの除去閾値
            size_sentence (int): 一度にスキャンする配列のサイズ
            knowns (list): 既知語のリスト
            selection (int): セレクション機能の有無（0:無効, 1:有効）
            verbose (int): 進捗表示レベル
            positive (dict): ポジティブフィルター（Noneの場合はデフォルト使用）
            negative (dict): ネガティブフィルター（Noneの場合はデフォルト使用）
            use_pmi (bool): PMI（自己相互情報量）を使用するかどうか
            use_branching_entropy (bool): 分岐エントロピーを使用するかどうか
            pmi_weight (float): PMIの重み係数
            entropy_weight (float): エントロピーの重み係数
            lang (str): 言語 ('ja' or 'en')。'en' では単語レベルN-gramに切り替わる
            short_kana_penalty (float): ひらがなだけの短い連なり（助詞・接続・活用語尾の断片に
                なりやすい）の順位スコアから引く量。1〜2字は全量、3字は半量、4字以上は引かない。
                辞書・形態素解析を使わず、文字種と長さだけで判定する。0 で無効（従来動作）。
            doc_freq (bool): True なら結果に docfreq 列（そのフレーズを含む入力要素＝文書の数）を足す。
                決め台詞（複数文書に出る）とテーマ語（1文書に集中）の切り分けに使う。
        """
        from .tokenizers import get_tokenizer
        self._tokenizer = get_tokenizer(lang)
        self.lang = lang
        self.min_count = min_count
        self.weight_freq = weight_freq
        self.weight_len = weight_len
        if max_length is None:
            max_length = self._DEFAULT_MAX_LENGTH_BY_LANG.get(lang.lower().strip(), 16)
        self.max_length = max_length
        self.min_length = min_length
        self.removes = removes
        self.unnecessary = unnecessary
        self.knowns = knowns if knowns is not None else []
        self.size_sentence = size_sentence
        self.threshold_originality = threshold_originality
        self.selection = selection
        self.verbose = verbose
        self.positive_filter = positive if positive is not None else get_positive_patterns()
        self.negative_filter = negative if negative is not None else get_negative_patterns()
        self.use_pmi = use_pmi
        self.use_branching_entropy = use_branching_entropy
        self.pmi_weight = pmi_weight
        self.entropy_weight = entropy_weight
        self.short_kana_penalty = short_kana_penalty
        self.doc_freq = doc_freq

    @staticmethod
    def _is_hiragana_only(text: str) -> bool:
        """ひらがな（と長音・繰り返し記号）だけで構成されているか。"""
        return bool(text) and all(
            "\u3041" <= c <= "\u309f" or c == "\u30fc" for c in text
        )

    def _kana_fragment_penalty(self, phrase: str) -> float:
        """ひらがなだけの短い連なりへの減点量（辞書なし。文字種×長さのみ）。

        漢字・カタカナを含まない1〜3字は、『から』『では』『った』のような助詞・接続・活用語尾の
        断片であることが圧倒的に多く、決め台詞や語としては価値が低い。
        """
        if self.short_kana_penalty <= 0 or self.lang.lower().strip() != "ja":
            return 0.0
        n = len(phrase)
        if n > 3 or not self._is_hiragana_only(phrase):
            return 0.0
        return self.short_kana_penalty * (1.0 if n <= 2 else 0.5)

    def make_ngrampieces(self, sentences: List[str]) -> List[str]:
        """文章リストからN-gramフレーズを生成

        lang='ja': 文字レベルN-gram（従来動作）
        lang='en': 単語レベルN-gram（tokenizers.py 経由）
        """
        tok = self._tokenizer
        max_length = self.max_length
        if max_length == -1:
            max_length = len(sentences) // 2
        min_length = self.min_length

        phrases = []
        for a_sentence in sentences:
            a_sentence = tok.clean(a_sentence, self.removes)
            tokens = tok.tokenize(a_sentence)

            for ngram_len in range(min_length, max_length + 1):
                for i in range(len(tokens) - ngram_len + 1):
                    phr = tok.join(tokens[i:i + ngram_len])
                    if phr:
                        phrases.append(phr)
        return phrases

    def count_characters(self, phrases: List[str]) -> pd.DataFrame:
        """フレーズの出現回数をカウント"""
        cnt_ = Counter(phrases)
        seqchars, lengths, freqs = [], [], []
        for k, v in cnt_.most_common():
            if v >= self.min_count:
                seq_char = k
                seqchars.append(seq_char)
                lengths.append(self._tokenizer.unit_length(seq_char))
                freqs.append(float(v))

        df_ret = pd.DataFrame({
            self.clm_seqchar: seqchars,
            self.clm_length: lengths,
            self.clm_freq: freqs,
        })
        return df_ret

    def count_knowns(self, sentences: List[str]) -> pd.DataFrame:
        """既知語を必ずカウント"""
        def count_all(sent, target):
            """Count all non-overlapping occurrences of target substring in sentence.
            
            Args:
                sent: Sentence string to search in.
                target: Substring to count.
            
            Returns:
                Integer count of all occurrences of target in sent.
            """
            def find_all(a_str, sub):
                """Find all start positions of substring in string.
                
                Args:
                    a_str: String to search in.
                    sub: Substring to find.
                
                Returns:
                    List of starting positions of all occurrences of sub in a_str.
                """
                start = 0
                while True:
                    start = a_str.find(sub, start)
                    if start == -1:
                        return
                    yield start
                    start += len(sub)
            return len(list(find_all(sent, target)))

        dict_n = {}
        for k in self.knowns:
            dict_n[k] = 0
            for s in sentences:
                dict_n[k] += count_all(s, k)

        df = pd.DataFrame({
            self.clm_seqchar: dict_n.keys(),
            self.clm_length: [self._tokenizer.unit_length(k) for k in dict_n.keys()],
            self.clm_freq: dict_n.values()
        })
        return df

    def calculate_pmi(self, phrases_or_freq, all_text_or_counter=None, total_chars=None) -> Dict[str, float]:
        """
        PMI (Pointwise Mutual Information) を計算（最適化版 + 後方互換性）

        PMI(phrase) = log(P(phrase) / product(P(char_i)))

        高いPMI = 文字の結合度が強い (例: "機械学習")
        低いPMI = 単なる組み合わせ (例: "ていう")

        最適化: 事前計算済みの頻度データを使用し、str.count()呼び出しを排除
        - 計算量: O(n+m) （n=フレーズ数, m=テキスト長）
        - 旧版: O(n×m) （フレーズごとに全テキスト走査）

        後方互換性: 以下の2つの呼び出し形式をサポート
        1. 最適化版: calculate_pmi(phrase_freq: Dict, char_counter: Counter, total_chars: int)
        2. 旧版（互換性）: calculate_pmi(phrases: List[str], all_text: str)

        Parameters:
            phrases_or_freq: フレーズリスト（旧版）またはフレーズ→頻度の辞書（新版）
            all_text_or_counter: テキスト文字列（旧版）またはCounter（新版）
            total_chars: テキスト総文字数（新版のみ）

        Returns:
            Dict[phrase: pmi_score]
        """
        # 引数形式の判定と変換
        if isinstance(phrases_or_freq, dict) and isinstance(all_text_or_counter, Counter):
            # 新版: 最適化版（phrase_freq, char_counter, total_chars）
            phrase_freq = phrases_or_freq
            char_counter = all_text_or_counter
        elif isinstance(phrases_or_freq, (list, tuple)) and isinstance(all_text_or_counter, str):
            # 旧版互換性: リスト形式（phrases, all_text）
            # テキストから頻度情報を構築
            phrases = phrases_or_freq
            all_text = all_text_or_counter
            if not phrases or not all_text:
                return {}

            char_counter = Counter(all_text)
            total_chars = len(all_text)

            # フレーズ の出現回数を計算（完全一致のみ）
            phrase_freq = {}
            for phrase in phrases:
                phrase_freq[phrase] = all_text.count(phrase)
        else:
            return {}

        if not phrase_freq or total_chars == 0:
            return {}

        pmi_scores = {}

        for phrase, phrase_count in phrase_freq.items():
            if phrase_count == 0:
                pmi_scores[phrase] = 0.0
                continue

            # フレーズの確率
            p_phrase = phrase_count / (total_chars - len(phrase) + 1)

            # 各文字の確率の積を計算
            p_chars_product = 1.0
            for char in phrase:
                p_char = char_counter.get(char, 1) / total_chars
                p_chars_product *= p_char

            # PMI = log(P(phrase) / product(P(char)))
            if p_chars_product > 0:
                pmi = np.log(p_phrase / p_chars_product) if p_phrase > 0 else 0.0
                pmi_scores[phrase] = float(np.clip(pmi, -10, 10))  # 数値安定性のためクリップ
            else:
                pmi_scores[phrase] = 0.0

        return pmi_scores

    def calculate_branching_entropy(self, sentences: List[str], phrases: List[str]) -> Dict[str, tuple]:
        """
        分岐エントロピー (Branching Entropy) を計算

        BE = -sum(p(x) * log(p(x)))

        高いBE = 多様な文字が続く = 単語境界の可能性大
        低いBE = 特定文字しか来ない = 単語の途中

        Parameters:
            sentences: センテンスのリスト
            phrases: フレーズのリスト

        Returns:
            Dict[phrase: (left_entropy, right_entropy, boundary_score)]
        """
        # 修正(2026-11-29): `not sentences` は sentences が numpy 配列のとき
        # ValueError(真偽値が曖昧)になった。extract(list) で use_branching_entropy=True の
        # 経路で再現。長さで空判定する。
        if not phrases or len(sentences) == 0:
            return {}

        # テキストを結合（文境界には偽の隣接文字を作らないよう番兵を挟む）
        boundary = "\x00"
        all_text = boundary.join(sentences)

        entropy_scores = {}

        for phrase in phrases:
            if len(phrase) == 0:
                entropy_scores[phrase] = (0.0, 0.0, 0.0)
                continue

            # フレーズの前後の文字を収集
            left_chars = []
            right_chars = []

            for i, char in enumerate(all_text):
                if all_text[i:i+len(phrase)] == phrase:
                    # 左側の文字（文境界の番兵は除外）
                    if i > 0 and all_text[i - 1] != boundary:
                        left_chars.append(all_text[i - 1])
                    # 右側の文字（文境界の番兵は除外）
                    if i + len(phrase) < len(all_text) and all_text[i + len(phrase)] != boundary:
                        right_chars.append(all_text[i + len(phrase)])

            # 左側のエントロピーを計算
            left_entropy = 0.0
            if left_chars:
                left_counter = Counter(left_chars)
                left_total = len(left_chars)
                for count in left_counter.values():
                    p = count / left_total
                    if p > 0:
                        left_entropy -= p * np.log(p)

            # 右側のエントロピーを計算
            right_entropy = 0.0
            if right_chars:
                right_counter = Counter(right_chars)
                right_total = len(right_chars)
                for count in right_counter.values():
                    p = count / right_total
                    if p > 0:
                        right_entropy -= p * np.log(p)

            # 境界スコア = min(left_entropy, right_entropy)
            # エントロピーが高いほど、異なる文字が続く = 単語境界
            # スコアを0-1の範囲に正規化（最大エントロピーは log(26) ≈ 3.26）
            max_entropy = np.log(256)  # 最大256個の異なる文字
            boundary_score = (min(left_entropy, right_entropy) if (left_entropy > 0 or right_entropy > 0) else 0.0) / max_entropy
            boundary_score = np.clip(boundary_score, 0.0, 1.0)

            entropy_scores[phrase] = (
                float(left_entropy),
                float(right_entropy),
                float(boundary_score)
            )

        return entropy_scores

    def hold_higherrank(self, df: pd.DataFrame) -> pd.DataFrame:
        """情報量でソートして包含関係にある下位フレーズを除外"""
        # 基本スコアを計算
        base_score = self.weight_freq * np.log(1 + df[self.clm_freq].astype(float)) \
              + self.weight_len * np.log(df[self.clm_length].astype(float))

        # PMIを適用
        if self.use_pmi and "pmi" in df.columns:
            base_score = base_score * (1 + self.pmi_weight * df["pmi"])

        # 分岐エントロピーを適用
        if self.use_branching_entropy and "boundary_score" in df.columns:
            base_score = base_score * (1 + self.entropy_weight * df["boundary_score"])

        if self.short_kana_penalty > 0:
            base_score = base_score - df[self.clm_seqchar].astype(str).map(self._kana_fragment_penalty)

        df[self.clm_sc] = base_score

        df[self.clm_knowns] = df[self.clm_seqchar].astype(str).apply(lambda x: x in self.knowns)
        df = df.sort_values(by=[self.clm_knowns, self.clm_sc], ascending=False).reset_index()

        # ソート上位との重複のフラグを立て除外
        if len(df):
            df = df.loc[~np.array(self._contained_in_earlier(df[self.clm_seqchar].tolist()))]
        return df

    @staticmethod
    def _contained_in_earlier(phrases: List[str]) -> List[bool]:
        """各フレーズが、自分より前にあるどれかのフレーズに含まれているか

        総当たりだと候補数の2乗の時間がかかる。前のフレーズの
        部分文字列のうち、候補に実在するものだけを覚えておき、1回の参照で判定する。
        """
        candidates = set(phrases)
        lengths = sorted({len(p) for p in candidates})
        covered = set()
        flags = []
        for phrase in phrases:
            if phrase in covered:
                # 含んでいる側の部分文字列は登録済みなので、ここでは足さない
                flags.append(True)
                continue
            flags.append(False)
            for n in lengths:
                if n > len(phrase):
                    break
                for start in range(len(phrase) - n + 1):
                    piece = phrase[start:start + n]
                    if piece in candidates:
                        covered.add(piece)
        return flags

    def exclude_unnecessary(self, df):
        """不要文字列を含むシーケンスを除外"""
        mask_unnec = np.array([False] * len(df))
        for unnec in self.unnecessary:
            mask_unnec = mask_unnec | df[self.clm_seqchar].str.contains(unnec)
        df = df[~mask_unnec]
        return df

    def doubt_periodic_letter(self, str_scan, len_period=2):
        """周期的な語（繰り返しパターン）を検出"""
        if len(str_scan) <= 2:
            return 0
        if len(str_scan) == 3:
            if (str_scan[0] == str_scan[1]) & (str_scan[0] == str_scan[2]):
                return True
            else:
                return False

        doubt = str_scan[0:len_period]
        ret = True
        step = len(doubt)
        for i in range(0, len(str_scan), step):
            if i + 1 == len(str_scan):
                break
            ret = ret & (doubt in str_scan[i: i+step])
        return ret

    def select_patterns(self, sr, dict_patterns):
        """複数パターンとの一致を判定"""
        df_ret = pd.DataFrame()
        for key_ptn in dict_patterns:
            sr_ret = self.select_pattern(sr, dict_patterns[key_ptn], key_ptn)
            df_ret = pd.concat([df_ret, sr_ret], axis=1)
        return df_ret

    def select_pattern(self, sr, pattern, colname):
        """正規表現パターンへの完全一致判定"""
        def equal_search(s):
            """Check if string exactly matches the entire regex pattern match.
            
            Args:
                s: String to test against pattern.
            
            Returns:
                Boolean indicating if s equals the pattern match span.
            """
            res = re.search(pattern, s)
            if res:
                st, ed = res.span()[0], res.span()[1]
                return bool(s == s[st: ed])
            return False
        ret = sr.astype(str).apply(equal_search)
        ret.name = colname
        return ret

    def contains_patterns(self, sr, dict_patterns):
        """複数パターンの包含判定"""
        df_ret = pd.DataFrame()
        for pname in dict_patterns:
            sr_ret = self.contains_pattern(sr, dict_patterns[pname], pname)
            df_ret = pd.concat([df_ret, sr_ret], axis=1)
        return df_ret

    def contains_pattern(self, sr, pattern, colname="contains"):
        """正規表現パターンに一致するものを含む場合にTrue"""
        def equal_search(s):
            """Extract the substring matching the regex pattern.
            
            Args:
                s: String to search in.
            
            Returns:
                The matched substring if pattern matches, None otherwise.
            """
            res = re.search(pattern, s)
            if res:
                st, ed = res.span()[0], res.span()[1]
                return s[st: ed]
            return None
        ret = sr.astype(str).apply(equal_search)
        ret.name = colname
        return ret

    def select_phrase(self, df: pd.DataFrame) -> pd.DataFrame:
        """ポジティブ・ネガティブフィルターを適用してフレーズを選定"""
        df = df.reset_index(drop=True)
        sr = df[self.clm_seqchar]

        # 正規表現との全一致（ポジティブフィルター）
        df_match = self.select_patterns(sr, self.positive_filter)
        df = pd.concat([df, df_match], axis=1)

        clm_ptn = "match_ptn"
        f_posi = pd.Series(np.array([False] * len(sr)), name="Select")
        for c in df_match.columns:
            f_match = df.loc[:, c] == True
            df.loc[f_match, clm_ptn] = c
            f_posi = f_posi | f_match

        # 正規表現との全一致（ネガティブフィルター）
        df_nega = self.select_patterns(sr, self.negative_filter)
        df = pd.concat([df, df_nega], axis=1)

        clm_nptn = "negative_ptn"
        f_nega = pd.Series(np.array([False] * len(sr)), name="Remove")
        for c in df_nega.columns:
            f_match = df.loc[:, c]
            f_nega = f_nega | f_match
            df.loc[f_match, clm_nptn] = c

        # 長さフィルター
        f_len = df[self.clm_length] <= self.max_length

        # 周期性フィルター
        f_periodic = df[self.clm_periodic] = df[self.clm_seqchar].map(self.doubt_periodic_letter)

        return df.loc[f_posi & f_len & ~f_nega & ~f_periodic, :]

    def find_uniques(self, sentences):
        """センテンスからユニークなフレーズを抽出"""
        many_ngrams = self.make_ngrampieces(sentences)
        df_count = self.count_characters(many_ngrams)
        df_knowns = self.count_knowns(sentences)
        df_concat = pd.concat([df_knowns, df_count])

        if not len(df_concat):
            return df_concat

        # PMI計算を追加（最適化版）
        if self.use_pmi:
            all_text = "".join(sentences)
            # 頻度データを事前準備（str.count()の呼び出しを排除）
            phrase_freq = dict(zip(df_concat[self.clm_seqchar], df_concat[self.clm_freq]))
            char_counter = Counter(all_text)
            total_chars = len(all_text)
            # 最適化されたメソッドを呼び出し
            pmi_scores = self.calculate_pmi(phrase_freq, char_counter, total_chars)
            df_concat["pmi"] = df_concat[self.clm_seqchar].map(pmi_scores).fillna(0.0)

        # 分岐エントロピー計算を追加
        if self.use_branching_entropy:
            entropy_scores = self.calculate_branching_entropy(sentences, df_concat[self.clm_seqchar].tolist())
            df_concat[["left_entropy", "right_entropy", "boundary_score"]] = pd.DataFrame(
                [entropy_scores.get(phrase, (0.0, 0.0, 0.0)) for phrase in df_concat[self.clm_seqchar]],
                index=df_concat.index
            )

        df_sorted = self.hold_higherrank(df_concat)
        df_sorted = self.exclude_unnecessary(df_sorted)
        df_sorted.drop(columns="index", inplace=True)

        if self.selection > 0:
            return self.select_phrase(df_sorted)

        return df_sorted

    def gen_sentences(self, sent_array):
        """テキストを小分けに処理"""
        sentences = []
        for multiple_sentence in sent_array:
            # センテンスの区切り文字を統一
            for delim in ["\r", "。", "．"]:
                multiple_sentence = multiple_sentence.replace(delim, "\n")

            for a_sentence in multiple_sentence.split("\n"):
                if len(a_sentence):
                    sentences.append(a_sentence)
                if len(sentences) >= self.size_sentence:
                    yield np.array(sentences)
                    sentences = []
        yield sentences

    def remove_similar(self, df_tmp: pd.DataFrame) -> pd.DataFrame:
        """類似度を計算して独自性のあるフレーズのみを残す"""
        phrases = df_tmp[self.clm_seqchar].tolist()

        def get_originality(i):
            """Calculate maximum similarity of phrase at index i with earlier phrases.
            
            Args:
                i: Index of the phrase in df_tmp to analyze.
            
            Returns:
                Float value representing maximum similarity with preceding phrases.
            """
            phrase = phrases[i]
            length = len(phrase)
            max_similarity = 0.0
            for phrase_above in phrases[:i]:
                # 類似度は「短い方の長さ / 長い方の長さ」を超えないので、届かない組は比べない
                other = len(phrase_above)
                if min(length, other) <= max_similarity * max(length, other):
                    continue
                sim = self.similarity(phrase, phrase_above)
                max_similarity = max(sim, max_similarity)
            return 1 - max_similarity

        df_tmp[self.clm_originality] = df_tmp.index.map(get_originality)
        mask_similar = df_tmp[self.clm_originality] > self.threshold_originality
        return df_tmp[mask_similar]

    def similarity(self, seq_x: str, seq_y: str) -> float:
        """
        レーベンシュタイン距離から類似性を計算

        Note: This method delegates to SimilarityAnalyzer for optimized computation
        """
        analyzer = _get_similarity_analyzer()
        return analyzer.similarity_levenshtein(seq_x, seq_y)

    def levenshtein(self, seq_x: str, seq_y: str) -> float:
        """
        レーベンシュタイン距離を計算

        HAS_LEVENSHTEIN フラグに基づいて最適化バージョンを使用
        """
        if HAS_LEVENSHTEIN:
            # python-Levenshteinライブラリを使用（高速）
            return float(Levenshtein.distance(seq_x, seq_y))
        else:
            # フォールバック：純Python実装
            analyzer = _get_similarity_analyzer()
            # 類似度から距離を計算
            similarity = analyzer.similarity_levenshtein(seq_x, seq_y)
            seq_length = (len(seq_x) + len(seq_y)) / 2
            return (1 - similarity) * seq_length

    def get_dfphrase(self, sentences: List[str]) -> pd.DataFrame:
        """Extract phrases from texts and return a DataFrame."""
        if sentences is None or len(sentences) == 0:
            raise ValueError("入力テキストが空です")

        sentences = np.array(sentences).reshape(-1,)

        if self.verbose >= 1:
            logger.info(f"テキスト処理: {len(sentences)}行を読み込みました")

        # N-gramベースのフレーズ抽出
        df_tmp = pd.DataFrame()
        for sentences_batch in self.gen_sentences(sentences):
            if len(sentences_batch) > 0:
                df_unique = self.find_uniques(sentences_batch)
                df_tmp = pd.concat([df_tmp, df_unique], ignore_index=True)

        if len(df_tmp) == 0:
            if self.verbose >= 1:
                logger.warning(
                    f"フレーズが見つかりませんでした。min_count={self.min_count}を下げてください"
                )
            return pd.DataFrame()

        # 類似フレーズの除去
        if self.threshold_originality > 0:
            df_tmp = self.remove_similar(df_tmp)

        if self.doc_freq and len(df_tmp):
            df_tmp = self._add_doc_freq(df_tmp, sentences)

        if self.verbose >= 1:
            logger.info(f"抽出完了: {len(df_tmp)}個のフレーズを検出しました")

        return df_tmp

    def _add_doc_freq(self, df: pd.DataFrame, documents) -> pd.DataFrame:
        """各フレーズを含む入力要素（文書）の数を docfreq 列に足す。"""
        if self.lang.lower().strip() != "ja":
            return df
        tok = self._tokenizer
        doc_sentences = []
        for doc in documents:
            text = str(doc)
            for delim in ["\r", "。", "．"]:
                text = text.replace(delim, "\n")
            doc_sentences.append([tok.clean(x, self.removes) for x in text.split("\n") if x])
        counts = []
        for phrase in df[self.clm_seqchar].astype(str):
            counts.append(sum(1 for sents in doc_sentences if any(phrase in x for x in sents)))
        df = df.copy()
        df["docfreq"] = counts
        return df

    def count_phrases(self, sentences: List[str]) -> Counter:
        """Count phrases from sentences without applying min_count."""
        tag_counter = Counter()

        for text in tqdm(sentences, desc="Extracting tags", unit="text", leave=False):
            text_str = str(text).strip()
            if not text_str:
                continue

            for part in text_str.split("BREAK"):
                for tag in part.split(","):
                    tag = tag.strip()
                    if not tag or len(tag) < self.min_length:
                        continue

                    while tag and tag[0] in "[({":
                        close_idx = tag.find("]}")
                        if close_idx >= 0:
                            tag = tag[close_idx + 1:]
                        else:
                            tag = tag[1:]

                    if ":" in tag:
                        tag = tag.split(":")[0]

                    tag = tag.strip()
                    if tag and len(tag) >= self.min_length:
                        tag_counter[tag] += 1

        return tag_counter

    def df_from_counts(self, tag_counter: Dict[str, int]) -> pd.DataFrame:
        """Build a phrase DataFrame from counts, applying min_count."""
        filtered_tags = {
            tag: count
            for tag, count in tag_counter.items()
            if count >= self.min_count
        }

        if not filtered_tags:
            return pd.DataFrame()

        df = pd.DataFrame(
            [
                {
                    "phrase": tag,
                    "freq": int(count),
                    "score": int(count),
                }
                for tag, count in sorted(filtered_tags.items(), key=lambda x: x[1], reverse=True)
            ]
        )
        df["seqchar"] = df["phrase"]
        df["length"] = df["phrase"].astype(str).map(len)
        return df


    @classmethod
    def infer_preset_name(cls, texts: List[str]) -> str:
        """Infer a preset name from simple text statistics."""
        cleaned = [str(t).strip() for t in texts if str(t).strip()]
        if not cleaned:
            return "default"

        lengths = [len(t) for t in cleaned]
        avg_len = sum(lengths) / len(lengths)
        short_rate = sum(l <= 30 for l in lengths) / len(lengths)
        long_rate = sum(l >= 120 for l in lengths) / len(lengths)

        total_chars = sum(lengths)
        if total_chars == 0:
            return "default"

        digits = sum(ch.isdigit() for t in cleaned for ch in t)
        ascii_letters = sum(ch.isascii() and ch.isalpha() for t in cleaned for ch in t)
        symbols = sum(ch in "#@/" for t in cleaned for ch in t)

        digit_ratio = digits / total_chars
        ascii_ratio = ascii_letters / total_chars
        symbol_ratio = symbols / total_chars

        if avg_len <= 35 or short_rate >= 0.55 or symbol_ratio >= 0.02:
            return "sns"
        if avg_len >= 140 or long_rate >= 0.30:
            return "novel"
        if digit_ratio >= 0.08 or ascii_ratio >= 0.25:
            return "report"
        if avg_len >= 60:
            return "news"
        return "default"


    @classmethod
    def preset(cls, preset_name: str, **kwargs):
        """
        プリセットパラメータでPhraseExtracterを初期化

        Optunaによる最適化実験で得られたエビデンスベースのパラメータを使用します。

        Parameters:
            preset_name (str): プリセット名 ('sns', 'news', 'default')
            **kwargs: プリセットを上書きする追加パラメータ

        Returns:
            PhraseExtracter: プリセットで初期化されたインスタンス

        使用例:
            >>> # SNS向けプリセットを使用
            >>> extractor = PhraseExtracter.preset('sns')
            >>> df = extractor.extract("tweets.txt")

            >>> # ニュース向けプリセットを使用
            >>> extractor = PhraseExtracter.preset('news')
            >>>
            >>> # プリセットを一部上書き
            >>> extractor = PhraseExtracter.preset('sns', min_count=10)

        利用可能なプリセット:
            - 'sns': SNS/Twitter向け（短文、頻出フレーズ）
            - 'news': ニュース/記事向け（やや長文、専門用語）
            - 'default': デフォルト設定（汎用的なバランス型）
        """
        if preset_name not in PRESETS:
            available = ', '.join(PRESETS.keys())
            raise ValueError(
                f"Unknown preset: '{preset_name}'. "
                f"Available presets: {available}"
            )

        preset_params = PRESETS[preset_name].copy()
        preset_params.pop('description', None)  # description は除外
        preset_params.update(kwargs)  # ユーザー指定で上書き

        logger.info(f"Using preset: '{preset_name}' - {PRESETS[preset_name]['description']}")

        return cls(**preset_params)

    @classmethod
    def list_presets(cls) -> None:
        """
        利用可能なプリセット一覧を表示

        使用例:
            >>> PhraseExtracter.list_presets()
        """
        print("利用可能なプリセット:")
        print("=" * 70)
        for name, config in PRESETS.items():
            print(f"\n[{name}]")
            print(f"  {config['description']}")
            print(f"  パラメータ:")
            for key, value in config.items():
                if key != 'description':
                    print(f"    {key}: {value}")
        print("\n" + "=" * 70)
        print("\n使用方法:")
        print("  extractor = PhraseExtracter.preset('sns')")
        print("  df = extractor.extract('input.txt')")

    @classmethod
    def demo(cls, **kwargs) -> pd.DataFrame:
        """
        デモ用サンプルデータでフレーズ抽出を試す

        Parameters:
            **kwargs: PhraseExtracterのコンストラクタ引数

        Returns:
            pandas.DataFrame: 抽出されたフレーズ

        使用例:
            >>> df = PhraseExtracter.demo()
            >>> print(df)
            >>> # カスタムパラメータで試す
            >>> df = PhraseExtracter.demo(min_count=3, max_length=20)
        """
        sample_texts = [
            "フォローありがとうございます。よろしくお願いします。",
            "フォローしてください。お願いします。",
            "プレゼントキャンペーン開催中です。応募してください。",
            "プレゼントキャンペーンに応募しました。",
            "よろしくお願いします。フォローありがとうございます。",
            "キャンペーン開催中です。ぜひ応募してください。",
            "応募してください。プレゼントがもらえます。",
            "ありがとうございます。よろしくお願いします。",
            "開催中です。プレゼントキャンペーンです。",
            "フォローお願いします。よろしくお願いします。",
        ]

        logger.info("デモモードで実行中...")
        logger.info(f"サンプルテキスト: {len(sample_texts)}件")

        # デモ用にデフォルト設定を調整（ユーザー指定があればそちらを優先）
        demo_defaults = {
            'min_count': 2,  # サンプルデータが少ないので低めに設定
            'min_length': 3,
            'verbose': 0,
        }
        demo_defaults.update(kwargs)

        extractor = cls(**demo_defaults)
        return extractor.get_dfphrase(sample_texts)

    @classmethod
    def from_file(cls, filepath: str, column: str = None, encoding: str = 'auto', **kwargs) -> pd.DataFrame:
        """
        ファイルから直接フレーズを抽出

        Parameters:
            filepath (str): 入力ファイルパス (.txt, .csv, .tsv)
            column (str): CSV/TSVの場合の列名
            encoding (str): 文字エンコーディング ('auto'で自動検出、デフォルト: 'auto')
            **kwargs: PhraseExtracterのコンストラクタ引数

        Returns:
            pandas.DataFrame: 抽出されたフレーズ

        使用例:
            >>> df = PhraseExtracter.from_file("input.txt")
            >>> df = PhraseExtracter.from_file("data.csv", column="text", min_count=10)
            >>> # エンコーディングを明示指定
            >>> df = PhraseExtracter.from_file("shift_jis.txt", encoding="shift_jis")
        """
        from .utils import read_file

        sentences = read_file(filepath, column, encoding)
        extractor = cls(**kwargs)
        return extractor.get_dfphrase(sentences)

    @classmethod
    def from_files(cls, filepaths: List[str], column: str = None, encoding: str = 'auto', **kwargs) -> pd.DataFrame:
        """
        複数のファイルから直接フレーズを抽出

        Parameters:
            filepaths (list): 入力ファイルパスのリスト
            column (str): CSV/TSVの場合の列名
            encoding (str): 文字エンコーディング ('auto'で自動検出、デフォルト: 'auto')
            **kwargs: PhraseExtracterのコンストラクタ引数

        Returns:
            pandas.DataFrame: 抽出されたフレーズ

        使用例:
            >>> df = PhraseExtracter.from_files(["file1.txt", "file2.txt"])
        """
        from .utils import read_files

        sentences = read_files(filepaths, column, encoding)
        extractor = cls(**kwargs)
        return extractor.get_dfphrase(sentences)

    @classmethod
    def from_formatted_file(
        cls,
        filepath: str,
        format: str = 'auto',
        encoding: str = 'auto',
        **kwargs
    ) -> tuple:
        """
        複数フォーマット（JSON、CSV等）に対応したファイル読み込み

        Parameters:
            filepath (str): ファイルパス
            format (str): ファイル形式 ('auto', 'json', 'jsonl', 'csv', 'tsv', 'text')
            encoding (str): 文字エンコーディング
            **kwargs: フォーマッター固有のオプション

        Returns:
            tuple: (フレーズDataFrame, メタデータ辞書)

        使用例:
            >>> df, metadata = PhraseExtracter.from_formatted_file("data.json")
            >>> df, metadata = PhraseExtracter.from_formatted_file("data.csv", column="text_column")
        """
        from .formatters import UniversalFormatter
        import inspect

        # PhraseExtracterの初期化引数を取得
        valid_params = inspect.signature(cls.__init__).parameters.keys()

        # kwargsを分離：フォーマッター用とPhraseExtracter用
        formatter_kwargs = {}
        extractor_kwargs = {}

        for key, value in kwargs.items():
            if key in valid_params:
                extractor_kwargs[key] = value
            else:
                formatter_kwargs[key] = value

        # UniversalFormatterを使用してテキスト + メタデータを抽出
        texts, metadata = UniversalFormatter.extract(
            filepath,
            format_hint=format,
            encoding=encoding,
            **formatter_kwargs
        )

        # フレーズを抽出
        if texts:
            extractor = cls(**extractor_kwargs)
            df = extractor.get_dfphrase(texts)
        else:
            # テキストがない場合は空のDataFrameを返す
            df = pd.DataFrame(columns=['phrase', 'freq', 'score'])

        return df, metadata

    @classmethod
    def from_formatted_files(
        cls,
        filepaths: List[str],
        format: str = 'auto',
        encoding: str = 'auto',
        **kwargs
    ) -> tuple:
        """
        複数の異なるフォーマットのファイルから統一的にフレーズを抽出

        Parameters:
            filepaths (list): ファイルパスのリスト
            format (str): ファイル形式 ('auto'で各ファイルを自動判定)
            encoding (str): 文字エンコーディング
            **kwargs: フォーマッター固有のオプション

        Returns:
            tuple: (統合フレーズDataFrame, ファイル別メタデータ辞書)

        使用例:
            >>> df, metadatas = PhraseExtracter.from_formatted_files(
            ...     ["data1.json", "data2.csv", "data3.txt"],
            ...     format='auto'
            ... )
        """
        from .formatters import UniversalFormatter
        import inspect

        # PhraseExtracterの初期化引数を取得
        valid_params = inspect.signature(cls.__init__).parameters.keys()

        # kwargsを分離：フォーマッター用とPhraseExtracter用
        formatter_kwargs = {}
        extractor_kwargs = {}

        for key, value in kwargs.items():
            if key in valid_params:
                extractor_kwargs[key] = value
            else:
                formatter_kwargs[key] = value

        all_texts = []
        all_metadata = {}

        for filepath in tqdm(filepaths, desc="Reading formatted files", unit="file"):
            texts, metadata = UniversalFormatter.extract(
                filepath,
                format_hint=format,
                encoding=encoding,
                **formatter_kwargs
            )
            all_texts.extend(texts)
            all_metadata[filepath] = metadata

        # 全テキストからフレーズを抽出
        if all_texts:
            extractor = cls(**extractor_kwargs)
            df = extractor.get_dfphrase(all_texts)
        else:
            df = pd.DataFrame(columns=['phrase', 'freq', 'score'])

        return df, all_metadata

    def extract_with_metadata(
        self,
        input_data: Union[str, List[str]],
        column: str = None,
        encoding: str = 'auto',
        **kwargs
    ) -> tuple:
        """
        フレーズ抽出 + 入力ファイルのメタデータを返す

        Parameters:
            input_data (str or List[str]): ファイルパスまたはテキストリスト
            column (str): CSV/TSVの列名
            encoding (str): 文字エンコーディング
            **kwargs: フォーマッター固有のオプション

        Returns:
            tuple: (フレーズDataFrame, メタデータ辞書)

        使用例:
            >>> df, metadata = extractor.extract_with_metadata("data.json")
            >>> print(metadata)  # {'format': 'json', 'encoding': 'utf-8', ...}
        """
        from pathlib import Path
        from .formatters import UniversalFormatter

        metadata = {}

        # ファイルパスの場合
        if isinstance(input_data, str) and Path(input_data).exists():
            texts, metadata = UniversalFormatter.extract(
                input_data,
                format_hint=None,
                encoding=encoding,
                **kwargs
            )
        else:
            # テキストリストの場合
            texts = input_data if isinstance(input_data, list) else [input_data]
            metadata = {
                'format': 'list',
                'encoding': 'unicode',
                'num_items': len(texts)
            }

        # フレーズを抽出
        df = self.get_dfphrase(texts)

        return df, metadata

    def _split_text_to_sentences(self, text: str) -> List[str]:
        """プレーンテキストを文に分割する（lang に応じた区切り文字を使用）

        lang='ja': 。！？改行で区切る
        lang='en': .!?改行で区切る（英語の文末記号は全角の。！？と異なるため）
        """
        import re
        pattern = r'[.!?\n]+' if self.lang in ("en", "eng", "english") else r'[。！？\n]+'
        sentences = [s.strip() for s in re.split(pattern, text) if s.strip()]
        return sentences if sentences else [text]

    def extract(self, input_data: Union[str, List[str]], column: str = None,
                encoding: str = 'auto', auto_tune: bool = False,
                tune_trials: int = 15) -> pd.DataFrame:
        """
        ファイルパスまたは文字列リストからフレーズを抽出

        Parameters:
            input_data (str or List[str]): 入力ファイルパスまたはテキストのリスト
            column (str): CSV/TSVの場合の列名（input_dataがファイルパスの場合のみ有効）
            encoding (str): 文字エンコーディング ('auto'で自動検出、デフォルト: 'auto')
            auto_tune (bool): Trueならテキストに合わせてパラメータを自動最適化してから抽出
            tune_trials (int): auto_tune時のOptuna試行回数（デフォルト15）

        Returns:
            pandas.DataFrame: 抽出されたフレーズ

        使用例:
            >>> extractor = PhraseExtracter(min_count=10)
            >>> # ファイルから抽出
            >>> df = extractor.extract("input.txt")
            >>> # 文字列リストから直接抽出
            >>> texts = ["テキスト1", "テキスト2", "テキスト3"]
            >>> df = extractor.extract(texts)
            >>> # テキストに合わせて自動チューニング
            >>> df = extractor.extract(texts, auto_tune=True)
        """
        from .utils import read_file
        from pathlib import Path

        # 入力がファイルパスか文字列リストかを判定
        if isinstance(input_data, str):
            # ファイルが存在すればファイルとして読む
            # 存在しなければテキストとして扱う（文で分割）
            if Path(input_data).is_file():
                sentences = read_file(input_data, column, encoding)
            else:
                sentences = self._split_text_to_sentences(input_data)
                if self.verbose:
                    logger.info(f"テキストを{len(sentences)}文に分割しました")
        elif isinstance(input_data, (list, tuple, pd.Series)):
            # 文字列リストとして扱う
            sentences = input_data
        else:
            raise TypeError(
                f"input_dataは文字列（ファイルパス）またはリスト/タプルである必要があります。"
                f"実際の型: {type(input_data)}"
            )

        if auto_tune:
            self.tune(sentences, n_trials=tune_trials)

        return self.get_dfphrase(sentences)

    # ------------------------------------------------------------------ #
    #  パラメータ最適化 API
    # ------------------------------------------------------------------ #

    def tune(self, texts: Union[str, List[str]], n_trials: int = 30,
             verbose: Optional[int] = None) -> 'PhraseExtracter':
        """渡されたテキストに合わせてパラメータを自動最適化する。

        Optunaがあればベイズ最適化、なければヒューリスティック推定。
        最適化後、このインスタンスのパラメータが更新される。

        Args:
            texts: チューニングに使うテキスト（文字列 or リスト）
            n_trials: Optuna試行回数（デフォルト30）
            verbose: 進捗表示（None=self.verbose を使用）

        Returns:
            self（チェーン呼び出し用）

        使用例:
            >>> pe = PhraseExtractor()
            >>> pe.tune(my_texts).extract(my_texts)
            >>> pe.show_params()
        """
        if isinstance(texts, str):
            texts = self._split_text_to_sentences(texts)

        if verbose is None:
            verbose = self.verbose

        try:
            best = self._tune_optuna(texts, n_trials, verbose)
        except ImportError:
            best = self._tune_heuristic(texts, verbose)

        # パラメータを更新
        for k, v in best.items():
            if hasattr(self, k):
                setattr(self, k, v)

        if not hasattr(self, '_tune_history'):
            self._tune_history = []
        self._tune_history.append({
            'corpus_size': len(texts),
            'n_trials': n_trials,
            'params': self.params,
        })

        return self

    @property
    def params(self) -> Dict[str, Any]:
        """現在のパラメータを dict で返す。"""
        d = {
            'min_count':             self.min_count,
            'max_length':            self.max_length,
            'min_length':            self.min_length,
            'threshold_originality': self.threshold_originality,
            'weight_freq':           self.weight_freq,
            'weight_len':            self.weight_len,
            'use_pmi':               self.use_pmi,
            'use_branching_entropy': self.use_branching_entropy,
            'pmi_weight': self.pmi_weight,
            'entropy_weight': self.entropy_weight,
        }
        if self.lang != 'ja':
            d['lang'] = self.lang
        return d

    def show_params(self):
        """現在のパラメータを表示する（コピペ用コード付き）。"""
        p = self.params
        tuned = hasattr(self, '_tune_history') and len(self._tune_history) > 0
        print("=" * 55)
        print("  PhraseExtractor — 現在のパラメータ")
        print("=" * 55)
        if tuned:
            h = self._tune_history[-1]
            print(f"  チューニング済み ({h['corpus_size']}テキスト, {h['n_trials']}試行)")
        else:
            print("  未チューニング（デフォルト or プリセット）")
        print()
        for k, v in p.items():
            if isinstance(v, float):
                print(f"    {k:30s} = {v:.4f}")
            else:
                print(f"    {k:30s} = {v}")
        print()
        # コピペ用
        parts = []
        for k, v in p.items():
            if k in ('use_pmi', 'use_branching_entropy') and not v:
                continue
            parts.append(f"{k}={v:.4f}" if isinstance(v, float) else f"{k}={v!r}")
        print(f"  コピペ用:")
        print(f"    PhraseExtractor({', '.join(parts)})")
        if tuned:
            print()
            print("  保存: pe.save_params('params.json')")
            print("  復元: pe = PhraseExtractor.load_params('params.json')")
        print("=" * 55)

    def save_params(self, path: str):
        """パラメータをJSONファイルに保存する。

        Args:
            path: 保存先ファイルパス

        使用例:
            >>> pe = PhraseExtractor()
            >>> pe.tune(texts)
            >>> pe.save_params("my_params.json")
        """
        import json
        from .utils import atomic_write_text
        data = {
            'params': self.params,
            'tune_history': getattr(self, '_tune_history', []),
        }
        atomic_write_text(path, json.dumps(data, indent=2, ensure_ascii=False))
        if self.verbose:
            print(f"💾 パラメータを保存: {path}")

    @classmethod
    def load_params(cls, path: str) -> 'PhraseExtracter':
        """JSONファイルからパラメータを復元して新インスタンスを作る。

        Args:
            path: JSONファイルパス

        Returns:
            復元された PhraseExtracter

        使用例:
            >>> pe = PhraseExtractor.load_params("my_params.json")
            >>> df = pe.extract(texts)
        """
        import json
        with open(path, 'r', encoding='utf-8') as f:
            data = json.load(f)
        params = data['params']
        # extract 用のパラメータのみ渡す（use_pmi等も含む）
        init_params = {k: v for k, v in params.items()
                       if k in ('min_count', 'max_length', 'min_length',
                                'weight_freq', 'weight_len',
                                'threshold_originality', 'use_pmi',
                                'use_branching_entropy', 'pmi_weight',
                                'entropy_weight', 'lang')}
        instance = cls(**init_params)
        instance._tune_history = data.get('tune_history', [])
        print(f"📂 パラメータを復元: {path}")
        return instance

    def _tune_optuna(self, texts, n_trials, verbose):
        """Optunaによるベイズ最適化（全パラメータ対象）。"""
        import optuna
        if verbose == 0:
            optuna.logging.set_verbosity(optuna.logging.WARNING)

        total_chars = sum(len(t) for t in texts)
        # min_count 上限: 5000文字ごとに+1、上限15
        min_count_max = max(3, min(15, total_chars // 5000))
        # 日本語判定: ひらがな・カタカナ・漢字が10%超なら ja
        sample = ''.join(texts[:100])
        ja_ratio = sum(1 for c in sample if '぀' <= c <= '鿿') / max(len(sample), 1)
        is_ja = (ja_ratio > 0.1) or (self.lang == 'ja')

        def objective(trial):
            """Objective function for Optuna hyperparameter optimization trial.

            Args:
                trial: Optuna trial object for suggesting parameters.

            Returns:
                Float score to optimize (minimize or maximize depending on study direction).
            """
            # 抽出閾値: 範囲を絞って ranking パラメータが見えるようにする
            min_count = trial.suggest_int(  'min_count',             2, min_count_max)
            max_length = trial.suggest_int( 'max_length',            6, 16)   # 実用範囲に限定
            min_length = trial.suggest_int( 'min_length',            3,  4)   # 3か4の2択
            threshold  = trial.suggest_float('threshold_originality', 0.3, 0.8)

            # ranking パラメータ
            weight_freq = trial.suggest_float('weight_freq', 0.5, 3.0)
            weight_len  = trial.suggest_float('weight_len',  0.5, 3.0)

            # PMI: 日本語（文字N-gram）で効く。英語（単語N-gram）は固定
            use_pmi = trial.suggest_categorical('use_pmi', [True, False]) if is_ja else False
            pmi_weight = trial.suggest_float('pmi_weight', 0.1, 5.0, log=True) if use_pmi else 1.0

            use_entropy = trial.suggest_categorical('use_branching_entropy', [True, False])
            entropy_weight = trial.suggest_float('entropy_weight', 0.1, 5.0, log=True) if use_entropy else 1.0

            params = dict(
                min_count=min_count, max_length=max_length, min_length=min_length,
                threshold_originality=threshold,
                weight_freq=weight_freq, weight_len=weight_len,
                use_pmi=use_pmi, pmi_weight=pmi_weight,
                use_branching_entropy=use_entropy, entropy_weight=entropy_weight,
                verbose=0,
            )
            try:
                df = PhraseExtracter(**params).get_dfphrase(texts)
                if df.empty or len(df) < 2:
                    return 0.0
                quality = float((df['freq'] * df['length'] * df['originality']).mean())
                return quality * min(len(df), 20) / 20.0
            except Exception:
                return 0.0

        study = optuna.create_study(
            direction='maximize',
            sampler=optuna.samplers.TPESampler(seed=42),
        )
        study.optimize(objective, n_trials=n_trials, show_progress_bar=(verbose >= 1))

        if verbose >= 1:
            print(f"✅ Optuna最適化完了 ({n_trials}試行, スコア={study.best_value:.4f})")

        best = dict(study.best_params)
        if not best.get('use_pmi', False):
            best['pmi_weight'] = 1.0
        if not best.get('use_branching_entropy', False):
            best['entropy_weight'] = 1.0
        return best

    def _tune_heuristic(self, texts, verbose):
        """Optunaなしのヒューリスティック推定。"""
        from .parameter_optimizer import ParameterOptimizer
        optimizer = ParameterOptimizer()
        rec = optimizer.recommend_parameters(texts)
        best = {
            'min_count': rec.min_count,
            'max_length': rec.max_length,
            'min_length': rec.min_length,
        }
        if verbose >= 1:
            print(f"✅ ヒューリスティック推定完了 (Optunaなし)")
        return best

    def export_csv(self, df, filepath: str, encoding: str = 'utf-8-sig'):
        """
        結果をCSVファイルに出力

        Parameters:
            df (pandas.DataFrame): 出力するDataFrame
            filepath (str): 出力先ファイルパス
            encoding (str): 文字エンコーディング（デフォルトはBOM付きUTF-8）

        使用例:
            >>> extractor = PhraseExtracter()
            >>> df = extractor.extract("input.txt")
            >>> extractor.export_csv(df, "output.csv")
        """
        from .utils import export_to_csv, ensure_directory

        ensure_directory(filepath)
        export_to_csv(df, filepath, encoding)

    def export_json(self, df, filepath: str, encoding: str = 'utf-8'):
        """
        結果をJSONファイルに出力

        Parameters:
            df (pandas.DataFrame): 出力するDataFrame
            filepath (str): 出力先ファイルパス
            encoding (str): 文字エンコーディング

        使用例:
            >>> extractor = PhraseExtracter()
            >>> df = extractor.extract("input.txt")
            >>> extractor.export_json(df, "output.json")
        """
        from .utils import export_to_json, ensure_directory

        ensure_directory(filepath)
        export_to_json(df, filepath, encoding)

    def export_excel(self, df, filepath: str):
        """
        結果をExcelファイルに出力

        Parameters:
            df (pandas.DataFrame): 出力するDataFrame
            filepath (str): 出力先ファイルパス

        使用例:
            >>> extractor = PhraseExtracter()
            >>> df = extractor.extract("input.txt")
            >>> extractor.export_excel(df, "output.xlsx")
        """
        from .utils import export_to_excel, ensure_directory

        ensure_directory(filepath)
        export_to_excel(df, filepath)

    # ==================== テストメソッド ====================

    def test_random(
        self,
        num_sent=50,
        wnum_in_asent=12,
        words=None
    ):
        """
        ランダムなテストセンテンスでフレーズ抽出をテスト
        """
        if words is None:
            words = [
                "こんにちは", "はじめまして",
                "ランダム", "センテンス", "を", "大量に", "生成", "させて", "検知", "できる", "か",
                "どうか", "実験的に", "確かめ", "て", "みよう", "と", "思います",
                "コーディング", "の", "最中", "マグカップ", "から", "飲み物", "が", "こぼれて",
                "しまい", "ました", "明日", "再度", "やり直し", "ます"
            ]

        def gen_sentence(word, n_word_in_sent, pi):
            """Generate a synthetic sentence by randomly sampling words with given distribution.
            
            Args:
                word: Array of words to sample from.
                n_word_in_sent: Number of words to include in generated sentence.
                pi: Probability distribution over words.
            
            Returns:
                Generated sentence as concatenated string of sampled words.
            """
            sentence = "".join(np.random.choice(word, n_word_in_sent, p=pi/sum(pi)))
            return sentence

        def gen_sentences(num_sentence, word, n_word_in_sent, pi):
            """Generate multiple synthetic sentences using random word sampling.
            
            Args:
                num_sentence: Number of sentences to generate.
                word: Array of words to sample from.
                n_word_in_sent: Number of words per sentence.
                pi: Probability distribution over words.
            
            Returns:
                List of generated sentences.
            """
            sentences = []
            for i in range(num_sentence):
                sentence = gen_sentence(word, n_word_in_sent, pi)
                sentences.append(sentence)
            return sentences

        pi = np.ones(len(words))
        sentences = gen_sentences(num_sent, words, wnum_in_asent, pi)

        logger.debug(sentences)

        df = self.get_dfphrase(sentences)
        logger.info(f"Test extraction completed:\n{df.head().to_string()}")
        return df


# 後方互換性のためのエイリアス
extracter = PhraseExtracter


if __name__ == "__main__":
    jpex = PhraseExtracter()
    jpex.test_random()
