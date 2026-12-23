"""
トークナイザ — 言語別のN-gram生成戦略

設計思想:
  extracter.py の make_ngrampieces() を言語非依存にするための Strategy。
  日本語（デフォルト）は文字レベル、英語は単語レベルでN-gramを生成する。
  extracter.py には一切の言語分岐を書かない。

  保守ルール:
  - 新しい言語を追加するときは、このファイルに Tokenizer クラスを1つ追加するだけ。
  - extracter.py / constants.py への変更は不要。
  - 各 Tokenizer は tokenize() / join() / clean() の3メソッドを持つ。
"""

import re
from typing import List


class JapaneseTokenizer:
    """日本語: 文字レベルN-gram（従来の japhrase の挙動そのまま）"""

    def tokenize(self, text: str) -> List[str]:
        """テキストを文字のリストに分解"""
        return list(text)

    def join(self, tokens: List[str]) -> str:
        """トークン列をフレーズ文字列に結合"""
        return "".join(tokens)

    def clean(self, text: str, removes: str = "") -> str:
        """前処理: removes に含まれる文字を除去"""
        for ch in removes:
            text = text.replace(ch, "")
        return text

    def unit_name(self) -> str:
        """日本語トークンの単位名を返す。"""
        return "文字"

    def unit_length(self, phrase: str) -> int:
        """フレーズの「長さ」を単位（文字数）で返す"""
        return len(phrase)


class EnglishTokenizer:
    """英語: 単語レベルN-gram"""

    # 最低限のストップワード（フレーズ抽出のノイズになる最頻語のみ）
    STOP_WORDS = frozenset({
        "the", "a", "an", "is", "are", "was", "were", "be", "been", "being",
        "have", "has", "had", "do", "does", "did", "will", "would", "shall",
        "should", "may", "might", "must", "can", "could",
        "i", "you", "he", "she", "it", "we", "they",
        "me", "him", "her", "us", "them",
        "my", "your", "his", "its", "our", "their",
        "this", "that", "these", "those",
        "in", "on", "at", "to", "for", "of", "with", "by", "from",
        "and", "or", "but", "not", "no", "if", "so", "as",
    })

    def __init__(self, remove_stopwords: bool = False):
        """トークン化時にストップワードを除くか設定する。"""
        self.remove_stopwords = remove_stopwords

    def tokenize(self, text: str) -> List[str]:
        """テキストを単語のリストに分解（小文字化 + 句読点除去）"""
        text = text.lower()
        # 句読点を空白に置換してから split
        text = re.sub(r'[^\w\s\'-]', ' ', text)
        tokens = text.split()
        if self.remove_stopwords:
            tokens = [t for t in tokens if t not in self.STOP_WORDS]
        return tokens

    def join(self, tokens: List[str]) -> str:
        """トークン列をフレーズ文字列に結合（空白区切り）"""
        return " ".join(tokens)

    def clean(self, text: str, removes: str = "") -> str:
        """前処理: 英語では removes は使わない（tokenize 時に処理する）"""
        return text

    def unit_name(self) -> str:
        """英語トークンの単位名を返す。"""
        return "word"

    def unit_length(self, phrase: str) -> int:
        """フレーズの「長さ」を単位（単語数）で返す"""
        return len(phrase.split())


def get_tokenizer(lang: str = "ja", **kwargs):
    """言語コードからトークナイザを返す。

    Args:
        lang: 'ja' (日本語, デフォルト) or 'en' (英語)
        **kwargs: EnglishTokenizer に渡すオプション (remove_stopwords 等)

    Returns:
        JapaneseTokenizer or EnglishTokenizer

    Raises:
        ValueError: 未知の言語コード
    """
    lang = lang.lower().strip()
    if lang in ("ja", "jp", "japanese"):
        return JapaneseTokenizer()
    elif lang in ("en", "eng", "english"):
        return EnglishTokenizer(**kwargs)
    else:
        raise ValueError(
            f"未対応の言語: '{lang}'。'ja' または 'en' を指定してください。"
        )


class MixedTokenizer:
    """日本語と英語が混ざった文章: かな・漢字は1文字、英数字などは1語を1単位にする

    PhraseExtracter 用の clean/tokenize/join と違い、句読点や記号を「またがない境目」として
    扱い、もとの文章のどこにあったかを保ったまま返す（逐次解析が区切りをもとの文章に戻すため）。
    """

    # かな・カナ（中黒「・」は記号なので外す）・漢字・踊り字など、1文字ずつ数える文字
    _CJK = (
        "\u3005-\u3007\u3041-\u3096\u309d-\u309f\u30a1-\u30fa\u30fc-\u30ff"
        "\u3400-\u4dbf\u4e00-\u9fff\uf900-\ufaff\uff66-\uff9f"
        "\U00020000-\U0003ffff"
    )
    _CJK_RE = re.compile("[" + _CJK + "]")
    _TOKEN_RE = re.compile(
        "(?P<cjk>[" + _CJK + "])"
        "|(?P<word>[^\\W_" + _CJK + "](?:['’-]?[^\\W_" + _CJK + "]|[\u0300-\u036f])*)"
    )
    _KEY_RE = re.compile("[" + _CJK + "]|[^\\s" + _CJK + "]+")

    def runs(self, text: str):
        """記号や改行をまたがない連なりごとに (単位の列, もとの文章での位置の列) を返す。

        英単語どうしは空白1つ以上を挟んで隣り合うとみなす。それ以外の空白・記号は境目。
        """
        units, spans, prev_word = [], [], False
        for m in self._TOKEN_RE.finditer(text):
            is_word = m.lastgroup == "word"
            if units:
                gap = text[spans[-1][1]:m.start()]
                joined = not gap or (
                    prev_word and is_word and gap.isspace() and "\n" not in gap and "\r" not in gap
                )
                if not joined:
                    yield units, spans
                    units, spans = [], []
            units.append(m.group().lower() if is_word else m.group())
            spans.append(m.span())
            prev_word = is_word
        if units:
            yield units, spans

    def is_word(self, unit: str) -> bool:
        """英数字などの語か（かな・漢字の1文字でないか）。"""
        return self._CJK_RE.match(unit) is None

    def split_key(self, phrase: str) -> List[str]:
        """フレーズの文字列を単位の列に戻す。"""
        return self._KEY_RE.findall(phrase)
