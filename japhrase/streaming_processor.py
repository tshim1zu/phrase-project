# coding: utf-8
"""
ストリーミング・インクリメンタル処理

文章を塊で受け取り、PhraseExtracter と同じ数え方・同じ絞り込みでフレーズを出す。
数えるのは sequential.SequentialStatistics（1文ごとの差分）で、絞り込みは結果を求められたときに
累積した回数へ1回だけ行う。そのため、塊の切り方で結果は変わらない。

1つの文章ごとに区切り・新しい言葉・急に増えた言葉が要るなら incremental.IncrementalAnalyzer を使う。
"""

import logging
from typing import List, Dict, Tuple, Optional, Generator
import pandas as pd

from .extracter import PhraseExtracter
from .sequential import SequentialStatistics

logger = logging.getLogger(__name__)


class _AccumulatingExtracter(PhraseExtracter):
    """数えた回数を貯めておき、PhraseExtracter の絞り込みを累積した回数にかける。"""

    def __init__(self, max_entries: Optional[int] = None, **kwargs):
        super().__init__(verbose=0, doc_freq=False, **kwargs)
        self.statistics = SequentialStatistics(self.max_length, max_entries)

    def get_dfphrase(self, sentences) -> pd.DataFrame:
        """文章を文に分けて数えるだけにする（絞り込みは current で行う）。"""
        tok = self._tokenizer
        for batch in self.gen_sentences([str(text) for text in sentences]):
            for sentence in batch:
                chars = tok.tokenize(tok.clean(str(sentence), self.removes))
                size = len(chars)
                self.statistics.add([(tok.join(chars), range(size), range(1, size + 1))])
        return pd.DataFrame()

    def counts(self) -> Dict[str, int]:
        """min_length 以上のフレーズの累積回数（全文をまとめて数えたときと同じ並び）。"""
        found = [(e.first, e.n, phrase, e.count)
                 for phrase, e in self.statistics.entries.items() if e.n >= self.min_length]
        found.sort(key=lambda item: item[:2])
        return {phrase: count for _, _, phrase, count in found}

    def make_ngrampieces(self, sentences):
        return self.counts()

    def current(self) -> pd.DataFrame:
        """累積した回数から、いまの結果を出す。"""
        df = self.find_uniques([])
        if len(df) and self.threshold_originality > 0:
            df = self.remove_similar(df.reset_index(drop=True))
        return df


class StreamingPhraseExtracter:
    """ストリーミング処理対応のフレーズ抽出"""

    def __init__(
        self,
        min_count: int = 3,
        min_length: int = 1,
        max_length: int = 10,
        raise_on_chunk_error: bool = False,
        max_entries: Optional[int] = None,
    ):
        """
        Parameters:
            min_count: 最小出現回数
            min_length: 最小フレーズ長
            max_length: 最大フレーズ長
            raise_on_chunk_error: Trueならチャンク処理中の例外をそのまま送出する。
                Falseの場合は失敗したチャンクをスキップして続行するが、
                self.failed_chunks / get_statistics()['failed_chunks'] で
                何行が黙って失われたかを追跡できる。
            max_entries: 覚えるフレーズの数の上限（None なら忘れない）。上限があるとき、
                回数の数え落としの上限は get_statistics()['max_count_error'] に出る。
        """
        self.min_count = min_count
        self.min_length = min_length
        self.max_length = max_length
        self.raise_on_chunk_error = raise_on_chunk_error

        # ストリーミング状態
        self._extracter = _AccumulatingExtracter(
            max_entries=max_entries, min_count=min_count,
            min_length=min_length, max_length=max_length,
        )
        self.total_texts = 0
        self.chunks_processed = 0
        # 処理に失敗したチャンクの記録（黙って欠落させないため）
        self.failed_chunks: List[Dict] = []

    @property
    def phrase_counter(self) -> Dict[str, int]:
        """絞り込む前の、全フレーズの累積回数（読み取り用の写し）"""
        return self._extracter.counts()

    def add_chunk(self, texts: List[str], return_results: bool = True) -> Tuple[pd.DataFrame, Dict]:
        """
        新しいテキストチャンク（例：1000行）を追加

        Parameters:
            texts: テキストリスト
            return_results: False なら途中の結果を計算せず、空の DataFrame を返す。
                途中の結果はフレーズが増えるほど時間がかかるので、最後にだけ要るときに使う。

        Returns:
            (現在のフレーズ結果DataFrame, 処理統計)
        """
        chunk_index = self.chunks_processed
        chunk_failed = False
        chunk_error = None

        try:
            if len(texts):
                self._extracter.extract(list(texts))
        except Exception as e:
            if self.raise_on_chunk_error:
                raise
            logger.warning(f"チャンク処理エラー（{len(texts)}行が失われました）: {e}")
            chunk_failed = True
            chunk_error = str(e)
            self.failed_chunks.append({
                'chunk_index': chunk_index,
                'chunk_size': len(texts),
                'error': chunk_error,
            })

        # 処理統計
        self.total_texts += len(texts)
        self.chunks_processed += 1

        stats = {
            'total_texts': self.total_texts,
            'chunks_processed': self.chunks_processed,
            'unique_phrases': self._unique_phrases(),
            'chunk_size': len(texts),
            'chunk_failed': chunk_failed,
            'chunk_error': chunk_error,
        }

        if chunk_failed:
            logger.warning(
                f"チャンク {self.chunks_processed} 処理失敗: "
                f"テキスト {len(texts)} 行がフレーズ抽出から欠落"
            )
        else:
            logger.info(
                f"チャンク {self.chunks_processed} 処理完了: "
                f"テキスト {len(texts)} 行, "
                f"ユニークフレーズ {stats['unique_phrases']} 個"
            )

        results = self.get_current_results() if return_results else self._empty_results()
        return results, stats

    def _unique_phrases(self) -> int:
        return sum(1 for e in self._extracter.statistics.entries.values() if e.n >= self.min_length)

    @staticmethod
    def _empty_results() -> pd.DataFrame:
        return pd.DataFrame(columns=['seqchar', 'freq'])

    def get_current_results(self, top_k: Optional[int] = None) -> pd.DataFrame:
        """
        現在のところの暫定結果を返す

        Parameters:
            top_k: 上位K件を返す（Noneなら全件）

        Returns:
            フレーズDataFrame
        """
        df = self._extracter.current()
        if not len(df):
            return self._empty_results()

        # 頻度でソート
        df = df[['seqchar', 'freq']].sort_values('freq', ascending=False, kind='stable')

        if top_k is not None:
            df = df.head(top_k)

        return df.reset_index(drop=True)

    def finalize(self) -> pd.DataFrame:
        """全チャンク処理後の最終結果を返す"""
        return self.get_current_results()

    def get_statistics(self) -> Dict:
        """ストリーミング処理の統計を取得"""
        total_count = sum(self.phrase_counter.values())

        return {
            'total_texts': self.total_texts,
            'chunks_processed': self.chunks_processed,
            'unique_phrases': self._unique_phrases(),
            'total_phrase_count': total_count,
            'avg_chunk_size': self.total_texts / self.chunks_processed if self.chunks_processed > 0 else 0,
            'failed_chunks': len(self.failed_chunks),
            'failed_chunk_details': list(self.failed_chunks),
            'max_count_error': self._extracter.statistics.floor,
        }

    def memory_estimate(self) -> Dict:
        """メモリ使用量の推定"""
        # 1フレーズあたり、数字の組と辞書で約 300 バイト（Python 3.13 での実測）+ 文字列
        phrase_memory = sum(
            300 + 2 * len(phrase)
            for phrase in self._extracter.statistics.entries
        ) / (1024 * 1024)  # MB

        return {
            'phrase_counter_mb': phrase_memory,
            'estimated_total_mb': phrase_memory * 1.5,  # オーバーヘッド込み
        }


class ChunkedTextReader:
    """テキストファイルをチャンク単位で読み込み"""

    def __init__(self, filepath: str, chunk_size: int = 1000):
        """
        Parameters:
            filepath: テキストファイルパス
            chunk_size: チャンクサイズ（行数）
        """
        self.filepath = filepath
        self.chunk_size = chunk_size

    def read_chunks(self) -> Generator[List[str], None, None]:
        """
        チャンク単位でテキストを読み込み

        Yields:
            テキストリスト（chunk_size 行）
        """
        chunk = []

        try:
            with open(self.filepath, 'r', encoding='utf-8') as f:
                for line in f:
                    line = line.strip()
                    if line:
                        chunk.append(line)

                    if len(chunk) >= self.chunk_size:
                        yield chunk
                        chunk = []

                # 残りのデータ
                if chunk:
                    yield chunk

        except Exception as e:
            logger.error(f"ファイル読み込みエラー: {e}")
            raise


class IncrementalAggregator:
    """インクリメンタル集約"""

    def __init__(self):
        """フレーズ集計値と更新履歴を初期化する。"""
        self.aggregated = {}
        self.updates = []

    def add_phrase(self, phrase: str, count: int) -> None:
        """フレーズをカウンター"""
        if phrase not in self.aggregated:
            self.aggregated[phrase] = 0

        old_count = self.aggregated[phrase]
        new_count = old_count + count

        self.aggregated[phrase] = new_count

        # 更新履歴を記録（オプション）
        self.updates.append({
            'phrase': phrase,
            'old_count': old_count,
            'new_count': new_count,
            'delta': count,
        })

    def get_snapshot(self) -> Dict[str, int]:
        """現在のスナップショット"""
        return self.aggregated.copy()

    def get_changes_since(self, last_update: int = 0) -> Dict[str, int]:
        """最後の更新以降の変更"""
        recent_updates = self.updates[last_update:]

        changes = {}
        for update in recent_updates:
            phrase = update['phrase']
            if phrase not in changes:
                changes[phrase] = 0
            changes[phrase] += update['delta']

        return changes


class StreamingAnalyzer:
    """ストリーミング処理の統合分析"""

    def __init__(self, min_count: int = 3, chunk_size: int = 1000):
        """抽出器・集約器と読み込みチャンクサイズを初期化する。"""
        self.extractor = StreamingPhraseExtracter(min_count=min_count)
        self.reader = None
        self.aggregator = IncrementalAggregator()
        self.chunk_size = chunk_size

    def process_file(
        self,
        filepath: str,
        callback: Optional[callable] = None
    ) -> Tuple[pd.DataFrame, Dict]:
        """
        ファイルをストリーミング処理

        Parameters:
            filepath: ファイルパス
            callback: 各チャンク処理後のコールバック関数
                    (df_results, stats) を受け取る

        Returns:
            (最終結果DataFrame, 処理統計)
        """
        self.reader = ChunkedTextReader(filepath, self.chunk_size)

        stats_total = {
            'total_chunks': 0,
            'total_texts': 0,
            'processing_started': True,
        }

        for chunk in self.reader.read_chunks():
            # チャンクを処理
            df_results, chunk_stats = self.extractor.add_chunk(
                chunk, return_results=callback is not None)

            # コールバック実行
            if callback:
                callback(df_results, chunk_stats)

            # 統計を集約
            # chunk_stats['total_texts']はextractor側の累積値なので、
            # ここでさらに += すると三角数的に水増しされてしまう（代入する）
            stats_total['total_chunks'] += 1
            stats_total['total_texts'] = chunk_stats['total_texts']

            logger.info(
                f"進捗: チャンク {stats_total['total_chunks']}, "
                f"テキスト {stats_total['total_texts']} 行"
            )

        # 最終結果
        final_results = self.extractor.finalize()
        final_stats = self.extractor.get_statistics()

        return final_results, final_stats

    def generate_streaming_report(self) -> str:
        """ストリーミング処理のレポート"""
        stats = self.extractor.get_statistics()
        mem = self.extractor.memory_estimate()

        report = "【ストリーミング処理レポート】\n\n"
        report += f"処理済みテキスト: {stats['total_texts']} 行\n"
        report += f"処理チャンク数: {stats['chunks_processed']}\n"
        report += f"ユニークフレーズ: {stats['unique_phrases']} 個\n"
        report += f"総フレーズ数: {stats['total_phrase_count']}\n"
        report += f"平均チャンクサイズ: {stats['avg_chunk_size']:.1f} 行\n\n"

        report += "【メモリ使用量】\n"
        report += f"フレーズカウンター: {mem['phrase_counter_mb']:.2f} MB\n"
        report += f"推定総メモリ: {mem['estimated_total_mb']:.2f} MB\n"

        return report
