# japhrase

**辞書もLLMも使わずに、テキストからフレーズを見つける。** Finds phrases in Japanese & English text — no dictionary, no LLM.

[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/licenses/MIT)
[![Python 3.8+](https://img.shields.io/badge/python-3.8+-blue.svg)](https://www.python.org/downloads/)
[![PyPI](https://img.shields.io/pypi/v/japhrase)](https://pypi.org/project/japhrase/)

```bash
pip install japhrase
```

テキストを入れると、繰り返し出現する **可変長フレーズ** を頻度で見つけ出す。日本語（文字レベル）にも英語（単語レベル）にも対応。MeCab のような形態素解析器は単語単位で区切るが、japhrase は「機械学習」「natural language processing」のような複合語・フレーズを丸ごと検出する。辞書も外部 AI も不要。

**2つの使い方がある:**

- **テキストを分析したい人**（研究者・マーケター）→ [テキスト分析として使う](#テキスト分析として使う)
- **文章を書く/直す人**（作家・編集者・ライター）→ [執筆支援として使う](#執筆支援として使う)
- **English speakers** → [English](#english)

---

## 最初の一歩

```python
from japhrase import PhraseExtractor

text = """機械学習の応用が広がっている。
自然言語処理は機械学習の重要な分野だ。
深層学習は機械学習の手法の一つである。
機械学習エンジニアの需要が高まっている。
機械学習のモデルを訓練するにはデータが必要だ。
深層学習の計算コストは高い。
自然言語処理の精度が向上している。
機械学習の倫理的課題も議論されている。""" * 3

pe = PhraseExtractor(verbose=0)
df = pe.extract(text)
print(df[["seqchar", "freq"]].head(3).to_string(index=False))
```

```
  seqchar  freq
    機械学習の  15.0
   自然言語処理   6.0
      ている  12.0
```

テキストを渡すだけ。「機械学習の」「自然言語処理」が辞書なしで見つかった。「機械学習**の**」のように助詞が付くのは N-gram ベースの特徴 — `use_pmi=True` や `use_branching_entropy=True` を追加するとフレーズの境界が正確になる（→ [仕組み](#仕組み--n-gram--pmi--分岐エントロピー)）。「ている」のようなノイズも PMI で消える。

**次のステップ:** [デモで全機能を体験する](#デモ2行で全機能体験) → [自分の用途に合わせて使う](#テキスト分析として使う)

### 結果の使い方

`df` は pandas の DataFrame。

| 列 | 意味 |
|----|------|
| `seqchar` | 見つかったフレーズ |
| `freq` | 出現回数 |
| `length` | フレーズの文字数 |

```python
# ↑ の pe, df を使う

# 上位10フレーズ
print(df[["seqchar", "freq"]].head(10))

# 5回以上のフレーズだけ
frequent = df[df["freq"] >= 5]

# CSVに保存（Excelで開ける）
pe.export_csv(df, "results.csv")

# Pythonリストとして取り出す
phrases = df["seqchar"].tolist()
```

---

## テキスト分析として使う

**「大量のテキストの中身を数字で理解したい」人向け。** SNSの投稿、ニュース記事、論文、レビュー、アンケートの自由記述など。

### キーワード抽出

テキスト種別ごとにプリセットがある:

```python
from japhrase import PhraseExtractor

pe = PhraseExtractor.preset('sns')     # SNS/Twitter向け
pe = PhraseExtractor.preset('news')    # ニュース記事向け
pe = PhraseExtractor.preset('report')  # 論文/レポート向け

# ファイルから読み込む場合:
# df = pe.extract("input.txt")
# テキストを直接渡す場合:
df = pe.extract("あなたのテキスト。" * 50)
pe.export_csv(df, "keywords.csv")      # Excelで開ける
```

プリセットで足りないときは `auto_tune=True` で自動最適化:

```python
from japhrase import PhraseExtractor

text = "機械学習の応用が広がっている。自然言語処理は機械学習の重要な分野だ。深層学習は機械学習の手法の一つである。" * 10
pe = PhraseExtractor(verbose=0)
df = pe.extract(text, auto_tune=True)   # テキストに合わせて自動チューニング
pe.show_params()                         # 最適化されたパラメータを表示
pe.save_params("my_params.json")         # 保存して次回から再利用
```

### 2つのテキストの違いを定量化

「テキスト A にだけ多い語は何か？ B にだけ多い語は？」— レビュー比較や競合分析に。

```python
from japhrase import DistributionComparator
from collections import Counter

# PhraseExtractor の結果から Counter を作ることもできる:
# freq_a = Counter(dict(zip(df_a["seqchar"], df_a["freq"])))

comp = DistributionComparator()
result = comp.compare(
    Counter({"騎士": 10, "剣": 8, "王城": 5}),
    Counter({"研究": 12, "実験": 9, "データ": 7}),
)
print(f"JS距離: {result.jsd:.4f}  (0=同一, 1=完全に別)")
```

```
JS距離: 1.0000  (0=同一, 1=完全に別)
```

### 語の結びつきの強さを測る

「機械学習」は偶然の並びか、意味のある結合か？

```python
from japhrase import CollocationScorer

text = "機械学習の応用が広がっている。機械学習の技術が進んでいる。" * 50
scorer = CollocationScorer()
# score_phrase(フレーズ, 出現回数, テキスト全文)
# 出現回数は df["freq"] から取れる。ここでは直接指定:
cs = scorer.score_phrase("機械学習", 100, text)
print(f"PMI={cs.pmi:.1f}  t-score={cs.t_score:.1f}  Log-Dice={cs.log_dice:.1f}")
```

| 指標 | 得意なこと |
|------|----------|
| PMI | レアだが意味のある結合の発見 |
| t-score | 高頻度で安定した結合の発見 |
| Log-Dice | コーパスサイズに左右されない比較 |

### テキスト類似度（コピペ・重複検出）

```python
from japhrase import SimilarityAnalyzer

texts = [
    "機械学習の応用が広がっている。自然言語処理の進化が著しい。",
    "機械学習の技術が発展している。言語処理が急速に進化している。",
    "今日は天気がよい。散歩に出かけた。公園で花を見た。",
]
analyzer = SimilarityAnalyzer(method='jaccard')
matrix = analyzer.compare_texts(texts)
print(matrix)
```

text_1 と text_2 は類似、text_3 は完全に別。

### Windowsで、予定外のレポートを比較前に止める

予定本数だけでは、違うファイルを同じ本数選んだ場合に気づけません。
比較用ファイルを選ぶ**前に**、対象の課題だけを含む正本フォルダから、PowerShellで予定一覧をローカルに作ります。
以下は正本フォルダの直下にある、同じ文字コードの `.txt` 2〜30本用です。正本フォルダと保存先は自分の端末のパスに置き換えてください。対応する提出物がサブフォルダにあれば、予定一覧は作らず停止します。その場合は全件を同じ階層に書き出すか、独立に確定した正本ファイルの一覧から予定を作ってください。

```powershell
$makePlan = @'
import hashlib, json, pathlib, sys

root, output = map(pathlib.Path, sys.argv[1:3])
if not root.is_dir():
    raise SystemExit('Authoritative folder not found.')
suffixes = {'.txt'}
if any(f.parent != root and f.suffix.lower() in suffixes and f.is_file()
       for f in root.rglob('*')):
    raise SystemExit('Supported reports in a subfolder. Use a complete flat export.')
files = sorted(f for f in root.iterdir() if f.suffix.lower() in suffixes and f.is_file())
if not 2 <= len(files) <= 30:
    raise SystemExit('Expected 2 to 30 reports in the authoritative folder.')
fingerprints = [hashlib.sha256(f.read_bytes()).hexdigest() for f in files]
with output.open('x', encoding='utf-8') as out:
    json.dump(fingerprints, out)
print(f'Fixed {len(files)} reports.')
'@
python -c $makePlan 'C:\採点\正本 提出' 'C:\採点\固定 予定.json'
```

JaPhraseを使えるPython環境で、表示件数を提出システムなどで独立に確認した対象件数と照合してから、比較用ファイルを別に選んで渡します。
既に作った予定一覧を、比較用に選んだファイルから作り直さないでください。

```powershell
python -m japhrase.report_all_pairs --expected-roster 'C:\採点\固定 予定.json' 'C:\採点\比較用\A.txt' 'C:\採点\比較用\B.txt'
```

同じ本数でも内容が違えば比較前に停止します（終了コード2）。

予定一覧と一致しても、本文が空または空白だけのレポートを含む組は未比較です。
結果の `blank_report` に匿名の入力番号が出ます（終了コード2）。
本文があるレポート同士の比較結果は返ります。
結果で資料を示すのは件数と匿名番号だけで、ファイル名・指紋・本文は出しません。
予定JSONも教材・提出物と同じくローカルに保管してください。CLIは一覧を作成した時刻や正本自体の正しさは検証しません。
入力がすべてCP932なら比較コマンドに `--encoding cp932` を足してください。文字コードを変換してバイトが変わったファイルは別物として扱います。

Wordとテキストの混在を調べるときも同じ形式の予定一覧を使えます。上の作成例の `suffixes = ...` を以下に替えます。正本の `.docx` と `.txt` の両方が、直下の収集とサブフォルダの検査の対象になります。テキスト抽出後ではなく、Wordファイルそのもののバイトを照合します。

```python
suffixes = {'.docx', '.txt'}
```

```powershell
python -m japhrase.report_docx --mixed --expected-roster 'C:\採点\固定 予定.json' 'C:\採点\比較用\A.docx' 'C:\採点\比較用\B.txt'
```

Wordだけなら `suffixes = {'.docx'}` とし、比較時の `--mixed` は不要です。予定照合は `--skip-unsupported` より先に全件行われます。照合に合っていても、比較できない文書を含む組は未比較のままです。

### 時系列で語彙の変化を追う

章ごと・月ごとにテキストを並べて、語彙がどう変化しているか。

```python
from japhrase import TemporalAnalyzer

ch1 = "騎士が剣を抜いた。王城の門が開いた。騎士は走った。" * 10
ch2 = "研究室でデータを確認した。実験の結果を記録した。" * 10
ch3 = "騎士は剣を収めた。王城に平和が戻った。研究が進んだ。" * 10

ta = TemporalAnalyzer()
result = ta.analyze_series([ch1, ch2, ch3], labels=["1章", "2章", "3章"])
print(f"語彙飽和度: {result['vocab_saturation']:.2f}")
```

### 文章を1つずつ読みながら解析する（逐次解析）

全部の文章を集めてから数えるのではなく、1つ読むたびに結果を返しながら覚えていく。ログ・投稿・アンケートのように後から増えていく文章に向く。

```python
from japhrase import IncrementalAnalyzer

a = IncrementalAnalyzer()
for text in ["図書館の返却期限は二週間です。", "返却期限を過ぎた本は受付に出す。",
             "町の図書館で本を借りた。", "返却期限が近い本を読む。", "明日の返却期限は図書館で確かめる。"]:
    r = a.add(text)
    print(f"{r.surprise:4.1f}", " / ".join(r.segments), "｜新:", [p.phrase for p in r.new_phrases])

a.save("state.json")                      # 途中で保存して、
a = IncrementalAnalyzer.load("state.json")  # 続きから読める
print([(p.phrase, p.count) for p in a.phrases(top=5)])
```

```
13.3 図書館の / 返却期限は / 二週間です ｜新: []
11.5 返却期限を / 過ぎた / 本は / 受付に / 出す ｜新: []
 8.4 町の / 図書館で / 本を / 借りた ｜新: []
10.3 返却期限 / が / 近い / 本を / 読む ｜新: ['返却期限']
 8.6 明日 / の / 返却期限 / は / 図書館で / 確かめる ｜新: ['図書館']
[('返却期限', 4), ('図書館', 3)]
```

| 結果 | 意味 |
|------|------|
| `segments` | その文章を読む**前**に覚えていたことで区切ったもの。読むほど良くなる |
| `new_phrases` | この文章で初めて言葉と認めたもの（既定は3回以上で、前後に来る物がばらつくもの） |
| `rising` | ふだんの割合より急に増えたもの |
| `surprise` | その文章の予想外さ（1文字・1単語あたりのビット数。大きいほど見慣れない） |

- 1つずつ渡しても、`add_many` でまとめて渡しても、途中で保存して続けても、読む順が同じなら結果は同じ。
- 日本語は1文字、英語は1語を単位に数えるので、混ざった文章もそのまま渡せる。
- 覚える数には上限がある（`max_entries`、既定30万、メモリは約90MB）。超えると回数の少ない物から忘れ、数え落としの上限を各フレーズの `error` と `a.memory()["max_count_error"]` に出す。上限をなくすなら `max_entries=None`。
- 区切りは統計と字種（漢字・ひらがな・カタカナ）だけの推定で、活用語尾や助詞は間違える（上の「返却期限は」など）。手で区切った自作の64文（`tests/fixtures/segmentation_gold.txt`）のうち、設定選びに使わなかった32文で測った切れ目の F1 は 0.88。同じ文で `TextSegmenter` は設定を最も良く選んで 0.46、全部の文字・単語の間で切ると 0.65（日本語の文だけなら順に 0.89・0.59・0.62）。ほかの話題の文章を先に4,000行読ませた後では 0.85〜0.86。小さな見本での値なので、手元の文章で確かめてから使う。

コマンドでは、1行ずつ読んで1行ずつ結果を出す。`--resume` は前回読んだ行の次から始める。

```bash
japhrase stream log.txt --state-path state.json --resume --top 10
japhrase stream log.txt --format jsonl
```

### 大きなコーパスを塊に分けて、塊（講義・章）をまたぐ語を出す

`PhraseExtractor.extract()` は候補フレーズを全部 DataFrame にして O(n²) の走査をするので、数百KBを超える文章をまとめて渡すと終わらない（台本1冊 約9,000字で125秒、その97秒は `hold_higherrank`、28秒は `remove_similar`、n-gram の列挙と数え上げは合計0.5秒未満）。大きなコーパスは `ChunkedPhraseExtractor` で塊（本・章・N行）ごとに数えて統合する。長さ k の n-gram は「前半と後半（長さ k-1）が全体で生き残ったもの」だけを数える（Apriori 法。回数も出る塊の数も部分文字列ほど大きいので枝刈りは厳密）。塊の順序に依存せず結果は決定的で、塊ごとの途中結果は `cache_dir` に保存される（中断しても続きから。塊の本文やパラメータが変わると作り直す）。

```bash
japhrase corpus-terms --glob "courses/*/week*/content*.md" \
    --line-regex "「(?P<text>.+)」" --chunk-by file --min-chunks 3 --min-count 5 \
    --cache-dir .cache/terms -o terms.json
```

```python
from japhrase.corpus_terms import ChunkedPhraseExtractor, chunks_from_files, find_term_variants

chunks = chunks_from_files(paths, chunk_by="file")          # {塊ID: [行...]}
ex = ChunkedPhraseExtractor(min_chunks=3, min_count=5, cache_dir=".cache/terms")
df, table = ex.extract_with_table(chunks)                   # df: seqchar / freq(出現回数) / chunks(出る塊の数)
variants = find_term_variants(ex.variant_table)             # 表記ゆれ候補（かな/カナ・全半角・長音の違い）
```

実測（psyzunda の講義台本 96本・約11,300発話、`--min-chunks 3 --min-count 5`）: 語の抽出から出力まで合計 約3〜5秒（Python 起動と JSON 出力を除く。塊キャッシュを使い切った2回目は読み込みに約3秒かかるので、キャッシュは高速化でなく中断再開のためのもの）、語 5,481 件、表記ゆれ候補 8 件。語は文字 n-gram なので `考え`（考える/考えた の語幹）や `図を示すよう` のような活用の断片・定型句も出る。表記ゆれは「字種だけの違い」しか見つけない（`ズレ/ずれ`・`うん/うーん`・`ダメ/だめ` は拾うが、`嘘/うそ/ウソ` のように漢字と仮名で割れているものは辞書なしでは結べない）。`--similar`（編集距離の近い語）は、実コーパスでは `今日のテーマ/今日の内容` のような兄弟句ばかりで表記ゆれにならなかったので既定で無効。

---

## 執筆支援として使う

**「自分の原稿を客観的に見たい」人向け。** 小説、エッセイ、ブログ、ビジネス文書など。

### 語彙の豊かさを測る

「同じ言葉ばかり使っていないか？」を数字で確認。

```python
from japhrase import StylometryAnalyzer

stylo = StylometryAnalyzer()
rich = stylo.analyze_advanced_diversity(
    "朝靄の中を歩いていると、足元で小さな花が揺れた。名前は知らない。淡い紫色の花弁が露を含んで光っている。")
poor = stylo.analyze_advanced_diversity(
    "男は歩いた。男は止まった。男はまた歩いた。男は見た。男は聞いた。")
print(f"豊かな文: Hapax比={rich['hapax_ratio']:.2f}")
print(f"単調な文: Hapax比={poor['hapax_ratio']:.2f}")
```

```
豊かな文: Hapax比=0.97
単調な文: Hapax比=0.76
```

Hapax比が高い = 一度しか使わなかった語が多い = 語彙が豊か。低い = 同じ語の繰り返し。

### 繰り返しの多さを測る

「同じことを何度も書いていないか？」を圧縮率で判定。

```python
from japhrase import ComplexityAnalyzer

cx = ComplexityAnalyzer()
r1 = cx.analyze("朝靄の中を歩いていると、足元で小さな花が揺れた。名前は知らない。淡い紫色の花弁が露を含んで光っている。")
r2 = cx.analyze("男は歩いた。" * 20)
print(f"多様な文章: 圧縮率={r1['compression_ratio']:.3f}")
print(f"繰り返し:   圧縮率={r2['compression_ratio']:.3f}")
```

```
多様な文章: 圧縮率=0.869
繰り返し:   圧縮率=0.092
```

圧縮率が低い = 同じパターンが多い = 冗長。

### 書き癖を見つける

無意識に繰り返している表現を検出する。

```python
from japhrase import WritingHabitDetector

text = """朝靄の中を歩いていた。しかし、名前は知らない。
しかし、気にはなった。しかし、立ち止まれなかった。
道の先に石橋が見えた。しかし、渡るのはためらわれた。
しかし、他に道はない。しかし、戻れない。
結局、渡った。しかし、足は震えていた。""" * 5

detector = WritingHabitDetector()
habits = detector.detect(text)
print(habits[["phrase", "count"]].to_string(index=False))
```

```
phrase  count
    。し     20
    い。     15
  た。しか     10
```

「。し」=「しかし」の文頭パターン、「た。しか」=「〜た。しかし」の接続パターン。N-gram ベースなので句読点を含む断片として検出される。繰り返しパターンが数字で見える。

### 原稿の汚染を検出

文字化け・コピペ重複・括弧の閉じ忘れを入稿前にチェック。

```python
from japhrase.contamination import scan

profile = scan("正常な文章。\nâ€™文字化け。\n「閉じない台詞")
print(f"汚染スコア: {profile.overall}/100")
print(profile.explain())
```

章ごとに一括チェック:

```python
from japhrase.contamination import batch_scan

result = batch_scan({
    "1章": "正常なテキスト。問題のない文章が続きます。特に異常はありません。",
    "2章": "â€™文字化け。「閉じない括弧。重複文。重複文。重複文。重複文。重複文。",
    "3章": "正常なテキスト。こちらも問題ありません。普通の文章です。",
})
for key, p in result.profiles.items():
    print(f"{key}: スコア={p.overall}/100")
```

```
1章: スコア=0/100
2章: スコア=23/100
3章: スコア=0/100
```

### さらに使える機能

| 機能 | 何をするか | 使い方 |
|------|----------|--------|
| **TextVariantDetector** | 表記ゆれ検出 | サーバー/サーバ、出来る/できる を自動発見 |
| **PhraseExtractor.preset('novel')** | 小説向け抽出 | 繰り返し表現・情緒的フレーズに最適化 |
| **japhrase.applied** | 執筆ワークフロー | 公開前品質ゲート・話数間推移・キャラ文体指紋 |

各機能の詳細: `help(TextVariantDetector)` / `help(japhrase.applied)` で確認。

---

## デモ（2行で全機能体験）

```python
import japhrase
japhrase.run_demo()
```

内蔵の例文で全機能が順に実行される。何も用意しなくていい。

個別のデモ:

```python
from japhrase import PhraseExtractor
PhraseExtractor.demo()
```

---

## 仕組み — N-gram + PMI + 分岐エントロピー

japhrase は3層でフレーズを絞り込む。

### 第1層: N-gram（繰り返しを広く拾う）

テキストを「連続する N 文字」に分解し、出現頻度を数える。

```python
from japhrase import PhraseExtractor

text = """ChatGPTの登場により生成AIが注目を集めている。
生成AIはテキストだけでなく画像生成にも使われる。
大規模言語モデルは生成AIの中核技術である。
生成AIの倫理的課題について議論が活発化している。
企業における生成AIの導入事例が増加している。
生成AIの品質向上が求められている。
生成AIと人間の協調が進んでいる。
生成AIの応用範囲は広がり続けている。
生成AIによるコスト削減が期待されている。
生成AIの安全性が議論されている。""" * 5

pe = PhraseExtractor(min_count=3, min_length=2, max_length=8, verbose=0)
df = pe.extract(text)
print(df[["seqchar", "freq"]].head(4).to_string(index=False))
```

```
  seqchar  freq
     生成AI  50.0
      ている  35.0
ChatGPTの登   5.0
生成AIはテキスト   5.0
```

「生成AI」は見つかった。しかし「ている」(35回) も一緒に出てくる。N-gram だけでは意味のある結合とノイズを区別できない。

### 第2層: PMI（ノイズを落とす）

PMI（自己相互情報量）は「偶然一緒に現れる確率」と「実際の共起頻度」の比。フラグ1個追加するだけ:

```python
pe = PhraseExtractor(min_count=3, min_length=2, max_length=8, use_pmi=True, verbose=0)
df = pe.extract(text)  # ↑ 第1層と同じ text
print(df[["seqchar", "freq"]].head(4).to_string(index=False))
```

```
    seqchar  freq
    生成AIの  30.0
    されている  10.0
ChatGPTの登   5.0
生成AIはテキスト   5.0
```

「ている」(35回) が消えた。「生成AI」の構成文字は偶然以上に一緒に現れている — PMI が高い。「ている」はどんな文章にも現れるので PMI が低く、脱落する。

### 第3層: 分岐エントロピー（切れ目を正確にする）

「あるフレーズの次にどんな文字が来るか」の多様性を測る。多様性が急に上がる位置 = フレーズの境界。`use_branching_entropy=True` を追加:

```python
pe = PhraseExtractor(min_count=3, min_length=2, max_length=8,
                     use_pmi=True, use_branching_entropy=True, verbose=0)
df = pe.extract(text)  # ↑ 第1層と同じ text
print(df[["seqchar", "freq"]].head(4).to_string(index=False))
```

この例文では第2層と同じ結果になる。分岐エントロピーの効果は、フレーズの境界が曖昧な長文（小説など）で大きくなる。

**まとめ:** N-gram が広く拾い → PMI がノイズを落とし → 分岐エントロピーが切れ目を正確にする。この3層が japhrase のコア。

---

## ファイルから読み込み

```python
from japhrase import PhraseExtractor

df = PhraseExtractor.from_file("input.txt")                  # エンコーディング自動検出
df = PhraseExtractor.from_file("data.csv", column="text")    # CSV（列指定）
```

## パラメータ一覧

```python
from japhrase import PhraseExtractor

pe = PhraseExtractor(
    min_count=6,                # 最小出現回数
    max_length=16,              # フレーズの最大文字数
    min_length=4,               # フレーズの最小文字数
    threshold_originality=0.5,  # 類似フレーズ除去の閾値
    use_pmi=True,               # PMI で意味的結合を評価
    use_branching_entropy=True, # 分岐エントロピーで境界検出
    knowns=["既知語1"],         # 優先的に抽出したい語
    verbose=1,                  # 進捗表示（0:非表示）
)
```

## CLI

```bash
japhrase --help           # コマンド一覧
japhrase extract --help   # フレーズ抽出
japhrase check --help     # 文書品質チェック
japhrase stream --help    # 1行ずつ読んで解析（逐次解析）
```

## help() で調べる

```python
from japhrase import PhraseExtractor
help(PhraseExtractor.extract)

from japhrase.contamination import scan
help(scan)
```

## テスト

```bash
pytest
```

---

## English

**japhrase** extracts recurring phrases from text using statistics — no dictionary, no morphological analyzer, no LLM. Works with both Japanese and English.

```bash
pip install japhrase
```

### English text

```python
from japhrase import PhraseExtractor

text = """Machine learning is transforming natural language processing.
Natural language processing relies on machine learning models.
Deep learning is a subset of machine learning.
Machine learning engineers are in high demand.
The field of machine learning continues to grow rapidly.
Natural language processing has made significant advances.
Deep learning requires large computational resources.
Machine learning applications span many industries.""" * 3

pe = PhraseExtractor(lang='en', verbose=0)
df = pe.extract(text)
print(df[["seqchar", "freq"]].head(2).to_string(index=False))
```

```
                    seqchar  freq
           machine learning  18.0
natural language processing   9.0
```

"machine learning" appears 18 times, "natural language processing" 9 times — found without any dictionary.

`lang='en'` switches to word-level N-grams. No external NLP library needed.

Add `use_pmi=True` to filter noise (function words, accidental co-occurrences):

```python
pe = PhraseExtractor(lang='en', use_pmi=True, verbose=0)
```

Presets for English:

```python
pe = PhraseExtractor.preset('en_default')    # General-purpose
pe = PhraseExtractor.preset('en_academic')   # Academic multi-word terms (PMI enabled)
```

### Japanese text

```python
from japhrase import PhraseExtractor

pe = PhraseExtractor(verbose=0)  # lang='ja' is the default
df = pe.extract("機械学習の応用が広がっている。自然言語処理は機械学習の重要な分野だ。" * 10)
print(df[["seqchar", "freq"]].head())
```

For Japanese, japhrase uses character-level N-grams to find phrases without word boundaries — no MeCab or dictionary required.

### How it works

N-grams find recurring sequences. PMI (pointwise mutual information) filters out meaningless combinations — "machine learning" scores high because its words co-occur far more than chance predicts, while "is the" scores low. Branching entropy refines phrase boundaries.

### All features work in both languages

| Feature | What it does |
|---------|-------------|
| **PhraseExtractor** | Phrase/keyword extraction |
| **IncrementalAnalyzer** | One text at a time: segments, new & rising phrases, bounded memory |
| **StylometryAnalyzer** | Vocabulary richness (Hapax ratio, MATTR, Simpson's D) |
| **ComplexityAnalyzer** | Text complexity (compression ratio, information rate) |
| **DistributionComparator** | Compare vocabulary between two texts (JSD, keyness) |
| **CollocationScorer** | Measure word association strength (PMI, t-score, Log-Dice) |
| **TemporalAnalyzer** | Track vocabulary changes over time |
| **SimilarityAnalyzer** | Detect duplicates / measure text similarity |
| **contamination.scan()** | Detect encoding errors, duplicates, bracket mismatches |
| **WritingHabitDetector** | Find unconscious repetition patterns |
| **auto_tune=True** | Optimize parameters for your specific text |

Pure math, no external AI. Python 3.8+.

---

## ライセンス

MIT License — Takeshi SHIMIZU

### 第三者の文章

過去の版（v0.2.0 など）の `experiments/data/wikipedia_tech.txt` は、[日本語版ウィキペディア](https://ja.wikipedia.org/)の「人工知能」ほかの記事の本文を抜き出したものです。著作権は各記事の執筆者にあり、MIT ではなく [CC BY-SA 4.0](https://creativecommons.org/licenses/by-sa/4.0/deed.ja) で利用できます。執筆者は各記事の「履歴表示」で確かめられます。今の版には入っていません。
