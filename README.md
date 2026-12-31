# DAM Auto

[中文使用指南](zh-CN/README.md) · [日本語ガイド](ja/README.md) · [English guide](en/README.md)

## 中文

DAM Auto 是一套用于分析果蝇活动与睡眠的 R 脚本。导入果蝇活动监测系统（DAM）生成的 TXT 文件后，你可以查看各通道的活动记录，绘制 24 小时平均曲线或连续多日曲线，并比较各组的活动量、睡眠时长等指标。

- **通道只需筛选一次。** 保存分组和排除名单后，画曲线和做统计时都可以直接复用。
- **自动完成组间比较。** 按个体计算 12 项行为指标，生成统计表，并为每项指标单独绘图。
- **改图无需重跑分析。** 结果可导出为 Excel 和 CSV，调整图表样式时直接读取保存的 CSV 即可。

第一次使用，建议先准备一份每分钟记录一次的 Monitor TXT 文件，按中文使用指南运行 `actgraph_auto()` 检查通道。

## 日本語

DAM Auto は、ショウジョウバエの活動量と睡眠を解析するための R スクリプト集です。活動量モニター（DAM）で1分ごとに記録した TXT ファイルを読み込むと、複数日の記録を平均した24時間のパターンや、測定期間全体の推移をグラフで確認できます。活動量や睡眠時間などの群間比較も行えます。

- **チャンネルの選別は一度で済みます。** 保存した群分けと除外チャンネルの一覧は、作図にも統計解析にも使えます。
- **群間比較を自動で行います。** 個体ごとに12の行動指標を算出し、統計結果を表にまとめ、指標ごとにグラフを作成します。
- **グラフの調整に再解析は不要です。** 結果は Excel と CSV で保存できます。グラフの体裁を変えるときは、保存した CSV から描き直せます。

初めて使うときは、まず `actgraph_auto()` を実行し、Monitor の TXT ファイルを1つ選んで、各チャンネルの記録を確認してください。

## English

DAM Auto is a set of R scripts for analysing activity and sleep in fruit flies. With one-minute recordings from a Drosophila Activity Monitor (DAM), you can plot an average day, follow activity and sleep across consecutive days, and compare measures such as activity counts and sleep duration across groups.

- **Review channels once.** Save your group assignments and channel exclusions for both plotting and statistical analysis.
- **Automate group comparisons.** DAM Auto calculates 12 behavioural measures per fly, summarises the statistics in tables and creates a separate plot for each measure.
- **Restyle plots without rerunning the analysis.** Export results to Excel and CSV, then redraw plots from the saved CSV files.

To get started, run `actgraph_auto()` and select a Monitor TXT file to review the activity recorded on each channel.

| 函数 / 関数 / Function | 中文 | 日本語 | English |
|---|---|---|---|
| `actgraph_auto()` | [通道检查](zh-CN/R/actgraph_auto.R) | [チャンネルの確認](ja/R/actgraph_auto.R) | [Channel review](en/R/actgraph_auto.R) |
| `ld_auto()` | [多日 LD 平均曲线](zh-CN/R/ld_auto.R) | [LD 条件下の日内変動](ja/R/ld_auto.R) | [Mean LD profiles](en/R/ld_auto.R) |
| `continuous_auto()` | [连续活动与睡眠曲线](zh-CN/R/continuous_auto.R) | [活動量と睡眠時間の連続記録](ja/R/continuous_auto.R) | [Continuous activity and sleep](en/R/continuous_auto.R) |
| `dam_auto()` | [行为指标与统计](zh-CN/R/dam_auto.R) | [行動指標と統計解析](ja/R/dam_auto.R) | [Behavioural measures and statistics](en/R/dam_auto.R) |

## 语言选择 / 言語の選択 / Choosing a language

在 `zh-CN/R`、`ja/R` 或 `en/R` 中选择对应语言的脚本。切换语言时，建议在 RStudio 中选择 **Session → Restart R**，再加载脚本。部分导出文件中的文字可能仍以中文显示。

使いたい言語のフォルダー（`zh-CN/R`、`ja/R`、`en/R`）からスクリプトを読み込んでください。言語を切り替えるときは、RStudio の **Session → Restart R** で R を再起動してから読み込んでください。出力ファイルには一部中国語の表記が残ります。

Load scripts from `zh-CN/R`, `ja/R` or `en/R` for Chinese, Japanese or English. To switch languages, choose **Session → Restart R** in RStudio before loading the scripts. Some text in exported files may appear in Chinese.

> DAM Auto 英文版和日文版的控制台提示、警告和错误信息均由 AI 从中文翻译而来。

> DAM Auto の英語版と日本語版でコンソールに表示される案内や警告、エラーメッセージは、AI を使って中国語から翻訳しました。

> DAM Auto’s console prompts, warnings and error messages were translated from Chinese into English and Japanese using AI.
