# DAM Auto
### 中文

DAM Auto 是一套用于分析果蝇活动与睡眠的 R 脚本。导入果蝇活动监测系统（DAM）生成的 TXT 文件后，即可完成从数据筛选、统计分析到科研绘图的整个流程。

- **无需重复筛选**，一次保存的分组和通道名单可用于多项分析。
- **自动统计分析**，计算 12 项行为指标并进行组间比较。
- **灵活绘图**，支持多种图表样式，可直接利用已有结果重新绘图。
- **数据自动导出**，支持 Excel 和 CSV 格式，方便进一步分析。

[中文使用指南](zh-CN/README.md) · [日本語ガイド](ja/README.md) · [English guide](en/README.md)

### 日本語

DAM Auto は、ショウジョウバエの活動量と睡眠を解析するための R スクリプト集です。活動量モニター（DAM）が出力した TXT ファイルを読み込み、解析に使うデータの選別から統計解析、論文用のグラフ作成まで行えます。

- **チャンネルの選別は一度で完了**。保存した群分けとチャンネルの一覧を複数の解析で使えます。
- **統計解析を自動化**。12の行動指標を算出し、群間比較を行います。
- **グラフの種類や体裁を選択**。保存した解析結果からグラフを描き直すこともできます。
- **結果を自動で保存**。Excel と CSV の両形式で出力されるので、追加の解析にも使えます。

### English

DAM Auto is a set of R scripts for analysing activity and sleep in fruit flies. Import TXT files from a Drosophila Activity Monitor (DAM) to select channels, run statistical analyses and create publication-quality figures.

- **Review channels once.** Reuse saved group assignments and channel selections across analyses.
- **Automate statistical analysis.** Calculate 12 behavioural measures and compare them across groups.
- **Customise figures.** Choose from several plot styles and redraw figures from saved results.
- **Export results automatically.** Get both Excel and CSV files for further analysis.

### 脚本 / スクリプト / Scripts

| 函数 / 関数 / Function | 中文 | 日本語 | English |
|---|---|---|---|
| `actgraph_auto()` | [通道检查](zh-CN/R/actgraph_auto.R) | [チャンネルの確認](ja/R/actgraph_auto.R) | [Channel review](en/R/actgraph_auto.R) |
| `ld_auto()` | [多日 LD 平均曲线](zh-CN/R/ld_auto.R) | [LD 条件下の日内変動](ja/R/ld_auto.R) | [Mean LD profiles](en/R/ld_auto.R) |
| `continuous_auto()` | [连续活动与睡眠曲线](zh-CN/R/continuous_auto.R) | [活動量と睡眠時間の連続記録](ja/R/continuous_auto.R) | [Continuous activity and sleep](en/R/continuous_auto.R) |
| `dam_auto()` | [行为指标与统计](zh-CN/R/dam_auto.R) | [行動指標と統計解析](ja/R/dam_auto.R) | [Behavioural measures and statistics](en/R/dam_auto.R) |
| `fourier_auto()` | [DD 截取、周期与强度](zh-CN/R/fourier_auto.R) | — | — |
| `wplot_auto()` | [单通道与组平均双绘图](zh-CN/R/wplot_auto.R) | — | — |
| `ld_peak_auto()` | [LD 早晚峰与活动上升时长](zh-CN/R/ld_peak_auto.R) | — | — |
| `dd_phase_auto()` | [DD 相位追踪与人工复核](zh-CN/R/dd_phase_auto.R) | — | — |

中文目录提供 8 个模块。日语和英语目录各有 4 个基础模块。详见[版本与使用顺序](MODULES.md)。

中国語版には全 8 モジュールが含まれています。日本語版と英語版では、基本の 4 モジュールを利用できます。

All eight modules are available in Chinese. The four core modules are also available in Japanese and English.

### 语言选择 / 言語の選択 / Choosing a language

在 `zh-CN/R`、`ja/R` 或 `en/R` 中选择对应语言的脚本。切换语言时，建议在 RStudio 中选择 **Session → Restart R**，再加载脚本。

使いたい言語のフォルダー（`zh-CN/R`、`ja/R`、`en/R`）からスクリプトを読み込んでください。言語を切り替えるときは、RStudio の **Session → Restart R** で R を再起動してから読み込んでください。

Load scripts from `zh-CN/R`, `ja/R` or `en/R` for Chinese, Japanese or English. To switch languages, choose **Session → Restart R** in RStudio before loading the scripts.

> DAM Auto 英文版和日文版的控制台提示、警告和错误信息均由 AI 从中文翻译而来。

> DAM Auto の英語版と日本語版でコンソールに表示される案内や警告、エラーメッセージは、AI を使って中国語から翻訳しました。

> DAM Auto’s console prompts, warnings and error messages were translated from Chinese into English and Japanese using AI.

## 版本说明

本仓库收录独立 R 脚本及使用文档。实验记录、分析结果和统一前端预览单独保存。本次备份未指定开源许可证。
