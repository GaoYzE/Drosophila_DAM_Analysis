# Drosophila DAM analysis

[中文说明](zh-CN/README.md) · [English guide](en/README.md) · [日本語の手引き](ja/README.md)

Four standalone R scripts for reviewing activity monitor channels, plotting activity and sleep, and comparing behavioural measures across groups. Based on the lab’s 1.8.1 release.

| Function | 中文 | English | 日本語 |
|---|---|---|---|
| `actgraph_auto()` | [通道检查](zh-CN/R/actgraph_auto.R) | [Channel review](en/R/actgraph_auto.R) | [チャンネルの確認](ja/R/actgraph_auto.R) |
| `ld_auto()` | [多日 LD 平均曲线](zh-CN/R/ld_auto.R) | [Mean LD profiles](en/R/ld_auto.R) | [LD 条件下の日内変動](ja/R/ld_auto.R) |
| `continuous_auto()` | [连续活动与睡眠曲线](zh-CN/R/continuous_auto.R) | [Continuous activity and sleep](en/R/continuous_auto.R) | [活動量と睡眠時間の連続記録](ja/R/continuous_auto.R) |
| `dam_auto()` | [行为指标与统计](zh-CN/R/dam_auto.R) | [Behavioural measures and statistics](en/R/dam_auto.R) | [行動指標と統計解析](ja/R/dam_auto.R) |

> DAM Auto 英文版和日文版的控制台提示、警告和错误信息均由 AI 从中文翻译而来。

从一个语言文件夹加载脚本。控制台提示、注释和使用说明使用该文件夹的语言。切换语言时，建议先在 RStudio 中选择 **Session → Restart R**，再加载目标脚本。三版使用相同的分析方法和导出格式。部分工作表名称、文件内说明及 Legacy 内容保留原文。R、RStudio 和第三方包的提示由各自的语言设置决定。

> DAM Auto’s console prompts, warnings and error messages were translated from Chinese into English and Japanese using AI.

Load the scripts from one language folder. The folder determines the language of the prompts, comments and guide. To switch languages, choose **Session → Restart R** in RStudio and source the scripts from the new folder. All editions use the same calculations and export formats. Some worksheet names, notes in exported files and legacy text retain their original wording. Messages from R, RStudio and other packages follow their own language settings.

> DAM Auto の英語版と日本語版でコンソールに表示される案内や警告、エラーメッセージは、AI を使って中国語から翻訳しました。

使いたい言語のフォルダーからスクリプトを読み込んでください。コンソールの案内、コードのコメント、手引きはその言語で表示されます。言語を切り替えるときは、RStudio の **Session → Restart R** で R を再起動し、切り替え先のスクリプトを読み込んでください。解析方法と出力形式は3言語で共通です。一部のシート名や出力ファイル内の説明、従来形式の表記は元のままです。R、RStudio、各パッケージのメッセージはそれぞれの言語設定に従います。

## Repository contents

This repository contains scripts and documentation only. The scripts retain the lab’s original file fingerprints, example group names and channel exclusion presets. Review those details before making the repository public.
