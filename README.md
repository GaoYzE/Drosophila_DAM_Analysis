# DAM Auto

[中文说明](zh-CN/README.md) · [日本語ガイド](ja/README.md) · [English guide](en/README.md)

**中文**  
DAM Auto 基于实验室的 v1.8.1 版本开发，包含四个可独立运行的 R 脚本。你可以用它检查果蝇活动监测系统（DAM）各通道的记录，绘制活动与睡眠曲线，并比较各组的行为指标。

**日本語**  
DAM Auto は、研究室で使用してきた v1.8.1 をもとに開発した4本の R スクリプトからなり、それぞれ単独で実行できます。ショウジョウバエの活動量モニター（DAM）の記録をチャンネルごとに確認したり、活動量と睡眠時間の推移をグラフにしたり、行動指標を群間で比較したりできます。

**English**  
DAM Auto is based on the lab’s v1.8.1 release. It includes four standalone R scripts for reviewing recordings from individual Drosophila Activity Monitor (DAM) channels, plotting activity and sleep over time, and comparing behavioural measures across groups.

| 函数 / 関数 / Function | 中文 | 日本語 | English |
|---|---|---|---|
| `actgraph_auto()` | [通道检查](zh-CN/R/actgraph_auto.R) | [チャンネルの確認](ja/R/actgraph_auto.R) | [Channel review](en/R/actgraph_auto.R) |
| `ld_auto()` | [多日 LD 平均曲线](zh-CN/R/ld_auto.R) | [LD 条件下の日内変動](ja/R/ld_auto.R) | [Mean LD profiles](en/R/ld_auto.R) |
| `continuous_auto()` | [连续活动与睡眠曲线](zh-CN/R/continuous_auto.R) | [活動量と睡眠時間の連続記録](ja/R/continuous_auto.R) | [Continuous activity and sleep](en/R/continuous_auto.R) |
| `dam_auto()` | [行为指标与统计](zh-CN/R/dam_auto.R) | [行動指標と統計解析](ja/R/dam_auto.R) | [Behavioural measures and statistics](en/R/dam_auto.R) |

## 语言选择 / 言語の選択 / Choosing a language

> DAM Auto 英文版和日文版的控制台提示、警告和错误信息均由 AI 从中文翻译而来。

从一个语言文件夹加载脚本。控制台提示、注释和使用说明使用该文件夹的语言。切换语言时，建议先在 RStudio 中选择 **Session → Restart R**，再加载目标脚本。三版使用相同的分析方法和导出格式。部分工作表名称、文件内说明及 Legacy 内容保留原文。R、RStudio 和第三方包的提示由各自的语言设置决定。

> DAM Auto の英語版と日本語版でコンソールに表示される案内や警告、エラーメッセージは、AI を使って中国語から翻訳しました。

使いたい言語のフォルダーからスクリプトを読み込んでください。コンソールの案内、コードのコメント、手引きはその言語で表示されます。言語を切り替えるときは、RStudio の **Session → Restart R** で R を再起動し、切り替え先のスクリプトを読み込んでください。解析方法と出力形式は3言語で共通です。一部のシート名や出力ファイル内の説明、従来形式の表記は元のままです。R、RStudio、各パッケージのメッセージはそれぞれの言語設定に従います。

> DAM Auto’s console prompts, warnings and error messages were translated from Chinese into English and Japanese using AI.

Load the scripts from one language folder. The folder determines the language of the prompts, comments and guide. To switch languages, choose **Session → Restart R** in RStudio and source the scripts from the new folder. All editions use the same calculations and export formats. Some worksheet names, notes in exported files and legacy text retain their original wording. Messages from R, RStudio and other packages follow their own language settings.

## 仓库内容 / リポジトリの内容 / Repository contents

仓库仅包含脚本和说明文档。脚本保留了实验室原有的文件指纹、示例组名和预设的通道排除名单。公开仓库前，请先核对这些信息。

このリポジトリにはスクリプトと説明文書のみが含まれています。スクリプトには、研究室で使用していたファイルの識別情報、グループ名の例、除外するチャンネルの初期設定が残っています。リポジトリを公開する前に、これらの内容をご確認ください。

This repository contains scripts and documentation only. The scripts retain the lab’s original file fingerprints, example group names and channel exclusion presets. Review those details before making the repository public.
