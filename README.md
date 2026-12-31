# Drosophila DAM analysis

[中文说明](zh-CN/README.md) · [English guide](en/README.md) · [日本語の手引き](ja/README.md)

Four standalone R scripts for reviewing activity monitor channels, plotting activity and sleep, and comparing behavioural measures across groups. Based on the lab’s 1.8.1 release.

| Function | 中文注释 | English comments | 日本語コメント |
|---|---|---|---|
| `actgraph_auto()` | [通道检查](zh-CN/R/actgraph_auto.R) | [Channel review](en/R/actgraph_auto.R) | [チャンネルの確認](ja/R/actgraph_auto.R) |
| `ld_auto()` | [多日 LD 平均曲线](zh-CN/R/ld_auto.R) | [Mean LD profiles](en/R/ld_auto.R) | [LD 条件下の日内変動](ja/R/ld_auto.R) |
| `continuous_auto()` | [连续活动与睡眠曲线](zh-CN/R/continuous_auto.R) | [Continuous activity and sleep](en/R/continuous_auto.R) | [活動量と睡眠時間の連続記録](ja/R/continuous_auto.R) |
| `dam_auto()` | [行为指标与统计](zh-CN/R/dam_auto.R) | [Behavioural measures and statistics](en/R/dam_auto.R) | [行動指標と統計解析](ja/R/dam_auto.R) |

选择一份语言版本即可。三个版本只有源代码注释和使用说明的语言不同。控制台仍显示中文，数据处理和输出格式相同。

Choose one language folder. Only the comments and guides differ. The console prompts remain in Chinese. All three editions use the same calculations and output formats.

利用する言語のフォルダーを1つ選んでください。言語によって異なるのはソースコードのコメントと手引きだけです。コンソールの表示は中国語で、計算方法と出力形式は3言語版で共通です。

## Repository contents

This repository contains scripts and documentation only. The scripts retain the lab’s original file fingerprints, example group names and channel exclusion presets. Review those details before making the repository public.
