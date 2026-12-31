# 果蝇 DAM 活动与睡眠分析

这四个独立脚本适用于每分钟记录一次的 DAM 数据。保留 v1.8.1 的计算、绘图、手动选择通道名单和 Legacy 导出方式。文件名与调用命令统一使用 `_auto` 后缀。

> DAM Auto 英文版和日文版的控制台提示、警告和错误信息均由 AI 从中文翻译而来。

## 使用方法

在 RStudio 中用 UTF-8 打开对应的 R 文件，点击 **Source**，再到 Console 输入命令。建议使用 R 4.1 或更新版本。

| 文件 | 命令 | 用途 |
|---|---|---|
| [actgraph_auto.R](R/actgraph_auto.R) | `actgraph_auto()` | 检查通道、查看总活动数，保存排除名单 |
| [ld_auto.R](R/ld_auto.R) | `ld_auto()` | 将多个 LD 日的活动和睡眠汇总到一张 24 小时曲线图 |
| [continuous_auto.R](R/continuous_auto.R) | `continuous_auto()` | 绘制跨多日的 LD 和 DD 连续活动与睡眠曲线 |
| [dam_auto.R](R/dam_auto.R) | `dam_auto()` | 计算每只果蝇的 12 项行为指标，进行组间比较并作图 |

首次使用时可一次安装所有依赖包。

~~~r
install.packages(c("ggplot2", "ggetho", "ggprism", "patchwork", "openxlsx"))
~~~

## 筛选一次，多次使用

1. 运行 `actgraph_auto()`，选择一个 Monitor TXT，核对组名、灯控时间和分析日期。
2. 查看通道图和 `Channel_review.csv`。图的纵轴固定为 0–50，超过上限的部分仍计入总活动数。连续零计数只能用于复核，无法单独确定死亡时间。
3. 按原始通道号输入排除名单，例如 `3,5,8-10`。输入 `0` 保留全部。最后输入 **Y** 并回车，保存 `Channel_selection.csv`。直接回车会采用默认的 **S**，仅保存图和复核表。
4. 运行其余三个分析脚本时，在第一个弹窗中手动选择需要的 `Channel_selection.csv`。名单应放在原始 TXT 所在目录或其一级子目录。多个 QC 文件夹可以同时保留。若要重新手动分组，请选择 Monitor TXT。

分析日期需要另行确认。若选择的时间超出之前复核过的范围，请核对新增日期的通道情况。

## 结果与重画

- **LD 平均曲线**先对每只果蝇在不同日期同一 ZT 的值求平均，再以果蝇为单位计算组均值和 SEM。`LD_bins.csv` 可用于重画。
- **连续曲线**中的 DD 背景按之前的灯控时间划分参考昼夜，实际始终恒暗。重画时选择 `Continuous_activity.csv`，同目录下保留 `Continuous_sleep.csv`、`Continuous_info.csv` 和 `Continuous_settings.csv`。
- **行为指标**的两组比较默认按每个时段、每个指标的 F 检验结果选择 Welch 或 Student 双侧 t 检验。三组及以上使用单因素方差分析和 Tukey HSD 多重比较。这些检验以独立样本为前提。重画选择 `Individuals.csv`。
- **Legacy** 在从原始 TXT 分析时保留旧格式结果。旧表中有些零可能来自仪器异常，判断静止前请核对状态记录。
