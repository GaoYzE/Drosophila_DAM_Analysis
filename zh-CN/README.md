### DAM Auto

DAM Auto 是一套用于分析果蝇活动与睡眠的 R 脚本。导入果蝇活动监测系统（DAM）生成的 TXT 文件后，即可完成从数据筛选、统计分析到科研绘图的整个流程。

- **无需重复筛选**，一次保存的分组和通道名单可用于多项分析。
- **自动统计分析**，计算 12 项行为指标并进行组间比较。
- **灵活绘图**，支持多种图表样式，可直接利用已有结果重新绘图。
- **数据自动导出**，支持 Excel 和 CSV 格式，方便进一步分析。

准备好果蝇活动监测系统（DAM）每分钟记录一次的 Monitor TXT 文件。八个脚本均可单独运行。下面先介绍四个基础模块。初次使用时，建议先检查各通道的记录，再选择要绘制的曲线或比较的行为指标。

## 使用方法

建议使用 R 4.1 或更新版本。首次使用时，在 RStudio 的 Console 中运行以下命令安装所需的包。

~~~r
install.packages(c("ggplot2", "ggetho", "ggprism", "patchwork", "openxlsx", "signal", "jsonlite", "zip"))
~~~

在 RStudio 中用 UTF-8 打开 `R` 文件夹里的 `actgraph_auto.R`，点击 **Source**，然后在 Console 输入 `actgraph_auto()` 并按回车。运行其他脚本时，按下表选择对应的文件和命令。

| 文件 | 命令 | 用途 |
|---|---|---|
| [actgraph_auto.R](R/actgraph_auto.R) | `actgraph_auto()` | 检查通道、查看总活动数，保存排除名单 |
| [ld_auto.R](R/ld_auto.R) | `ld_auto()` | 按相同时间点汇总多个明暗周期（LD）的记录，绘制 24 小时平均活动与睡眠曲线 |
| [continuous_auto.R](R/continuous_auto.R) | `continuous_auto()` | 绘制明暗周期（LD）和恒暗条件（DD）下连续多日的活动与睡眠曲线 |
| [dam_auto.R](R/dam_auto.R) | `dam_auto()` | 计算每只果蝇的 12 项行为指标，进行组间比较并作图 |

## 节律与峰时

| 脚本 | 使用说明 |
|---|---|
| [fourier_auto.R](R/fourier_auto.R) | [选择 DD 日期，估计周期和节律强度](Rhythm.md) |
| [wplot_auto.R](R/wplot_auto.R) | [按人工名单或 Fourier 名单绘制双绘图](Rhythm.md) |
| [ld_peak_auto.R](R/ld_peak_auto.R) | [查看 LD 早晚峰与组平均](LD_Peak.md) |
| [dd_phase_auto.R](R/dd_phase_auto.R) | [查看 DD 相位和复核记录](DD_Phase.md) |

## 筛选一次，多次使用

1. 运行 `actgraph_auto()`，选择一个 Monitor TXT，核对组名、灯控时间和分析日期。
2. 查看通道图和 `Channel_review.csv`。图的纵轴固定为 0–50，超过上限的部分仍计入总活动数。连续零计数只能用于复核，无法单独确定死亡时间。
3. 按原始通道号输入排除名单，例如 `3,5,8-10`。输入 `0` 保留全部。最后输入 **Y** 并回车，保存 `Channel_selection.csv`。直接回车会采用默认的 **S**，仅保存图和复核表。
4. 复用筛选名单时，在第一个弹窗中手动选择需要的 `Channel_selection.csv`。名单应放在原始 TXT 所在目录或其一级子目录。多个 QC 文件夹可以同时保留。若要重新手动分组，请选择 Monitor TXT。

分析日期需要另行确认。若选择的时间超出之前复核过的范围，请核对新增日期的通道情况。

## 结果与重画

- **LD 平均曲线**先对每只果蝇在不同日期同一 ZT 的值求平均，再以果蝇为单位计算组均值和 SEM。`LD_bins.csv` 可用于重画。
- **连续曲线**中的 DD 背景按之前的灯控时间划分参考昼夜，实际始终恒暗。重画时选择 `Continuous_activity.csv`，同目录下保留 `Continuous_sleep.csv`、`Continuous_info.csv` 和 `Continuous_settings.csv`。
- **行为指标**的两组比较默认按每个时段、每个指标的 F 检验结果选择 Welch 或 Student 双侧 t 检验。三组及以上使用单因素方差分析和 Tukey HSD 多重比较。这些检验以独立样本为前提。重画选择 `Individuals.csv`。
- **Legacy 文件夹**中的部分零计数可能来自仪器异常。判断果蝇是否静止前，请先核对相应时段的仪器状态。

> DAM Auto 英文版和日文版的控制台提示、警告和错误信息均由 AI 从中文翻译而来。
