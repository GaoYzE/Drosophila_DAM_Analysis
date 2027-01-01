# DAM Auto 模块与版本

本次整理移除了特定实验的文件指纹、组名和排除名单预设。直接读取原始 TXT 时请核对分组与通道。已有筛选结果时，选择对应的 Channel_selection.csv 即可沿用。名单与原文件的一致性校验保留。

| 模块与入口 | 版本 | 操作 |
|---|---|---|
| [actgraph_auto()](zh-CN/R/actgraph_auto.R) | 1.1 | 检查 32 个通道，确认后按 Y 保存通道名单 |
| [ld_auto()](zh-CN/R/ld_auto.R) | 1.8 | 按 ZT 计算多日平均活动和睡眠 |
| [continuous_auto()](zh-CN/R/continuous_auto.R) | 1.8 | 绘制连续 LD、DD 时序曲线 |
| [dam_auto()](zh-CN/R/dam_auto.R) | 1.8 | 计算全天、明期、暗期的 12 项指标与组间差异 |
| [fourier_auto()](zh-CN/R/fourier_auto.R) | 1.1 | 内含分段截取，计算 DD 周期与强度 |
| [wplot_auto()](zh-CN/R/wplot_auto.R) | 1.3 | 绘制组平均及通道双绘合图 |
| [ld_peak_auto()](zh-CN/R/ld_peak_auto.R) | 1.2 | LD 组平均与单通道早晚峰，支持多种找峰方法 |
| [dd_phase_auto()](zh-CN/R/dd_phase_auto.R) | 0.3 研究试用版 | DD 组平均与单通道相位、逐日追踪、人工复核 |

版本号沿用各脚本的标注。基础四项来自 1.8.1 合集的独立脚本版。使用多个 QC 文件夹时，手动选择本次名单。

## 常用操作

在 RStudio 以 UTF-8 打开脚本，点 **Source** 后在控制台输入上表中的函数名和括号。首次配置见[中文指南](zh-CN/README.md)。

- 通道检查后，按需要选择 LD 平均曲线、连续曲线或行为指标。每个模块可以单独使用。
- 需要按 DD 节律强度筛选时，先运行 Fourier，再把 Fourier_selection.csv 交给 Wplot 或 DD Phase。计算强度和绘图可以选择不同的日期范围。
- LD 早晚峰使用 LD 名单。组平均先平均同步活动再找峰。统计检验以个体为单位。不要把多个日期当作多只果蝇。
- 旧格式输出仍由各脚本生成。不要把 Monitor 原始记录、名单、Legacy、Excel 或内嵌实验数据的网页放进公开仓库。

## 依赖与核对

建议使用 R 4.4 或更新版本。脚本调用已安装的 R 包，压缩包不含第三方包的安装文件。依赖列表见中文指南。各模块的算法、参数和参考资料见脚本注释及随附说明。

SHA256SUMS 记录每个 R 文件的校验值。校验压缩包中的原文件时可在解压目录运行 `sha256sum -c SHA256SUMS`。换行符转换也会改变校验值。
