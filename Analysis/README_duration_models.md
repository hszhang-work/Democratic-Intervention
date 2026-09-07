# 新版 Duration 模型代码

本模块只读取已经生成的 `crisis_dyad_duration`，不重建、不覆盖它，也不修改现有数据构建文件。

## 运行方法

在 Democratic-Intervention 的 R project 中，先运行你现有的数据构建部分，再运行：

```r
source(here::here("Analysis", "duration_models_updated.R"))
duration_results <- run_duration_models(crisis_dyad_duration)
```

默认结果目录是 `here::here("Output")` 下的独立运行子文件夹。每次使用新文件夹，避免失败模型遗留的旧图被误认为本次结果。函数结束时会打印具体位置，也可以查看：

```r
duration_results$output_dir
duration_results$model_status
```

如果在 R Markdown 中还要显示所有图和样本表，把模型部分替换为以下 child chunk。它读取另附的模型附录文件，不需要同时再调用上面的两行，否则会重复运行。

````r
```{r child=here::here("Analysis", "duration_models_appendix.Rmd")}
```
````

依赖：`dplyr`、`survival`、`sandwich`、`ggplot2`、`scales`、`here`；R Markdown 附录另需 `knitr`。模块不会自动安装软件包。

## 模型与图

五个核心解释变量分别是 `regime_intervener`、`v2xnp_pres`、`v2xcl_rol`、`v2x_polyarchy`、`v2x_freexp`，每个分别进入模型，不同时放入五个指标。

| 模型组 | 每组模型数 | 主要设定 | 图 |
|---|---:|---|---|
| 离散时间主效应 | 5 | logit，三次时间多项式 | 系数表 |
| 离散时间军费交互 | 5 | 核心变量 × `milex_int` | Figure 21–25 |
| 离散时间联盟交互 | 5 | 核心变量 × `ties_to_both` | Figure 26–30，仅点和区间 |
| 离散时间时间交互 | 5 | probit，核心变量 × 时间，三次时间基准项 | Figure 31–35，曲线和区间 |
| Cox PH 主效应 | 5 | 实际日期的 gap time | 系数表、PH 检验 |
| Cox PH 军费交互 | 5 | 核心变量 × `milex_int` | Cox Figure 21–25 |
| Cox PH 联盟交互 | 5 | 核心变量 × `ties_to_both` | Cox Figure 26–30，仅点和区间 |
| 扩展 Cox 时间交互 | 5 | `tt(x) = x * t`，放宽核心变量的 PH 假设 | 补充系数表 |

默认共 40 个模型、25 张主图。不能估计或明显不收敛的模型会记录失败，不用旧结果替代，也不会静默删除有问题的控制变量后重拟合。

统一控制变量：`regime_diff`、`coldwar`、`milexratio`、`contiguous_intervener`、`contiguous_actors`、`gravcr`、`protrac`。`regime_diff` 按分类变量处理。军费、联盟在不作为交互项时作为加性控制变量。时间交互模型没有军费交互、联盟交互或三重交互。

保留旧版“至少有一个非军事干预者”的分析样本口径，即 `num_of_intervener > 0`。这意味着比较的是“有民主干预者”与“没有民主干预者的干预案例”，不是“有干预”与“无干预”。这只是条件关联分析，没有通过 matching 或其他方法解决干预选择问题。

新面板没有 `milint`、`ties_to_one` 或汇总后的 `v2x_regime_amb`，所以模型不加入这些变量，更不会将它们编造为 0。四个连续指标直接使用你提供的列；没有从其他 V-Dem 指标自动替换。

## 时间与预测含义

**离散时间：保留你的 0–10 编码。** `duration = 0` 表示危机结束所在历年剩余的风险区间，同年复发也保留。0–10 是 11 个历年标签，不能把这 11 个区间直接称为 10 个完整经过年。因此 Figure 21–30 采用导师允许的另一种呈现：在 `duration = 10` 时的条件复发概率。它不是 `1 - S(10)`，也不是连续时间的瞬时 hazard rate。时间曲线同样表示各历年区间的条件概率，区间之间的连线来自时间多项式。

**Cox：以 `next_trg_date - trm_date` 的天数除以 365.25 计算事件时间。** 每个 `dyadnum + combined_crisno` 只留一条 spell 记录；从原面板可观察的最后历年年底、2020-12-31 和 10 个经过年三者取最早删失点。原面板在第 10 个历年标签发生的事件有时实际超过 10 个经过年，此时只在 Cox 模型用表中重新记为删失，原面板不改。数量和具体 spell 保存在 `spell_audit.csv`。真正同一天的复发保持时间 0，采用右删失形式 `Surv(time, event)`，不加一年，也不取 `log(0)`。

Cox Figure 21–30 使用 `1 - S(10)`，即十个经过年内的累计复发概率。置信区间由 `survfit()` 计算，同时考虑基准累计风险和系数的不确定性；不是固定基准风险后只模拟回归系数。若某个模型样本在十年没有随访支持，代码不强行外推一张十年图。

**两套主图的纵轴含义不同，不应直接比较数值。** 若以后需要同一时间尺度下的完整一对一比较，需要另建一致的区间定义；本版遵守你不改面板的要求，没有这样重构。

## 推断与风险提示

- spell 标识使用 `dyadnum + combined_crisno`，不使用已经变成 list 的 `crdynum`。标准误和作图区间按 `dyadnum` 聚类，允许同一国家对的多个 spell 及年度记录相关。
- 这种单向聚类仍假定不同国家对之间独立；它不同时处理共享危机或共享国家造成的跨国家对相关性。
- 默认 Cox 是合并 gap-time 风险集并按国家对聚类，不声称精确复现 Beardsley 的 conditional gap-time 分层。`stratify_cox = TRUE` 可按现有完整面板中可见的 spell 次序分层，最高合并为第 5 层，但前面删去的重叠危机无法从面板恢复，不能把这个次序当成完整历史事件次序。
- 每个模型使用自己需要变量的完整样本。程序先检查协变量在 spell 内保持不变，因此缺失会排除整个 spell，不会只删除中间某一年而制造风险区间缺口。不同指标模型的样本可能不同，见 `model_sample_membership.csv`。
- 未匹配或未知的变量不自动填 0。上游已经完成的均值或二元聚合也不会重新计算。
- 连续变量最小值/最大值、军费默认第 5–95 百分位网格、参考控制变量均来自该模型的实际估计样本，并按 spell 去重后计算，不让长 spell 获得更多参考值权重。二元/分类控制变量取众数，连续控制变量取中位数。
- 图是控制变量固定时的预测，不是样本平均处理效应。取极端指标和另一变量组合时仍可能缺乏联合支持，`prediction_support.csv` 保留了高指标/高军费区间的样本数、事件数和美国干预者占比等旧版诊断，不能只看曲线形状。
- `milex_int` 仍按旧版除以 10,000,000。原始单位由 NMC 文件决定，这里不改称为美元或购买力平价军费。`milexratio` 没有另作对数变换。
- 图中为双侧、逐点 95% 区间，不是整条曲线的同时置信带。两条曲线各自的置信区间是否重叠，不等价于两条预测之差的显著性检验。
- `cox_PH_tests.csv` 是标准 Schoenfeld 残差诊断，不将其描述为聚类稳健检验。扩展 Cox 的 `tt()` 正确使用每个风险集的当前时间，绝不是把每个 spell 最后的事件/删失时间乘以解释变量后当作固定协变量。该扩展只放宽核心变量的比例风险限制，不保证其他控制变量都满足 PH。

## 输出文件

- `report.html`：合并展示模型状态、图、系数表和 PH 诊断。
- `figures/`：300 dpi PNG 图。
- `tables/coefficients_cluster_robust.csv`：回归系数、聚类稳健标准误、双侧检验及区间；没有把 probit 系数指数化成不适用的 odds ratio。
- `tables/model_status.csv`、`warnings_and_failures.csv`：拟合、收敛、作图问题。
- `tables/*_predictions.csv`：每张图的预测值及区间。
- `tables/spell_audit.csv`、两种模型分析用表、各模型样本名单及预测参考值。
- `models/fitted_models.rds`：模型及其实际估计样本和协方差矩阵；`settings.rds` 和 `sessionInfo.txt` 保存运行设定和版本。

例如查看单个模型的聚类稳健系数，直接筛选导出的表；`summary(glm对象)` 本身默认不会使用额外计算的聚类协方差。

```r
subset(duration_results$coefficients, model == "dt_time_regime_intervener")
duration_results$models$cox_main_regime_intervener$fit
```

## 上游运行前提

这不是重新审查或修改你的数据构建。这里只记录已实际遇到的运行阻断：你这次粘贴、目前也存在于 `Duration8.Rmd` 的版本注释了 `icb_dyad6` 的创建，但联盟段仍以它为输入，干净 R 会话会报 `object 'icb_dyad6' not found`；此外，`icb_dyad10` 的 `select()` 在最终生成 `coldwar` 前就选择了这列。

模型模块从已经存在且通过检查的 `crisis_dyad_duration` 开始，不能替上游创建这些对象。不要用旧会话中残留的同名对象掩盖这个问题。源文件保持原样。

## 参考依据

Beardsley (2008), “Agreement without Peace?”, 第 730 页解释 Cox 与时间交互，第 733 页及 Figure 3 说明图形采用带三次时间项和时间交互的 probit。Box-Steffensmeier and Jones (2004), *Event History Modeling* 第 5、7、8、10 章分别支持离散时间模型、聚类方差、PH 诊断与重复事件/gap-time 讨论。本版不是论文的数据和模型完全复刻。

R 接口依据：[coxph 官方文档](https://stat.ethz.ch/R-manual/R-devel/library/survival/html/coxph.html)、[survfit.coxph 官方文档](https://stat.ethz.ch/R-manual/R-devel/library/survival/html/survfit.coxph.html)、[vcovCL 官方文档](https://sandwich.r-forge.r-project.org/reference/vcovCL.html)。
