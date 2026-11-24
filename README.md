# HongKong Rental Business Analysis

使用一份源文件和一份报告：

- [Price_analysis_report.Rmd](Price_analysis_report.Rmd)：完整数据处理、模型训练、评价、可视化与文字分析。
- [Price_analysis_report.html](Price_analysis_report.html)：统一阅读版，图片和完整 Rmd 源码内嵌；分享时只需这一个 HTML 文件，源码可从报告中下载。

## 运行

在本项目目录执行：

```r
rmarkdown::render("Price_analysis_report.Rmd")
```

或在 RStudio 打开该 Rmd 后点击 Knit。需要 `rmarkdown`、`knitr`、`rpart`、`ranger`、`ggplot2`、`xgboost`。输入为 `Cleaned_data` 中的清洗数据和现成 NLP 交接数据，不调用任何 LLM。一次运行依次完成基础三模型、NLP 属性检验、XGBoost 优化和四模型加权融合。

## 内容与结果

报告面向香港短租房源运营团队，解释挂牌价格与可观察属性的关系，并建立同类房源定价参照。最终比较模型 1 多元线性回归、2 回归树、3 随机森林、4 XGBoost 和 5 加权融合；包含统一样本的横排散点图、残差图、指标比较、分房型审计、业务解释、局限和完整参考文献链接。

当前融合测试 R² 为 **0.7933**，MAE 为 **132.61 港元**，RMSE 为 **234.26 港元**。权重只用验证集确定，四模型权重依次约为 **1.47%、1.00%、19.85%、77.68%**。结果是挂牌价参照，不能直接解释为最优收入价格，仍需新时间快照及实际经营试点验证。

已移除历史 SVR、神经网络、ExtraTrees 和旧融合测试脚本及结果；当前只保留四个基模型和最终融合。

模型、预测 CSV 和 PNG/PDF 图表保存在 `ML_price_outputs/`。旧版 Rmd、HTML 和 README 集中存于 `archive/legacy_backup_2026-11-18.zip`，仅作历史备份，不再是运行入口。

## 整理后的目录

- `Price_analysis_report.Rmd` / `.html`：唯一报告入口。
- `Cleaned_data/`：四份原始清洗 CSV 与最终流程必需的 NLP 数据。
- `ML_price_outputs/`：统一报告最新运行生成的模型、参数搜索、审计和图表；`final_ensemble/` 为最终五版本结果。
- `docs/`：项目要求和研究方案。
- `archive/legacy_backup_2026-11-18.zip`：仅用于恢复的旧版本压缩备份，不参与运行。
- `archive/cleanup_manifest.csv`：已归档文件及 SHA-256 校验清单。

参数搜索、分组误差及验证预测是当前模型选择和审计依据，因此保留；它们不属于过期测试垃圾。

## GitHub repository

This private repository contains the current R Markdown report, rendered reports, required input data and evaluation results. Run `rmarkdown::render("Price_analysis_report.Rmd")` from the repository root to regenerate fitted models. Model RDS files under `ML_price_outputs/`, temporary files and historical ZIP archives are excluded; the required NLP input RDS remains included. Local archive links describe the working-copy backup and are not part of this repository.

The calendar CSV is stored losslessly as `Cleaned_data/clean_calendar.csv.gz`. The Rmd reads it automatically when the uncompressed CSV is absent.
