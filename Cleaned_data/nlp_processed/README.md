# 最终报告所需的 NLP 数据

本目录保留已处理数据，不调用 LLM。

- outputs/LLM_listing_features.csv：房源级 NLP 属性。
- outputs/LLM_review_labels.csv：评论级标签。
- outputs/LLM_input.rds：评论 ID、房源 ID 和日期映射。
- outputs/LLM_listing_assignment.csv：房源、房东与样本划分核验。
- data/source_project/Cleaned_data/clean_listings.csv：源数据价格一致性核验。
- LLM_protocol.txt、LLM_quality_review.md、LLM_system_prompt.txt：生成规则和质量说明。

旧运行脚本、重复数据和旧模型评价已归档到项目 archive/legacy_backup_2026-11-18.zip。主入口只有项目根目录 Price_analysis_report.Rmd。
