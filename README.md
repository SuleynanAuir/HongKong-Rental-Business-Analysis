# HongKong Rental Business Analysis

This project consists of a single source file and a corresponding report:

- [Price_analysis_report.Rmd](Price_analysis_report.Rmd): Contains the complete workflow, including data processing, model training, evaluation, visualization, and textual analysis.
- [Price_analysis_report.html](Price_analysis_report.html): A consolidated, readable version with embedded visualizations and the full Rmd source code. This single HTML file is all that is needed for sharing; the source code can be downloaded directly from the report.

## Execution

Run the following command within the project directory:

```r
rmarkdown::render("Price_analysis_report.Rmd")
```

Alternatively, open the Rmd file in RStudio and click "Knit." The project requires the following packages: `rmarkdown`, `knitr`, `rpart`, `ranger`, `ggplot2`, and `xgboost`. It utilizes cleaned data (from the `Cleaned_data` directory) and pre-processed NLP features; no Large Language Models (LLMs) are called. A single execution covers the training of three baseline models, NLP attribute validation, XGBoost optimization, and the creation of a weighted ensemble of four models.

## Content and Results

Designed for the operations team managing short-term rental listings in Hong Kong, this report explores the relationship between listing prices and observable property attributes, providing a pricing benchmark for similar listings. It compares five approaches: (1) Multiple Linear Regression, (2) Regression Trees, (3) Random Forest, (4) XGBoost, and (5) a weighted ensemble. The report includes side-by-side scatter plots, residual plots, performance metric comparisons, audits by property type, business-oriented insights, limitations, and a comprehensive list of references.

The current ensemble model achieves an R² of **0.7933**, an MAE of **132.61 HKD**, and an RMSE of **234.26 HKD**. Model weights were determined exclusively using a validation set, resulting in the following distribution: **1.47%** (Model 1), **1.00%** (Model 2), **19.85%** (Model 3), and **77.68%** (Model 4). These results serve as a reference for listing prices rather than an "optimal revenue-maximizing" price; further validation—using fresh data snapshots and real-world operational pilots—is recommended. Historical SVR, neural network, and ExtraTrees models, along with legacy ensemble test scripts and their results, have been removed. The project now retains only the four base models and the final ensemble.

Models, prediction CSV files, and PNG/PDF charts are stored in `ML_price_outputs/`. Legacy Rmd files, HTML reports, and README documents have been consolidated into `archive/legacy_backup_2026-11-18.zip`; this serves solely as a historical backup and is no longer used for executing the analysis.

## Organized Directory Structure

- `Price_analysis_report.Rmd` / `.html`: The primary entry point for the report.
- `Cleaned_data/`: Contains the four cleaned raw CSV files and the NLP data required for the final pipeline.
- `ML_price_outputs/`: Stores the latest models, hyperparameter search results, audit logs, and charts generated for the report; `final_ensemble/` contains the results for the final five versions.
- `docs/`: Project requirements and research proposals.
- `archive/legacy_backup_2026-11-18.zip`: A compressed backup of older versions, intended for recovery purposes only; not used in the current execution.
- `archive/cleanup_manifest.csv`: A manifest of archived files, including their SHA-256 checksums.

Hyperparameter search results, grouped error analyses, and validation predictions are retained, as they form the basis for current model selection and auditing; they are not considered obsolete test artifacts.

## GitHub Repository

This private repository contains the current R Markdown report, rendered reports, necessary input data, and evaluation results. Execute `rmarkdown::render("Price_analysis_report.Rmd")` from the repository root to regenerate the fitted models. Model RDS files (located in `ML_price_outputs/`), temporary files, and historical ZIP archives are excluded from the repository; however, the required NLP input RDS file is included. Local archive links refer to backups of the working copy and are not part of this repository.

The calendar CSV is stored in a lossless, compressed format as `Cleaned_data/clean_calendar.csv.gz`. The Rmd file automatically reads this file if the uncompressed CSV is not present.
