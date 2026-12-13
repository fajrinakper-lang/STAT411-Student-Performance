# Early Identification of Students at Risk of Failing Mathematics
**STAT 411 – Statistical Data Mining · Term Project (METU, Fall 2026)**

A complete statistical data-mining pipeline on the [UCI Student Performance dataset](https://archive.ics.uci.edu/dataset/320/student+performance) (mathematics course, 395 students): tidying → EDA → missing-data analysis & MICE imputation → confirmatory tests → feature engineering/selection → PCA, t-SNE, UMAP → logistic, ridge, lasso, elastic-net models with SMOTE / ROSE / cost-sensitive learning.

**Target:** `fail` (final grade G3 < 10) vs `pass` — 130 / 265 (imbalanced).
Period grades G1/G2 are excluded as predictors (early-warning setting, avoids target leakage).

## Key results
| | Test AUC | Sensitivity | F1 |
|---|---|---|---|
| Logistic, raw features | 0.729 | 0.344 | 0.431 |
| Logistic, stepwise (engineered) | 0.748 | 0.406 | 0.520 |
| Ridge | 0.758 | 0.375 | 0.462 |
| Logistic + SMOTE | 0.761 | **0.719** | **0.657** |
| Elastic net + cost-sensitive | **0.768** | 0.688 | 0.638 |

* Little's test rejected MCAR (p = 0.0014); indicator models recovered all planted MAR mechanisms.
* MICE (fitted on training rows only) preserved every distribution (KS p ≥ 0.97).
* Box–Tidwell exposed a U-shaped absence effect → `zero_abs` + `log_abs` restored linearity of the logit.
* Strongest risk factor: past failures (OR 2.8 per failure).

## Repository structure
```
R/00_setup.R                       packages, helpers (Little's MCAR test, Hosmer–Lemeshow, metrics)
R/01_data_cleaning_missingness.R   variable selection, tidying, injection of 5.74 % MCAR/MAR missingness
R/02_eda_missingness_analysis.R    EDA before imputation, association measures, missingness mechanism
R/03_split_imputation.R            stratified split, MICE (leakage-safe) vs k-NN, distribution checks
R/04_confirmatory_analysis.R       assumption-checked parametric / non-parametric tests
R/05_features_dimred.R             feature engineering, filter/wrapper/embedded selection, PCA, t-SNE, UMAP
R/06_modeling.R                    CV-tuned logistic / regularized / balanced models, diagnostics, coefficients
R/run_all.R                        runs everything in order
data/                              raw data, data with injected missingness, imputed data
figures/                           all figures (+ interactive_G1_G3.html, plotly)
output/                            all result tables (.csv)
report/                            IEEE-format report (.docx / .pdf) and its generator
```

## Reproduce
```bash
Rscript R/run_all.R        # ~3 min, seed 411
```
MICE and k-NN draws change between package versions, so `data/frozen/` stores the exact
train/test split, the 5 MICE + k-NN completed datasets and the t-SNE/UMAP coordinates used in the report. With
`FROZEN <- TRUE` (default, in `R/03_split_imputation.R`) every result matches the report.
Set `FROZEN <- FALSE` to redo the imputation (results then vary slightly with package versions).
Original environment: R 4.3.3, mice 3.16.0, VIM 6.2.2, caret 6.0-94, glmnet 4.1-8, themis 1.0.2.
R ≥ 4.3 with: mice, VIM, vcd, car, MASS, caret, glmnet, pROC, rstatix, effectsize, Rtsne, uwot, themis, ROSE, psych, corrplot, GGally, lmtest, nortest, patchwork, plotly, dplyr, tidyr, ggplot2.

## AI usage
ChatGPT,Claude were used as a supplementary tool to ve-rify the correctness of the R code and to review the imple-mentation of statistical tests. It was also used to clarify statistical methods and confirm the appropriateness of cer-tain analytical procedures. The coding, analysis, interpreta-tion of results, and report writing were primarily carried out by the author, who takes full responsibility for the content.

## Data citation
P. Cortez and A. Silva, "Using data mining to predict secondary school student performance," FUBUTEC 2008.
