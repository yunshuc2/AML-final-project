# Predicting Hourly Wages in the United States Using Machine Learning

Applied Machine Learning final project. Group members: Yunshu Cao, Yinuo Huang, Siqi Lyu.

The project compares OLS, lasso, ridge regression, a regression tree, random forests, and gradient boosting for predicting log hourly wages in the 2024 CPS. It preserves the proposal's 36,973 training observations, 9,244 test observations, and five supplied cross-validation folds. The primary metric is unweighted test MSE on the log-wage scale; earnings-weighted test metrics are supplementary. Models and tuning parameters are selected using training CV before the test comparison.

## Run in RStudio

1. Open `AML_Wage_Project.Rproj`.
2. Put `cps2024_hourly_wage_clean.csv` in `data/`. This input is not published in this repository.
3. Run `source("setup.R")` once to install any missing R packages locally.
4. Run `source("render.R")` to produce the HTML and PDF paper, or open `wage_project.Rmd` and click Knit.

The first run fits all six model families. Subsequent runs reuse results only when analysis code, input checksums, and package versions match. To refit every model, run `Rscript run_analysis.R --force` in a terminal. `Rscript run_analysis.R` runs the analysis without rendering the paper.

## Files

- `wage_project.Rmd`: paper, executable analysis entry point, figures and tables.
- `R/analysis.R`: sample validation, fixed codebook recoding, five-fold tuning, fitting, evaluation, and diagnostics.
- `setup.R`, `render.R`: dependency setup and rendering.
- `data/occupation_groups.csv`, `data/industry_groups.csv`: explicit grouping definitions.
- `data/category_codes.csv`: categorical labels from the extract dictionary; these contain no person-level records. The local project also retains a copy of the public IPUMS detailed occupation/industry labels for reference.
- `results/model_comparison.csv`, `results/cv_grid_results.csv`: aggregate evaluation and tuning results.
- `references.bib`: sources cited in the paper.
- `export_paper_tables.R`: exports the seven numbered paper tables to `tables/`; run `source("export_paper_tables.R")` after regenerating the analysis if needed.

IDs, weights, duplicate wage columns, derived wage flags, and split/fold columns are excluded from the predictor set. Continuous-variable standardization is learned by glmnet within each training fold. Tree methods use unordered grouped factors; linear models use treatment dummy coding. No additional winsorization or wage trimming is used in primary fitting.

## Data source and scope

Data are 2024 Basic Monthly CPS records downloaded through [IPUMS CPS](https://cps.ipums.org/). The main sample covers hourly-paid workers ages 16–64 with positive valid hourly wages and observed usual weekly hours at the reported hourly rate. It does not represent all U.S. workers. The public outcome is rounded and topcoded; see [HOURWAGE2 documentation](https://cps.ipums.org/cps-action/variables/HOURWAGE2). The 19 industry sectors are an explicit analytical aggregation of Census classification headings; they are not described as an official 19-category CPS recode.

The person-level dataset, individual test predictions, model caches, and local package library are excluded from Git. The full local project includes the input data for reproduction by the group. Obtain any original IPUMS extracts under the applicable IPUMS terms.

## Executed results

Five-fold training CV selects the random forest (MSE 0.107951), closely followed by boosting (0.108140). On the fixed test set, boosting has the lowest MSE (0.108330), followed by the random forest (0.109283) and OLS (0.116521). These are reductions of 7.03% and 6.21% relative to OLS. The paper reports the reversal in the two ensemble rankings and retains the training-based recommendation. Full aggregate results are in `results/model_comparison.csv`.
