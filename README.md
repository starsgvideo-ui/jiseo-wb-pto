# Predict-then-optimize selection of World Bank projects — replication code

R code for the article "Predict-then-optimize selection of World Bank projects: temporal validation, calibration and budget-constrained portfolios".

## Data
All inputs are public (CC BY 4.0) and are not redistributed here:
- IEG World Bank Project Performance Ratings — World Bank Finances One, dataset DS00053 (https://financesone.worldbank.org/d/DS00053), snapshot of 22 Nov 2026. Download the CSV into the working directory.
- IBRD Statement of Loans and Guarantees (DS00047) and IDA Statement of Credits, Grants and Guarantees (DS00001) — World Bank Finances One.
- World Bank Projects API v2 and World Bank Indicators API v2 (WDI, WGI) — fetched by scripts 00 and 00b.

## Requirements
R 4.6.1; packages ranger 0.18.0, gbm 2.3.1, dplyr, readr, tidyr, httr2, jsonlite. Each script logs `sessionInfo()`.

## How to run
Set the working directory (or the environment variable `JISEO_DIR`) to the folder with the downloaded data, then run the scripts in order:

| Script | Step |
|---|---|
| 00_fetch_wb_projects.R | Projects API: commitments, costs, sectors |
| 00b_fetch_country_indicators.R | WDI/WGI covariates (robustness only) |
| 01_build_dataset.R | sample construction (Table 3) |
| 02_splits.R | rolling-origin splits, Eq. (1) |
| 03_models.R | prior, historical rule, LR, RF, GBM; random CV vs temporal validation |
| 04_calibration.R | Platt / isotonic calibration; bootstrap uncertainty δ_i |
| 05_portfolio.R | exact knapsack portfolios (O2 main, O1 secondary), robust rule |
| 06_stats.R | cohort- and project-bootstrap intervals, Wilcoxon tests, Holm correction |
| 07_robustness.R | eight robustness specifications (runs 02–06 in subfolders) |
| 08_figures_tables.R | figures and tables of the article |

Seed: 20261125 (two further seeds in 07). Approximate running time on a 20-core desktop: steps 02–06 about 5.5 min per specification without bootstrap; all robustness specifications about 43 min.

Code comments are partly in Ukrainian; variable names and outputs are in English.

## License
MIT (see LICENSE).
