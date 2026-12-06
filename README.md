# Sales at the KRW 900 million threshold: the Special Bogeumjari Loan, 2023

Did sales of apartments valued just below KRW 900 million fall, relative to
those just above, when the Special Bogeumjari Loan closed to homes above
KRW 600 million on 27 September 2023?

Work in progress: code complete, results not yet reported.

## Setup
1. Get a data.go.kr service key for "국토교통부_아파트 매매 실거래가 상세 자료".
2. Add `DATA_GO_KR_KEY=<Decoding key>` to `~/.Renviron` and restart R.
3. Install packages:
   `install.packages(c("httr2", "xml2", "dplyr", "readr", "purrr", "tidyr", "lubridate", "fixest", "ggplot2"))`
4. Set `extraction_date` in `R/00_setup.R` to the day you download.
5. Open R in this folder and run `source("run_all.R")`, or run the scripts one by one.
6. To record package versions: `install.packages("renv"); renv::init()` once, then `renv::snapshot()` after the final run, and commit `renv.lock`.

## Steps
| Script | What it does | Main output |
|---|---|---|
| R/00_setup.R | Folders, study window, 79 capital-region district codes | |
| R/helpers.R | PPML difference in differences and table helpers | |
| R/01_download_data.R | Apartment sales, contract months 2021-07 to 2024-01 | data/raw/, output/download_log.csv |
| R/02_clean_transactions.R | Cancelled deals, duplicates, complex ID, area types, periods | data/clean/trades.rds, output/sample_flow.csv, output/check_*.csv |
| R/03_predicted_values.R | District price index, predicted November 2022 value per complex x area type, KRW 10m bins | data/clean/trades_pred.rds, output/check_index.csv, output/check_pred_coverage.csv |
| R/04_aggregate_bins.R | Sales by bin x district x month, with zeros | data/clean/bins_*.rds |
| R/05_main_regressions.R | Table 3 models and event studies | output/tables/main_results.csv, event_*.csv |
| R/06_robustness.R | Placebos, bands, regions, definitions, KRW 600m check, bunching, district bootstrap | output/tables/robustness_results.csv, bunching.csv, bootstrap_main.csv |
| R/07_figures_tables.R | Figures 0 and 1, formatted Table 3 | output/figures/, output/tables/table_3.csv |
| R/08_appendix.R | 2021 tax-change figure, sales by bin and period, descriptives, prediction check, minimum detectable effect | output/figures/figure_a*.png, output/tables/table_a*.csv |

## Design in brief
- Bands use a predicted value fixed at November 2022 (median price per m2 of the
  complex and area type over July 2021 to November 2022, adjusted with a district
  index built from the same transactions). This is an intention to treat
  assignment, not actual loan eligibility.
- Below: predicted value in (KRW 800m, 900m]; comparison: (900m, 1bn].
- Main comparison: March to July 2023 (loan available) against October 2023 to
  January 2024 (closed for homes above KRW 600m). August and September are
  estimated separately. December 2022 to February 2023 is excluded.
- PPML with bin x district and district x month fixed effects, standard errors
  clustered by district, plus a district bootstrap.

Raw data are not redistributed; the scripts rebuild them from the public API.
