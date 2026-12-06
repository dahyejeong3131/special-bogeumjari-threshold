# Sales at the KRW 900 million threshold: the Special Bogeumjari Loan, 2023

Did apartment sales just below KRW 900 million change, relative to sales just
above, when Korea's Special Bogeumjari Loan closed to homes valued above
KRW 600 million on 27 September 2023?

This repository holds the code and results for Section 6 of my writing sample
(*Household Debt versus Real Estate Project Finance: Domestic Financial Risks
in Korea, 2023*), an empirical check I added in 2026 to one claim from the
2023 competition paper. All data are public; the scripts rebuild everything
from the Ministry of Land, Infrastructure and Transport API.

## Main results

| | Capital region | Seoul | Gyeonggi and Incheon |
|---|---|---|---|
| Off minus On, KRW 800m to 900m vs 900m to 1bn (log points) | −0.026 (0.084) | 0.181 (0.119) | −0.296 (0.074) |
| District bootstrap 95% interval (999 draws) | −0.19 to 0.14 | −0.06 to 0.41 | −0.46 to −0.15 |
| Pre-period test, p (2022Q3 vs 2022H1) | 0.048 | 0.116 | 0.267 |
| District clusters | 53 | 25 | 28 |

- **Capital region:** no clear change; the design rules out a fall larger than
  about 21% (80% power, 5% level). The estimate is the same (−0.028) with
  March to July 2023 as the reference.
- **Seoul:** the lower band was already rising relative to the upper band from
  mid-2022, before the loan, so the comparison is not informative there.
- **Gyeonggi and Incheon:** sales just below KRW 900m fell by about 26%
  relative to sales just above. The fall appears in October and November 2023.
  Against the KRW 700m to 800m and 1bn to 1.1bn bands, sales at 800m to 900m
  fell 14% and sales at 900m to 1bn rose 17%, while their total did not change
  (−5%, 95% interval about −15% to +6%). The same pattern appears at
  KRW 600m, the cap that remained (+14%, p = 0.002).

Full tables: `output/tables/`. Figures: `output/figures/`.

## Design

- **Treatment change.** The loan (from 30 January 2023) gave homes valued at
  KRW 900m or less a fixed rate in the 4% range and an exemption from the DSR
  rule. From 27 September 2023 it was closed to homes above KRW 600m.
- **Main comparison.** March to July 2023 (loan open) against October 2023 to
  January 2024 (closed above 600m). August and September are estimated
  separately (rate rises on 11 August and 7 September; rush of applications
  before the 26 September deadline). December 2022 to February 2023 is
  excluded: a KRW 900m LTV kink in regulated areas was removed on 1 December 2022,
  so comparisons with 2022 are biased against the effect.
- **Bands by predicted value, not sale price.** Eligibility used appraised
  value (KB price first). Each home is placed by a value fixed at November
  2022: the median price per m² of its complex and size type over January 2021
  to November 2022, adjusted with a district index built from the same
  transactions, times floor area. This is an intention to treat assignment;
  70% of sales predicted at 800m to 1bn sold on the predicted side of 900m.
- **Estimation.** Sales counted by KRW 10m bin × district × month; Poisson
  pseudo maximum likelihood with bin × district and district × month fixed
  effects; standard errors clustered by district, checked with a district
  bootstrap.
- **Sample.** 418,665 apartment sales in Seoul, Gyeonggi and Incheon
  (contracts January 2021 to January 2024) after removing cancelled and
  duplicate records; 197,634 brokered sales from January 2022 for estimation.
  Estimation starts in 2022 because the capital gains tax exemption threshold
  moved from KRW 900m to 1.2bn on 8 December 2021 (Figure A1).

## Robustness and placebos (capital region; `robustness_results.csv`)

October excluded, donut (890m to 910m dropped), band widths of 50m and 150m,
excluding Gangnam, Seocho, Songpa and Yongsan, units of 85 m² or less, 3 m²
area groups, time-varying predicted value and bands by sale price all give
estimates between −5% and +6%, none significant. Placebo thresholds at 800m
and 1bn, placebo dates in March 2022 and June 2023 and a seasonal comparison
for Seoul in 2022 are not significant. By region: `regional_results.csv`
(in Gyeonggi and Incheon the 800m placebo is significant because the change
sits in the 800m to 900m band; see `band_profile.csv`).

## Limitations

- Sales, not loans: loan take-up is not observed.
- Predicted value approximates the KB price; assignment is noisy.
- The clearest result is in one of two pre-planned regional subsamples, with
  28 clusters; reading it as buyers moving across the cap came after seeing
  the price-band profile.
- Before November 2021 the register does not separate brokered from direct
  deals; this affects only the window used for predicted values.

## Reproduce

1. Get a data.go.kr service key for "국토교통부_아파트 매매 실거래가 상세 자료"
   and add `DATA_GO_KR_KEY=<key>` to `~/.Renviron`; restart R.
2. `install.packages(c("httr2", "xml2", "dplyr", "readr", "purrr", "tidyr", "lubridate", "fixest", "ggplot2"))`
3. Open R in this folder and run `source("run_all.R")`, or the scripts in order.

Raw data are not included; `R/01_download_data.R` downloads them (data
extracted on 6 December 2026; later downloads may differ slightly as late
reports and cancellations arrive). Results above used R with fixest; see
`output/session_info.txt`.

| Script | What it does |
|---|---|
| R/00_setup.R | Folders, study window, 80 capital-region district codes |
| R/helpers.R | PPML difference in differences and table helpers |
| R/01_download_data.R | Apartment sales, contract months 2021-01 to 2024-01 |
| R/02_clean_transactions.R | Cancelled deals, duplicates, complex ID (aptSeq), area types, periods |
| R/03_predicted_values.R | District index, predicted November 2022 value, KRW 10m bins |
| R/04_aggregate_bins.R | Sales by bin × district × month, with zeros |
| R/05_main_regressions.R | Table 3 models (capital region), event studies |
| R/06_robustness.R | Robustness, placebos, KRW 600m check, bunching, bootstrap |
| R/07_figures_tables.R | Figures 0 and 1 (capital region), formatted table |
| R/08_appendix.R | Figure A1 (2021 tax change), sales by bin, descriptives, prediction check, minimum detectable effect |
| R/09_regional.R | Seoul and Gyeonggi/Incheon separately: placebos, event studies, bootstrap |
| R/10_band_profile.R | Off minus On by KRW 100m band |
| R/11_reallocation_test.R | Net and shift across KRW 900m |
| R/12_writing_figures.R | Figure 1 of the writing sample |
