# =============================================================================
# 05_main_regressions.R
# Main estimates (Table 3) and event studies (Figure 1).
#
# Input : data/clean/bins_pred.rds, data/clean/trades_pred.rds
# Output: output/tables/main_results.csv     coefficients, Off minus On, % effects
#         output/tables/main_model_info.csv  observations and clusters
#         output/tables/event_quarterly.csv  Figure 1, panel A
#         output/tables/event_monthly.csv    Figure 1, panel B
#         output/tables/pretrend_test.csv    2022Q3 against the 2022H1 reference
#         data/clean/main_models.rds
#
# Models (design note, section 6)
#   (1) PPML, full period, reference = January to November 2022
#   (2) PPML, March 2023 to January 2024, reference = On (March to July 2023)
#   (3) Log price, sale level, cells predicted at KRW 800m to 1bn
#   (4) PPML as (1), October 2023 dropped
# Below = predicted value in (KRW 800m, 900m]; comparison = (900m, 1bn].
# December 2022 to February 2023 (transition) is excluded from (1)-(4).
# =============================================================================

source("R/00_setup.R")
source("R/helpers.R")
dir.create(file.path(dir_output, "tables"), showWarnings = FALSE)

panel  <- readRDS(file.path(dir_clean, "bins_pred.rds"))
trades <- readRDS(file.path(dir_clean, "trades_pred.rds"))


# ---- (1), (2), (4): sales ------------------------------------------------------------

m1 <- ppml_did(panel)
m2 <- ppml_did(panel, periods = c("on", "aug", "sep", "off"), terms = c("aug", "sep", "off"))
m4 <- ppml_did(filter(panel, month != as.Date("2023-10-01")))


# ---- (3): price -----------------------------------------------------------------------

price_df <- trades |>
  filter(has_pred, date >= main_start, pred_value > 80000, pred_value <= 100000,
         !period %in% c("w3_transition")) |>
  mutate(
    eligible  = as.integer(pred_value <= 90000),
    el_on  = eligible * (period == "w4_post1_on"),
    el_aug = eligible * (period == "w5_aug_rate_rise"),
    el_sep = eligible * (period == "w6_sep_last_call"),
    el_off = eligible * (period == "w7_post2_off"),
    floor_group = cut(floor, c(-Inf, 3, 10, 20, Inf), labels = c("1-3", "4-10", "11-20", "21+")),
    district_month = paste(district_fe, month, sep = "_")
  )

# Building age is left out: with cell and district x month effects it is collinear.
m3 <- feols(log(price_man) ~ el_on + el_aug + el_sep + el_off + i(floor_group) | cell_id + district_month,
            data = price_df, cluster = ~complex_id)
m3$n_clusters <- n_distinct(price_df$complex_id[obs(m3)])


# ---- Table ---------------------------------------------------------------------------

# Give the price model the same term names as the sales models
rename_terms <- function(tab) mutate(tab, term = sub("^el_", "below_", term))

main <- bind_rows(
  tidy_fit(m1, "(1) sales, full period")       |> add_diff_row(m1, "(1) sales, full period"),
  tidy_fit(m2, "(2) sales, Mar 2023-Jan 2024"),
  tidy_fit(m3, "(3) log price")                |> rename_terms() |>
    add_diff_row(m3, "(3) log price", a = "el_off", b = "el_on"),
  tidy_fit(m4, "(4) sales, October excluded")  |> add_diff_row(m4, "(4) sales, October excluded")
) |>
  filter(!grepl("floor_group", term)) |>
  mutate(pct_effect = round(pct(estimate), 1),
         pct_low = round(pct(ci_low), 1), pct_high = round(pct(ci_high), 1))

# In (2) the Off coefficient is already Off minus On
main <- main |> mutate(term = if_else(model == "(2) sales, Mar 2023-Jan 2024" & term == "below_off",
                                      "off_minus_on", term))

write_csv(main, file.path(dir_output, "tables", "main_results.csv"))
write_csv(bind_rows(model_info(m1, "(1)"), model_info(m2, "(2)"), model_info(m3, "(3)"), model_info(m4, "(4)")),
          file.path(dir_output, "tables", "main_model_info.csv"))
print(select(main, model, term, estimate, se, p, pct_effect), n = Inf)


# ---- Event study, panel A: quarters, January 2022 to January 2024 -----------------

# Reference: January to June 2022 pooled. 2022Q3 alone was the thinnest
# quarter (about 100 sales a month per band) and made a noisy reference.
ev_q_data <- panel |>
  filter(bin > 80000, bin <= 100000) |>
  mutate(below = as.integer(bin <= 90000),
         quarter = if_else(quarter %in% c("2022Q1", "2022Q2"), "2022H1", quarter))
ev_q <- fepois(n ~ i(quarter, below, ref = "2022H1") | bin_district + district_month,
               data = ev_q_data, cluster = ~district_fe)

event_quarterly <- tidy_fit(ev_q, "quarterly") |>
  mutate(quarter = sub("quarter::(.+):below", "\\1", term)) |>
  bind_rows(tibble(model = "quarterly", quarter = "2022H1", estimate = 0, se = 0, ci_low = 0, ci_high = 0)) |>
  arrange(quarter)
write_csv(event_quarterly, file.path(dir_output, "tables", "event_quarterly.csv"))

# Pre-period test: 2022Q3 against the first half of 2022
pre_terms <- grep("2022Q3", names(coef(ev_q)), value = TRUE)
pt <- wald(ev_q, keep = paste(pre_terms, collapse = "|"), print = FALSE)
write_csv(tibble(test = "2022Q3 = 2022H1", stat = pt$stat, p = pt$p, df1 = pt$df1),
          file.path(dir_output, "tables", "pretrend_test.csv"))


# ---- Event study, panel B: months, March 2023 to January 2024 ----------------------

ev_m_data <- ev_q_data |>
  filter(month >= as.Date("2023-03-01")) |>
  mutate(month_chr = format(month, "%Y-%m"))
ev_m <- fepois(n ~ i(month_chr, below, ref = "2023-07") | bin_district + district_month,
               data = ev_m_data, cluster = ~district_fe)

event_monthly <- tidy_fit(ev_m, "monthly") |>
  mutate(month = sub("month_chr::(\\d{4}-\\d{2}):below", "\\1", term)) |>
  bind_rows(tibble(model = "monthly", month = "2023-07", estimate = 0, se = 0, ci_low = 0, ci_high = 0)) |>
  arrange(month)
write_csv(event_monthly, file.path(dir_output, "tables", "event_monthly.csv"))

saveRDS(list(m1 = m1, m2 = m2, m3 = m3, m4 = m4, ev_q = ev_q, ev_m = ev_m),
        file.path(dir_clean, "main_models.rds"))
