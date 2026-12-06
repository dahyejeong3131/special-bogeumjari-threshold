# =============================================================================
# 03_predicted_values.R
# Build the predicted November 2022 value of every complex x area-type cell
# and assign each sale to a KRW 10 million bin of that value (bin_pred).
#
# Input : data/clean/trades.rds
# Output: data/clean/trades_pred.rds     brokered sales with predicted values and bins
#         data/clean/district_index.rds  district x month price index (two versions)
#         output/check_index.csv         index summary by district
#         output/check_pred_coverage.csv sales with and without a predicted value
#
# Steps
#   1. District x month price index from the transactions themselves:
#      log(price per m2) on cell fixed effects and district x month fixed
#      effects, brokered sales, January 2021 to November 2022 (before November
#      2021 direct deals cannot be told apart and are included). Each district's
#      index is set to 0 in November 2022.
#   2. Adjust every base-window sale to November 2022 prices with that index.
#   3. Cell value = median adjusted price per m2 x median area, cells with at
#      least 2 base-window sales only. No imputation from other complexes.
#   4. Bins are (b - 1000, b] in 10,000 KRW units, so a value of exactly
#      KRW 900 million falls in the bin ending at 90,000 (eligible side).
#
# Note: the design note planned the Korea Real Estate Board district index.
# Building the index from the same transactions avoids matching district names
# across sources and uses apartments only; the Board index can be swapped in
# later as a robustness check.
# =============================================================================

source("R/00_setup.R")
library(fixest)

base_start <- as.Date("2021-01-01")
base_end   <- as.Date("2022-11-30")
base_month <- as.Date("2022-11-01")
min_base_sales <- 2

trades <- readRDS(file.path(dir_clean, "trades.rds")) |> filter(!direct)


# ---- 1. District x month index -------------------------------------------------

estimate_index <- function(df, cell_var) {
  df  <- df |> mutate(cell = .data[[cell_var]], dm = paste(district_fe, month, sep = "|"))
  fit <- feols(log(price_per_m2) ~ 1 | cell + dm, data = df)
  fe  <- suppressMessages(fixef(fit))$dm
  tibble(dm = names(fe), idx = as.numeric(fe)) |>
    separate(dm, into = c("district_fe", "month"), sep = "\\|") |>
    mutate(month = as.Date(month))
}

# Districts with few sales can miss a month. Fill from the region-month index
# (same regression with region x month effects) so every district-month has a value.
fill_from_region <- function(idx_d, df, cell_var, months) {
  reg <- df |> mutate(cell = .data[[cell_var]], rm = paste(region, month, sep = "|")) |>
    feols(log(price_per_m2) ~ 1 | cell + rm, data = _) |>
    fixef() |> suppressMessages() |> (\(f) f$rm)()
  idx_r <- tibble(rm = names(reg), idx_region = as.numeric(reg)) |>
    separate(rm, into = c("region", "month"), sep = "\\|") |>
    mutate(month = as.Date(month))

  expand_grid(select(distinct(districts, district_fe, region), district_fe, region), month = months) |>
    left_join(idx_d, by = c("district_fe", "month")) |>
    left_join(idx_r, by = c("region", "month")) |>
    group_by(district_fe) |>
    mutate(
      filled = is.na(idx),
      # put the region index on the district's level using months where both exist
      shift  = mean(idx - idx_region, na.rm = TRUE),
      idx    = if_else(filled, idx_region + shift, idx)
    ) |>
    ungroup() |>
    select(district_fe, month, idx, filled)
}

base_sales   <- trades |> filter(date >= base_start, date <= base_end)
stopifnot(min(base_sales$date) >= base_start, max(base_sales$date) <= base_end)
base_months  <- seq(base_start, base_month, by = "month")
all_months   <- seq(window_start, floor_date(window_end, "month"), by = "month")

# Main index: base window only (used for the predicted value)
index_base <- estimate_index(base_sales, "cell_id") |>
  fill_from_region(base_sales, "cell_id", base_months) |>
  group_by(district_fe) |> mutate(idx = idx - idx[month == base_month]) |> ungroup()

# Full-window index: only for the time-varying robustness check
index_full <- estimate_index(trades, "cell_id") |>
  fill_from_region(trades, "cell_id", all_months) |>
  group_by(district_fe) |> mutate(idx = idx - idx[month == base_month]) |> ungroup()

saveRDS(list(base = index_base, full = index_full), file.path(dir_clean, "district_index.rds"))

index_base |>
  group_by(district_fe) |>
  summarise(months_filled = sum(filled), idx_min = min(idx), idx_max = max(idx), .groups = "drop") |>
  left_join(distinct(districts, district_fe, name, region), by = "district_fe") |>
  write_csv(file.path(dir_output, "check_index.csv"))


# ---- 2-3. Cell values -------------------------------------------------------------

cell_values <- function(cell_var) {
  base_sales |>
    left_join(select(index_base, district_fe, month, idx), by = c("district_fe", "month")) |>
    mutate(adj_ppm2 = price_per_m2 * exp(-idx)) |>          # to November 2022 prices
    group_by(cell = .data[[cell_var]]) |>
    summarise(n_base   = n(),
              ppm2_med = median(adj_ppm2),
              area_med = median(area_m2), .groups = "drop") |>
    filter(n_base >= min_base_sales) |>
    mutate(pred_value = ppm2_med * area_med)                # 10,000 KRW
}

cells  <- cell_values("cell_id")
cells3 <- cell_values("cell_id3")


# ---- 4. Bins ----------------------------------------------------------------------

to_bin <- function(x) ceiling(x / 1000) * 1000              # bin (b - 1000, b]

trades_pred <- trades |>
  left_join(select(cells,  cell_id  = cell, n_base, pred_value), by = "cell_id") |>
  left_join(select(cells3, cell_id3 = cell, pred_value3 = pred_value), by = "cell_id3") |>
  left_join(select(index_full, district_fe, month, idx_full = idx), by = c("district_fe", "month")) |>
  mutate(
    bin_pred    = to_bin(pred_value),
    bin_pred3   = to_bin(pred_value3),
    # time-varying value: November 2022 value moved with the district index
    pred_tv     = pred_value * exp(idx_full),
    bin_pred_tv = to_bin(pred_tv),
    bin_price   = to_bin(price_man),
    has_pred    = !is.na(pred_value)
  )


# ---- 5. Coverage --------------------------------------------------------------------
# Sales without a predicted value (cell had fewer than 2 base-window sales).
# Report how many there are and how they differ.

coverage <- trades_pred |>
  filter(date >= main_start) |>
  group_by(region, has_pred) |>
  summarise(sales = n(), median_price = median(price_man), median_age = median(age, na.rm = TRUE),
            median_area = median(area_m2), .groups = "drop") |>
  group_by(region) |> mutate(share = round(sales / sum(sales), 3)) |> ungroup()
write_csv(coverage, file.path(dir_output, "check_pred_coverage.csv"))
print(coverage)

# Coverage near the threshold: sales at actual prices of KRW 700m to 1.1bn
near_cov <- trades_pred |>
  filter(date >= main_start, price_man > 70000, price_man <= 110000) |>
  group_by(region) |>
  summarise(sales_700m_to_1_1bn = n(), share_with_pred = round(mean(has_pred), 3),
            median_area_with = median(area_m2[has_pred]), median_area_without = median(area_m2[!has_pred]),
            .groups = "drop")
write_csv(near_cov, file.path(dir_output, "check_pred_coverage_near.csv"))
print(near_cov)

# How often the fixed bin differs from the bin of the actual price, near the threshold
near <- trades_pred |> filter(has_pred, date >= main_start, pred_value > 80000, pred_value <= 100000)
message(sprintf("Main-window sales predicted at KRW 800m to 1bn: %s. Predicted and actual price on the same side of KRW 900m: %.1f%%",
                format(nrow(near), big.mark = ","),
                100 * mean((near$pred_value <= 90000) == (near$price_man <= 90000))))

saveRDS(trades_pred, file.path(dir_clean, "trades_pred.rds"))
