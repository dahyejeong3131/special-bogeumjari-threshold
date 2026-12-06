# =============================================================================
# 04_aggregate_bins.R
# Count brokered sales by bin x district x month, including zero cells, for
# the main bin definition and the robustness versions.
#
# Input : data/clean/trades_pred.rds
# Output: data/clean/bins_<version>.rds, one panel per bin definition
#
# Panel: KRW 10 million bins from KRW 500 million to 1.1 billion (60 bins),
#        every district with sales in that range, contract months January
#        2022 to January 2024. The range starts at 500 million so the
#        600 million check (extension) can use the same files.
# =============================================================================

source("R/00_setup.R")

trades <- readRDS(file.path(dir_clean, "trades_pred.rds")) |> filter(date >= main_start)

bins_all    <- seq(51000, 110000, by = 1000)          # upper bounds of (b - 1000, b]
months_main <- seq(main_start, floor_date(window_end, "month"), by = "month")

period_of <- function(m) {
  case_when(
    m <  as.Date("2022-07-01") ~ "pretrend",
    m <  as.Date("2022-12-01") ~ "pre",
    m <  as.Date("2023-03-01") ~ "transition",
    m <  as.Date("2023-08-01") ~ "on",
    m == as.Date("2023-08-01") ~ "aug",
    m == as.Date("2023-09-01") ~ "sep",
    TRUE                       ~ "off"
  )
}

aggregate_bins <- function(df, bin_var) {
  df <- df |> mutate(bin = .data[[bin_var]]) |> filter(!is.na(bin), bin %in% bins_all)
  districts_used <- unique(df$district_fe)

  df |>
    count(bin, district_fe, month, name = "n") |>
    complete(bin = bins_all, district_fe = districts_used, month = months_main, fill = list(n = 0L)) |>
    left_join(distinct(districts, district_fe, region, gangnam3_yongsan) |>
                group_by(district_fe) |> slice(1) |> ungroup(), by = "district_fe") |>
    mutate(
      period  = period_of(month),
      quarter = paste0(year(month), "Q", quarter(month)),
      on      = as.integer(period == "on"),
      aug     = as.integer(period == "aug"),
      sep     = as.integer(period == "sep"),
      off     = as.integer(period == "off"),
      bin_district = paste(bin, district_fe, sep = "_"),
      district_month = paste(district_fe, month, sep = "_")
    )
}

versions <- list(
  pred    = list(data = trades,                       bin = "bin_pred"),     # main
  pred3   = list(data = trades,                       bin = "bin_pred3"),    # 3 m2 area groups
  pred_tv = list(data = trades,                       bin = "bin_pred_tv"),  # time-varying value
  price   = list(data = trades,                       bin = "bin_price"),    # actual price
  small   = list(data = filter(trades, area_m2 <= 85), bin = "bin_pred")     # 85 m2 or less
)

for (v in names(versions)) {
  panel <- aggregate_bins(versions[[v]]$data, versions[[v]]$bin)
  saveRDS(panel, file.path(dir_clean, sprintf("bins_%s.rds", v)))
  message(sprintf("bins_%s: %s rows, %s sales, %.1f%% zero cells",
                  v, format(nrow(panel), big.mark = ","), format(sum(panel$n), big.mark = ","),
                  100 * mean(panel$n == 0)))
}
