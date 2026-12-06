# =============================================================================
# 08_appendix.R
# Appendix material promised in the design note but not produced by 05-07.
#
# Input : data/clean/trades_pred.rds, output/tables/main_results.csv
# Output: output/figures/figure_a1_2021_tax_change.png  sales from January 2021, tax threshold change marked
#         output/figures/figure_a2_bin_distribution.png sales by KRW 10m bin and period, with the bunching fit
#         output/tables/table_a1_descriptives.csv       sample by band and period
#         output/tables/table_a2_prediction_check.csv   predicted value against actual price
#         output/tables/table_a3_detectable_effect.csv  smallest effect the main design could detect
# =============================================================================

source("R/00_setup.R")
library(ggplot2)
theme_set(theme_minimal(base_size = 11) +
            theme(panel.grid.minor = element_blank(), legend.position = "bottom"))
save_fig <- function(p, name, h = 9) ggsave(file.path(dir_output, "figures", name), p, width = 16, height = h, units = "cm", dpi = 300)

trades <- readRDS(file.path(dir_clean, "trades_pred.rds")) |> filter(has_pred)

band_of <- function(v) case_when(v > 80000 & v <= 90000  ~ "below (800m to 900m)",
                                 v > 90000 & v <= 100000 ~ "above (900m to 1bn)")
period_label <- c(w0_2021 = "2021", w1_pretrend = "Jan to Jun 2022", w2_pre = "Jul to Nov 2022",
                  w3_transition = "Dec 2022 to Feb 2023", w4_post1_on = "On: Mar to Jul 2023",
                  w5_aug_rate_rise = "Aug 2023", w6_sep_last_call = "Sep 2023",
                  w7_post2_off = "Off: Oct 2023 to Jan 2024")


# ---- A1. Sales from January 2021, with the December 2021 tax change -------------------
# The 1-home capital gains tax exemption rose from KRW 900m to 1.2bn on
# 8 December 2021, which is why the main sample starts in January 2022.

a1 <- trades |>
  mutate(band = band_of(pred_value)) |>
  filter(!is.na(band)) |>
  count(band, month) |>
  group_by(band) |>
  mutate(index = 100 * n / mean(n[month >= as.Date("2022-07-01") & month <= as.Date("2022-11-01")])) |>
  ungroup()

p_a1 <- ggplot(a1, aes(month, index, linetype = band)) +
  geom_vline(xintercept = as.Date("2021-12-08"), linewidth = 0.3) +
  annotate("rect", xmin = as.Date("2022-12-01"), xmax = as.Date("2023-02-28"), ymin = -Inf, ymax = Inf, alpha = 0.12) +
  geom_line() +
  labs(x = NULL, y = "Monthly sales (Jul to Nov 2022 = 100)", linetype = NULL)
save_fig(p_a1, "figure_a1_2021_tax_change.png")


# ---- A2. Distribution of sales across bins, by period -------------------------------

a2 <- trades |>
  filter(date >= main_start, bin_pred > 70000, bin_pred <= 110000,
         period %in% c("w2_pre", "w4_post1_on", "w7_post2_off")) |>
  group_by(period, bin = bin_pred) |>
  summarise(per_month = n() / n_distinct(month), .groups = "drop") |>
  complete(period, bin = seq(71000, 110000, 1000), fill = list(per_month = 0)) |>
  group_by(period) |>
  group_modify(function(d, k) {
    x <- (d$bin - 90000) / 10000
    use <- !(d$bin > 87000 & d$bin <= 93000)
    m <- lm(y ~ poly(x, 5, raw = TRUE), data = data.frame(y = d$per_month[use], x = x[use]))
    mutate(d, fitted = predict(m, newdata = data.frame(x = x)))
  }) |>
  ungroup() |>
  mutate(period = factor(period_label[period], levels = period_label))

p_a2 <- ggplot(a2, aes((bin - 500) / 10000, per_month)) +   # bar at the bin midpoint
  geom_col(width = 0.08, fill = "grey60") +
  geom_line(aes(y = fitted), linewidth = 0.4) +
  geom_vline(xintercept = 9, linetype = "dashed", linewidth = 0.3) +
  facet_wrap(~period, ncol = 1, scales = "free_y") +
  labs(x = "Predicted November 2022 value (KRW 100 million)", y = "Sales per month")
save_fig(p_a2, "figure_a2_bin_distribution.png", h = 14)


# ---- Table A1. Sample by band and period -------------------------------------------

a1_table <- trades |>
  filter(date >= main_start) |>
  mutate(band = band_of(pred_value)) |>
  filter(!is.na(band)) |>
  group_by(band, period) |>
  summarise(sales = n(),
            sales_per_month = round(n() / n_distinct(month), 1),
            median_price_100m = round(median(price_man) / 10000, 2),
            median_area_m2 = round(median(area_m2), 1),
            median_age = median(age, na.rm = TRUE),
            share_seoul = round(mean(region == "seoul"), 3),
            complexes = n_distinct(complex_id), .groups = "drop") |>
  mutate(period = period_label[period]) |>
  arrange(band, match(period, period_label))
write_csv(a1_table, file.path(dir_output, "tables", "table_a1_descriptives.csv"))


# ---- Table A2. How well the predicted value tracks the actual price -----------------
# Reported by period: the fixed November 2022 value drifts from actual prices
# as the market moves, which is the classification error behind the ITT reading.

a2_table <- trades |>
  filter(date >= main_start, pred_value > 70000, pred_value <= 110000) |>
  mutate(band = cut(pred_value, c(70000, 80000, 90000, 100000, 110000),
                    labels = c("700m to 800m", "800m to 900m (below)", "900m to 1bn (above)", "1bn to 1.1bn")),
         error_pct = 100 * (price_man / pred_value - 1)) |>
  group_by(band, period) |>
  summarise(sales = n(),
            median_error_pct = round(median(error_pct), 1),
            median_abs_error_pct = round(median(abs(error_pct)), 1),
            same_side_of_900m = round(mean((pred_value <= 90000) == (price_man <= 90000)), 3),
            .groups = "drop") |>
  mutate(period = period_label[period]) |>
  arrange(band, match(period, period_label))
write_csv(a2_table, file.path(dir_output, "tables", "table_a2_prediction_check.csv"))


# ---- Table A3. Minimum detectable effect --------------------------------------------
# With a two-sided 5% test and 80% power, the smallest true effect the design
# detects is about 2.8 standard errors (1.96 + 0.84). mde_pct_fall expresses
# it as a decline in relative sales, the expected sign of Off minus On.

main <- read_csv(file.path(dir_output, "tables", "main_results.csv"), show_col_types = FALSE)
a3_table <- main |>
  filter(term == "off_minus_on") |>
  transmute(model, se, mde_log = 2.8 * se,
            mde_pct_fall = round(100 * (1 - exp(-2.8 * se)), 1))
write_csv(a3_table, file.path(dir_output, "tables", "table_a3_detectable_effect.csv"))
print(a3_table)
