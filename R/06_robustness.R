# =============================================================================
# 06_robustness.R
# Robustness checks, placebos, the KRW 600 million extension, bunching and a
# district bootstrap for the main Off minus On estimate.
#
# Input : data/clean/bins_*.rds
# Output: output/tables/robustness_results.csv
#         output/tables/bunching.csv
#         output/tables/bootstrap_main.csv
# Takes several minutes with 999 draws (n_boot in 00_setup.R).
#
# Every row reports the coefficient of interest for that check:
#   - switch-off checks: Off minus On (expected below zero for the real
#     threshold and date, zero for placebos)
#   - switch-on placebo: On relative to the months before
# =============================================================================

source("R/00_setup.R")
source("R/helpers.R")
set.seed(20231927)

load_panel <- function(v) readRDS(file.path(dir_clean, sprintf("bins_%s.rds", v)))
panel <- load_panel("pred")

results <- list()
record <- function(fit, check, group, term = "off_minus_on") {
  if (term == "off_minus_on") {
    est <- if ("below_on" %in% names(coef(fit))) lincom_diff(fit) else
      tibble(estimate = coef(fit)[["below_off"]], se = se(fit)[["below_off"]])
  } else {
    est <- tibble(estimate = coef(fit)[[term]], se = se(fit)[[term]])
  }
  results[[length(results) + 1]] <<- tibble(
    group = group, check = check, term = term,
    estimate = est$estimate, se = est$se, p = 2 * pnorm(-abs(est$estimate / est$se)),
    pct_effect = round(pct(est$estimate), 1),
    observations = nobs(fit), clusters = fit$n_clusters
  )
}

record(ppml_did(panel), "Main specification (1)", "0 main")


# ---- Sample and definition changes --------------------------------------------------

record(ppml_did(filter(panel, month != as.Date("2023-10-01"))), "October 2023 excluded", "1 sample")
record(ppml_did(panel, donut = 1000), "Donut: KRW 890m to 910m dropped", "1 sample")
record(ppml_did(panel, bw = 5000),  "Bands of KRW 50m each side", "1 sample")
record(ppml_did(panel, bw = 15000), "Bands of KRW 150m each side", "1 sample")
record(ppml_did(filter(panel, region == "seoul")), "Seoul only", "2 region")
record(ppml_did(filter(panel, region != "seoul")), "Gyeonggi and Incheon only", "2 region")
record(ppml_did(filter(panel, !gangnam3_yongsan)), "Excluding Gangnam, Seocho, Songpa, Yongsan", "2 region")
record(ppml_did(load_panel("small")),   "Units of 85 m2 or less", "3 definition")
record(ppml_did(load_panel("pred3")),   "Area types in 3 m2 groups", "3 definition")
record(ppml_did(load_panel("pred_tv")), "Time-varying predicted value", "3 definition")
record(ppml_did(load_panel("price")),   "Bands by actual sale price", "3 definition")


# ---- Placebos -----------------------------------------------------------------------

record(ppml_did(panel, threshold = 80000), "Placebo threshold KRW 800m", "4 placebo")
record(ppml_did(panel, threshold = 100000), "Placebo threshold KRW 1bn", "4 placebo")

# Fake switch-off in June 2023 (inside the On period)
fake_off <- panel |>
  filter(month >= as.Date("2023-03-01"), month <= as.Date("2023-07-01")) |>
  mutate(period = if_else(month >= as.Date("2023-06-01"), "off", "on"))
record(ppml_did(fake_off, periods = c("on", "off"), terms = "off"), "Placebo switch-off June 2023", "4 placebo")

# Fake switch-on in March 2022 (inside the pre period)
fake_on <- panel |>
  filter(month <= as.Date("2022-06-01")) |>
  mutate(period = if_else(month >= as.Date("2022-03-01"), "on", "pre"))
record(ppml_did(fake_on, periods = c("pre", "on"), terms = "on"), "Placebo switch-on March 2022", "4 placebo",
       term = "below_on")

# Seasonal comparison: Seoul, March to July 2022 against October to November 2022.
# No policy change at the threshold in between; one year and one region only,
# so it does not replace the pre-trend test.
seasonal <- panel |>
  filter(region == "seoul",
         (month >= as.Date("2022-03-01") & month <= as.Date("2022-07-01")) |
         (month >= as.Date("2022-10-01") & month <= as.Date("2022-11-01"))) |>
  mutate(period = if_else(month >= as.Date("2022-10-01"), "off", "on"))
record(ppml_did(seasonal, periods = c("on", "off"), terms = "off"), "Seasonal comparison, Seoul 2022", "4 placebo")


# ---- Extension: KRW 600 million after the switch-off ----------------------------------
# After 27 September 2023 only homes up to KRW 600m (income up to 100m) stayed
# eligible. Expected sign: positive.
record(ppml_did(panel, threshold = 60000, periods = c("on", "aug", "sep", "off"), terms = c("aug", "sep", "off")),
       "KRW 600m threshold, Off relative to On (expected > 0)", "5 extension")

robust <- bind_rows(results)
write_csv(robust, file.path(dir_output, "tables", "robustness_results.csv"))
print(select(robust, check, estimate, se, p, pct_effect), n = Inf)


# ---- Bunching below KRW 900 million ----------------------------------------------------
# Average monthly sales per bin, KRW 700m to 1.1bn, by period. A degree-5
# polynomial is fitted without the bins in (870m, 930m]; excess mass is the
# actual minus fitted count in (870m, 900m], relative to the fitted count.

excess_mass <- function(p) {
  p |>
    filter(bin > 70000, bin <= 110000, period %in% c("pre", "on", "off")) |>
    group_by(period, bin) |>
    summarise(y = sum(n) / n_distinct(month), .groups = "drop") |>
    group_by(period) |>
    group_modify(function(d, key) {
      fit_rows <- !(d$bin > 87000 & d$bin <= 93000)
      x <- (d$bin - 90000) / 10000
      m <- lm(y ~ poly(x, 5, raw = TRUE), data = data.frame(y = d$y[fit_rows], x = x[fit_rows]))
      yhat <- predict(m, newdata = data.frame(x = x))
      bunch <- d$bin > 87000 & d$bin <= 90000
      tibble(excess = sum(d$y[bunch] - yhat[bunch]) / sum(yhat[bunch]))
    }) |>
    ungroup()
}

resample_districts <- function(p) {
  ids <- unique(p$district_fe)
  draw <- tibble(district_fe = sample(ids, length(ids), replace = TRUE), copy = seq_along(ids))
  p |>
    inner_join(draw, by = "district_fe", relationship = "many-to-many") |>
    mutate(district_fe    = paste(district_fe, copy, sep = "#"),
           bin_district   = paste(bin, district_fe, sep = "_"),
           district_month = paste(district_fe, month, sep = "_"))
}

bunch_point <- excess_mass(panel)
message("Bunching bootstrap and main bootstrap: ", n_boot, " draws each (progress every 50)")
bunch_boot  <- map_dfr(seq_len(n_boot), function(b) {
  if (b %% 50 == 0) message(sprintf("  bunching bootstrap %d/%d", b, n_boot))
  excess_mass(resample_districts(panel)) |> mutate(draw = b)
})

diffs <- function(x) tibble(on_minus_pre = x$excess[x$period == "on"] - x$excess[x$period == "pre"],
                            off_minus_on = x$excess[x$period == "off"] - x$excess[x$period == "on"])
boot_diffs <- bunch_boot |> group_by(draw) |> group_modify(\(d, k) diffs(d)) |> ungroup()

bunching <- bind_rows(
  bunch_point |> transmute(quantity = paste("excess mass,", period), estimate = excess,
                           se = map_dbl(period, \(pp) sd(bunch_boot$excess[bunch_boot$period == pp]))),
  tibble(quantity = c("on minus pre", "off minus on"),
         estimate = unlist(diffs(bunch_point)),
         se = c(sd(boot_diffs$on_minus_pre), sd(boot_diffs$off_minus_on)))
)
write_csv(bunching, file.path(dir_output, "tables", "bunching.csv"))
print(bunching)


# ---- District bootstrap for the main Off minus On ---------------------------------
# Districts are resampled with replacement and model (1) is re-estimated;
# only the point estimates are kept, so draws use plain (iid) variance.
# This checks the clustered standard error with about 70 clusters.

boot_main <- map_dbl(seq_len(n_boot), function(b) {
  if (b %% 50 == 0) message(sprintf("  main bootstrap %d/%d", b, n_boot))
  fit <- tryCatch(ppml_did(resample_districts(panel), quiet = TRUE), error = function(e) NULL)
  if (is.null(fit)) NA_real_ else lincom_diff(fit)$estimate
})
main_diff <- lincom_diff(ppml_did(panel))
write_csv(tibble(
  estimate   = main_diff$estimate,
  se_cluster = main_diff$se,
  se_boot    = sd(boot_main, na.rm = TRUE),
  ci_boot_low  = quantile(boot_main, 0.025, na.rm = TRUE),
  ci_boot_high = quantile(boot_main, 0.975, na.rm = TRUE),
  draws_ok   = sum(!is.na(boot_main))
), file.path(dir_output, "tables", "bootstrap_main.csv"))
