# =============================================================================
# helpers.R
# Estimation helpers shared by 05_main_regressions.R and 06_robustness.R.
# =============================================================================

library(fixest)
if (!exists("%||%")) `%||%` <- function(x, y) if (is.null(x)) y else x

# Bin-level PPML difference in differences around a threshold.
#   panel      output of 04_aggregate_bins.R
#   threshold  upper bound of the last "below" bin (90000 = KRW 900 million)
#   bw         width on each side (10000 = KRW 100 million)
#   donut      bins with upper bound in (threshold - donut, threshold + donut] are dropped
#   periods    periods kept; the first listed period(s) not in `terms` are the reference
#   terms      periods interacted with Below
ppml_did <- function(panel, threshold = 90000, bw = 10000, donut = 0,
                     periods = c("pretrend", "pre", "on", "aug", "sep", "off"),
                     terms   = c("on", "aug", "sep", "off"),
                     cluster = ~district_fe, quiet = FALSE) {
  d <- panel |>
    filter(bin > threshold - bw, bin <= threshold + bw, period %in% periods) |>
    filter(!(bin > threshold - donut & bin <= threshold + donut)) |>
    mutate(below = as.integer(bin <= threshold))
  for (p in terms) d[[paste0("below_", p)]] <- d$below * as.integer(d$period == p)

  fml <- as.formula(paste("n ~", paste0("below_", terms, collapse = " + "),
                          "| bin_district + district_month"))
  # Notes and warnings (dropped all-zero groups, convergence, separation) stay
  # on for reported models; bootstrap draws pass quiet = TRUE.
  fit <- if (quiet) {
    fepois(fml, data = d, vcov = "iid", notes = FALSE, warn = FALSE)
  } else {
    fepois(fml, data = d, cluster = cluster)
  }
  fit$n_clusters <- n_distinct(d$district_fe[obs(fit)])
  fit
}

# Difference of two coefficients with its standard error and 95% interval
lincom_diff <- function(fit, a = "below_off", b = "below_on") {
  cf <- coef(fit); V <- vcov(fit)
  if (!all(c(a, b) %in% names(cf))) return(tibble(estimate = NA_real_, se = NA_real_))
  est <- cf[[a]] - cf[[b]]
  se  <- sqrt(V[a, a] + V[b, b] - 2 * V[a, b])
  tibble(estimate = est, se = se)
}

# Tidy coefficient table with percentage effects exp(b) - 1
tidy_fit <- function(fit, label) {
  ct <- coeftable(fit)
  tibble(model = label, term = rownames(ct), estimate = ct[, 1], se = ct[, 2], p = ct[, 4]) |>
    mutate(ci_low = estimate - 1.96 * se, ci_high = estimate + 1.96 * se)
}

add_diff_row <- function(tab, fit, label, a = "below_off", b = "below_on") {
  dr <- lincom_diff(fit, a, b)
  bind_rows(tab, tibble(model = label, term = "off_minus_on", estimate = dr$estimate, se = dr$se,
                        p = 2 * pnorm(-abs(dr$estimate / dr$se)),
                        ci_low = dr$estimate - 1.96 * dr$se, ci_high = dr$estimate + 1.96 * dr$se))
}

pct <- function(x) 100 * (exp(x) - 1)

model_info <- function(fit, label) {
  tibble(model = label, observations = nobs(fit), clusters = fit$n_clusters %||% NA_integer_)
}
