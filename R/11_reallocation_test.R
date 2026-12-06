# =============================================================================
# 11_reallocation_test.R
# Did sales move across KRW 900m after the switch-off, or did they fall?
#
# The band profile (10_band_profile.R) showed, in Gyeonggi and Incheon, a fall
# just below KRW 900m and a rise just above it. If buyers who had kept under
# the cap while the loan was available simply bought just above it once the
# loan closed, total sales in KRW 800m to 1bn should not change; only the
# split across KRW 900m should.
#
# Model: bins KRW 700m to 1.1bn, months March 2023 to January 2024 (reference
# = On). Two groups are compared with the outer bands (700m to 800m and 1bn
# to 1.1bn): just below (800m to 900m) and just above (900m to 1bn).
#   b_below, b_above : Off minus On for each group, relative to the outer bands
#   net   = w_below * b_below + w_above * b_above  (w = On-period sales shares)
#           ~ change in total sales in KRW 800m to 1bn; reallocation predicts 0
#   shift = b_below - b_above
#           change in the split across KRW 900m; reallocation predicts < 0
#
# Input : data/clean/bins_pred.rds
# Output: output/tables/reallocation_test.csv
# =============================================================================

source("R/00_setup.R")
source("R/helpers.R")

panel <- readRDS(file.path(dir_clean, "bins_pred.rds")) |>
  filter(bin > 70000, bin <= 110000, period %in% c("on", "aug", "sep", "off")) |>
  mutate(area  = if_else(region == "seoul", "Seoul", "Gyeonggi and Incheon"),
         below = as.integer(bin > 80000 & bin <= 90000),
         above = as.integer(bin > 90000 & bin <= 100000))

combo <- function(fit, w, names) {
  cf <- coef(fit)[names]; V <- vcov(fit)[names, names]
  est <- sum(w * cf); se <- sqrt(as.numeric(t(w) %*% V %*% w))
  c(estimate = est, se = se)
}

realloc <- function(d, label) {
  for (p in c("aug", "sep", "off")) {
    d[[paste0("below_", p)]] <- d$below * (d$period == p)
    d[[paste0("above_", p)]] <- d$above * (d$period == p)
  }
  fit <- fepois(n ~ below_aug + below_sep + below_off + above_aug + above_sep + above_off |
                  bin_district + district_month, data = d, cluster = ~district_fe)

  on_sales <- d |> filter(period == "on") |>
    summarise(b = sum(n * below), a = sum(n * above))
  w <- c(on_sales$b, on_sales$a) / (on_sales$b + on_sales$a)

  rows <- list(
    below = combo(fit, c(1, 0),   c("below_off", "above_off")),
    above = combo(fit, c(0, 1),   c("below_off", "above_off")),
    net   = combo(fit, w,         c("below_off", "above_off")),
    shift = combo(fit, c(1, -1),  c("below_off", "above_off"))
  )
  tibble(sample = label,
         quantity = c("Just below (800m to 900m), Off minus On",
                      "Just above (900m to 1bn), Off minus On",
                      "Net: total sales 800m to 1bn (reallocation predicts 0)",
                      "Shift: below minus above (reallocation predicts < 0)"),
         estimate = map_dbl(rows, "estimate"), se = map_dbl(rows, "se")) |>
    mutate(p = 2 * pnorm(-abs(estimate / se)),
           pct_effect = round(pct(estimate), 1),
           weight_below = round(w[1], 3),
           clusters = n_distinct(d$district_fe[obs(fit)]))
}

results <- bind_rows(
  realloc(panel, "Capital region"),
  realloc(filter(panel, area == "Seoul"), "Seoul"),
  realloc(filter(panel, area == "Gyeonggi and Incheon"), "Gyeonggi and Incheon")
)
write_csv(results, file.path(dir_output, "tables", "reallocation_test.csv"))
print(select(results, sample, quantity, estimate, se, p, pct_effect), n = Inf)
