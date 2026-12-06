# =============================================================================
# 09_regional.R
# Seoul and Gyeonggi/Incheon separately. The region split was a planned
# robustness check (design note, section 8); after the pooled estimate came out
# flat while the two regions moved in opposite directions, each region gets its
# own pre-trend check and placebos before any of it is interpreted.
#
# Input : data/clean/bins_pred.rds
# Output: output/tables/regional_results.csv       main, placebos, 600m check by region
#         output/tables/regional_event_quarterly.csv
#         output/tables/regional_event_monthly.csv
#         output/tables/regional_pretrend_test.csv
#         output/tables/regional_bootstrap.csv     district bootstrap of Off minus On
#         output/figures/figure_r1_regional_quarterly.png
#         output/figures/figure_r2_regional_monthly.png
# =============================================================================

source("R/00_setup.R")
source("R/helpers.R")
library(ggplot2)
set.seed(20231927)

panel <- readRDS(file.path(dir_clean, "bins_pred.rds")) |>
  mutate(area = if_else(region == "seoul", "Seoul", "Gyeonggi and Incheon"))
areas <- c("Seoul", "Gyeonggi and Incheon")


# ---- 1. Main estimate, placebos and the 600m check, by region -------------------

diff_row <- function(fit, area, check) {
  est <- if ("below_on" %in% names(coef(fit))) lincom_diff(fit) else
    tibble(estimate = coef(fit)[["below_off"]], se = se(fit)[["below_off"]])
  tibble(area = area, check = check, estimate = est$estimate, se = est$se,
         p = 2 * pnorm(-abs(est$estimate / est$se)), pct_effect = round(pct(est$estimate), 1),
         observations = nobs(fit), clusters = fit$n_clusters)
}
on_row <- function(fit, area, check) {
  tibble(area = area, check = check, estimate = coef(fit)[["below_on"]], se = se(fit)[["below_on"]],
         p = pvalue(fit)[["below_on"]], pct_effect = round(pct(coef(fit)[["below_on"]]), 1),
         observations = nobs(fit), clusters = fit$n_clusters)
}

regional <- map_dfr(areas, function(a) {
  p <- filter(panel, area == a)
  fake_off <- p |> filter(month >= as.Date("2023-03-01"), month <= as.Date("2023-07-01")) |>
    mutate(period = if_else(month >= as.Date("2023-06-01"), "off", "on"))
  fake_on  <- p |> filter(month <= as.Date("2022-06-01")) |>
    mutate(period = if_else(month >= as.Date("2022-03-01"), "on", "pre"))
  bind_rows(
    diff_row(ppml_did(p), a, "Main specification"),
    diff_row(ppml_did(filter(p, month != as.Date("2023-10-01"))), a, "October 2023 excluded"),
    diff_row(ppml_did(p, donut = 1000), a, "Donut: KRW 890m to 910m dropped"),
    diff_row(ppml_did(p, threshold = 80000), a, "Placebo threshold KRW 800m"),
    diff_row(ppml_did(p, threshold = 100000), a, "Placebo threshold KRW 1bn"),
    diff_row(ppml_did(fake_off, periods = c("on", "off"), terms = "off"), a, "Placebo switch-off June 2023"),
    on_row(ppml_did(fake_on, periods = c("pre", "on"), terms = "on"), a, "Placebo switch-on March 2022"),
    diff_row(ppml_did(p, threshold = 60000, periods = c("on", "aug", "sep", "off"), terms = c("aug", "sep", "off")),
             a, "KRW 600m threshold (expected > 0)")
  )
})
write_csv(regional, file.path(dir_output, "tables", "regional_results.csv"))
print(select(regional, area, check, estimate, se, p, pct_effect, clusters), n = Inf)


# ---- 2. Event studies by region -------------------------------------------------------

event_by_area <- function(a, monthly = FALSE) {
  d <- panel |> filter(area == a, bin > 80000, bin <= 100000) |>
    mutate(below = as.integer(bin <= 90000))
  if (monthly) {
    d <- d |> filter(month >= as.Date("2023-03-01")) |> mutate(t = format(month, "%Y-%m"))
    ref <- "2023-07"
  } else {
    d <- d |> mutate(t = if_else(quarter %in% c("2022Q1", "2022Q2"), "2022H1", quarter))
    ref <- "2022H1"
  }
  fml <- as.formula(sprintf('n ~ i(t, below, ref = "%s") | bin_district + district_month', ref))
  fit <- fepois(fml, data = d, cluster = ~district_fe)
  list(fit = fit,
       tab = tidy_fit(fit, a) |>
         mutate(t = sub("t::(.+):below", "\\1", term)) |>
         bind_rows(tibble(model = a, t = ref, estimate = 0, se = 0, ci_low = 0, ci_high = 0)) |>
         arrange(t) |> rename(area = model))
}

ev_q <- map(areas, event_by_area)
ev_m <- map(areas, event_by_area, monthly = TRUE)
event_q <- map_dfr(ev_q, "tab")
event_m <- map_dfr(ev_m, "tab")
write_csv(event_q, file.path(dir_output, "tables", "regional_event_quarterly.csv"))
write_csv(event_m, file.path(dir_output, "tables", "regional_event_monthly.csv"))

# Pre-period test by region: 2022Q3 against the 2022H1 reference
pretrend <- map2_dfr(ev_q, areas, function(e, a) {
  keep <- grep("2022Q3", names(coef(e$fit)), value = TRUE)
  w <- wald(e$fit, keep = paste(keep, collapse = "|"), print = FALSE)
  tibble(area = a, test = "2022Q3 = 2022H1", stat = w$stat, p = w$p)
})
write_csv(pretrend, file.path(dir_output, "tables", "regional_pretrend_test.csv"))
print(pretrend)


# ---- 3. District bootstrap of Off minus On, by region --------------------------------

resample_districts <- function(p) {
  ids  <- unique(p$district_fe)
  draw <- tibble(district_fe = sample(ids, length(ids), replace = TRUE), copy = seq_along(ids))
  p |>
    inner_join(draw, by = "district_fe", relationship = "many-to-many") |>
    mutate(district_fe    = paste(district_fe, copy, sep = "#"),
           bin_district   = paste(bin, district_fe, sep = "_"),
           district_month = paste(district_fe, month, sep = "_"))
}

boot <- map_dfr(areas, function(a) {
  p <- filter(panel, area == a)
  draws <- map_dbl(seq_len(n_boot), function(b) {
    if (b %% 50 == 0) message(sprintf("  %s bootstrap %d/%d", a, b, n_boot))
    fit <- tryCatch(ppml_did(resample_districts(p), quiet = TRUE), error = function(e) NULL)
    if (is.null(fit)) NA_real_ else lincom_diff(fit)$estimate
  })
  main <- lincom_diff(ppml_did(p))
  tibble(area = a, estimate = main$estimate, se_cluster = main$se, se_boot = sd(draws, na.rm = TRUE),
         ci_boot_low = quantile(draws, 0.025, na.rm = TRUE), ci_boot_high = quantile(draws, 0.975, na.rm = TRUE),
         share_draws_below_zero = mean(draws < 0, na.rm = TRUE), draws_ok = sum(!is.na(draws)))
})
write_csv(boot, file.path(dir_output, "tables", "regional_bootstrap.csv"))
print(boot)


# ---- 4. Figures -------------------------------------------------------------------------

theme_set(theme_minimal(base_size = 11) + theme(panel.grid.minor = element_blank(), legend.position = "bottom"))

q_plot <- event_q |>
  mutate(qdate = as.Date(paste0(substr(t, 1, 4), "-", (as.integer(substr(t, 6, 6)) - 1) * 3 + 1, "-01")),
         area = factor(area, levels = areas))
p_r1 <- ggplot(q_plot, aes(qdate, estimate)) +
  annotate("rect", xmin = as.Date("2022-10-01"), xmax = as.Date("2023-03-31"), ymin = -Inf, ymax = Inf, alpha = 0.12) +
  geom_hline(yintercept = 0, linewidth = 0.3) +
  geom_pointrange(aes(ymin = ci_low, ymax = ci_high), size = 0.25) +
  facet_wrap(~area, ncol = 1) +
  labs(x = NULL, y = "Below x quarter (log points), reference 2022H1")
ggsave(file.path(dir_output, "figures", "figure_r1_regional_quarterly.png"), p_r1, width = 16, height = 13, units = "cm", dpi = 300)

m_plot <- event_m |> mutate(mdate = as.Date(paste0(t, "-01")), area = factor(area, levels = areas))
p_r2 <- ggplot(m_plot, aes(mdate, estimate)) +
  geom_hline(yintercept = 0, linewidth = 0.3) +
  geom_vline(xintercept = as.Date("2023-09-27"), linetype = "dashed", linewidth = 0.3) +
  geom_pointrange(aes(ymin = ci_low, ymax = ci_high), size = 0.25) +
  facet_wrap(~area, ncol = 1) +
  labs(x = NULL, y = "Below x month (log points), reference July 2023")
ggsave(file.path(dir_output, "figures", "figure_r2_regional_monthly.png"), p_r2, width = 16, height = 13, units = "cm", dpi = 300)
