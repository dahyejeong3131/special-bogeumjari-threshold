# =============================================================================
# 10_band_profile.R
# Off minus On for each KRW 100 million band, KRW 500m to 1.1bn, relative to
# the KRW 1bn to 1.1bn band (never eligible).
#
# Why: in Gyeonggi and Incheon the KRW 800m placebo threshold was significant,
# so the fall below KRW 900m may belong to the 800m to 900m band alone rather
# than to the threshold. Two readings predict different shapes:
#   (a) the loss of eligibility hurt more as homes got closer to KRW 900m
#       (larger loans, so the DSR exemption was worth more): the fall grows
#       from 600m to 900m and stops at 900m; 500m to 600m stays eligible
#       (with income up to KRW 100m) and should not fall
#   (b) something specific to the 800m to 900m band: only that band moves
#
# Input : data/clean/bins_pred.rds
# Output: output/tables/band_profile.csv
#         output/figures/figure_b1_band_profile.png
# =============================================================================

source("R/00_setup.R")
source("R/helpers.R")
library(ggplot2)

band_levels <- c("5-6", "6-7", "7-8", "8-9", "9-10", "10-11")   # KRW 100 million
eligible_after_sep <- "5-6"

panel <- readRDS(file.path(dir_clean, "bins_pred.rds")) |>
  filter(bin > 50000, bin <= 110000, period %in% c("on", "aug", "sep", "off")) |>
  mutate(band = factor(band_levels[ceiling(bin / 10000) - 5], levels = band_levels),
         area = if_else(region == "seoul", "Seoul", "Gyeonggi and Incheon"))

# One regression per sample: each band's Aug, Sep and Off coefficients relative
# to On, measured against the KRW 1bn to 1.1bn band.
profile <- function(d, label) {
  for (p in c("aug", "sep", "off")) d[[p]] <- as.integer(d$period == p)
  fit <- fepois(n ~ i(band, aug, ref = "10-11") + i(band, sep, ref = "10-11") + i(band, off, ref = "10-11") |
                  bin_district + district_month,
                data = d, cluster = ~district_fe)
  ct <- coeftable(fit)
  tibble(sample = label, term = rownames(ct), estimate = ct[, 1], se = ct[, 2], p = ct[, 4]) |>
    filter(grepl(":off$", term)) |>
    mutate(band = sub("band::(.+):off", "\\1", term)) |>
    bind_rows(tibble(sample = label, band = "10-11", estimate = 0, se = 0, p = NA_real_)) |>
    mutate(band = factor(band, levels = band_levels),
           ci_low = estimate - 1.96 * se, ci_high = estimate + 1.96 * se,
           pct_effect = round(pct(estimate), 1),
           clusters = n_distinct(d$district_fe[obs(fit)])) |>
    arrange(band) |>
    select(sample, band, estimate, se, p, ci_low, ci_high, pct_effect, clusters)
}

bands <- bind_rows(
  profile(panel, "Capital region"),
  profile(filter(panel, area == "Seoul"), "Seoul"),
  profile(filter(panel, area == "Gyeonggi and Incheon"), "Gyeonggi and Incheon")
)
write_csv(bands, file.path(dir_output, "tables", "band_profile.csv"))
print(select(bands, sample, band, estimate, se, p, pct_effect), n = Inf)


# ---- Figure --------------------------------------------------------------------------

theme_set(theme_minimal(base_size = 11) + theme(panel.grid.minor = element_blank()))
p_b1 <- bands |>
  mutate(sample = factor(sample, levels = c("Capital region", "Seoul", "Gyeonggi and Incheon")),
         still_eligible = band == eligible_after_sep) |>
  ggplot(aes(band, estimate)) +
  geom_hline(yintercept = 0, linewidth = 0.3) +
  geom_pointrange(aes(ymin = ci_low, ymax = ci_high, shape = still_eligible), size = 0.3) +
  geom_vline(xintercept = 4.5, linetype = "dashed", linewidth = 0.3) +   # KRW 900m
  geom_vline(xintercept = 1.5, linetype = "dotted", linewidth = 0.3) +   # KRW 600m
  scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 1), guide = "none") +
  facet_wrap(~sample, ncol = 1) +
  labs(x = "Predicted November 2022 value (KRW 100 million)",
       y = "Off minus On, relative to KRW 1bn to 1.1bn (log points)")
ggsave(file.path(dir_output, "figures", "figure_b1_band_profile.png"), p_b1,
       width = 16, height = 16, units = "cm", dpi = 300)
