# =============================================================================
# 12_writing_figures.R
# Figure 1 for Section 6 of the writing sample, from saved results.
#
# Input : output/tables/regional_event_monthly.csv  (09_regional.R)
#         output/tables/band_profile.csv            (10_band_profile.R)
# Output: output/figures/ws_figure_1a.png  Gyeonggi and Incheon, monthly
#         output/figures/ws_figure_1b.png  Gyeonggi and Incheon, by price band
# =============================================================================

source("R/00_setup.R")
library(ggplot2)
theme_set(theme_minimal(base_size = 11) + theme(panel.grid.minor = element_blank()))
save_ws <- function(p, name) ggsave(file.path(dir_output, "figures", name), p,
                                    width = 16, height = 7.5, units = "cm", dpi = 300)

# Panel A: months, Gyeonggi and Incheon
m <- read_csv(file.path(dir_output, "tables", "regional_event_monthly.csv"), show_col_types = FALSE) |>
  filter(area == "Gyeonggi and Incheon") |>
  mutate(month = as.Date(paste0(t, "-01")), reference = estimate == 0 & se == 0)

p_a <- ggplot(m, aes(month, estimate)) +
  geom_hline(yintercept = 0, linewidth = 0.3) +
  geom_vline(xintercept = as.Date("2023-09-27"), linetype = "dashed", linewidth = 0.3) +
  geom_pointrange(aes(ymin = ci_low, ymax = ci_high, shape = reference), size = 0.25) +
  scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 1), guide = "none") +   # hollow = reference month
  scale_x_date(date_breaks = "1 month",
               # English month names whatever the computer's language setting
               labels = function(x) {
                 mon <- month.abb[as.integer(format(x, "%m"))]
                 ifelse(format(x, "%m") %in% c("01", "03"), paste0(mon, "\n", format(x, "%Y")), mon)
               }) +
  labs(x = NULL, y = "Log points")
save_ws(p_a, "ws_figure_1a.png")

# Panel B: price bands, Gyeonggi and Incheon
b <- read_csv(file.path(dir_output, "tables", "band_profile.csv"), show_col_types = FALSE) |>
  filter(sample == "Gyeonggi and Incheon") |>
  mutate(band = factor(band, levels = c("5-6", "6-7", "7-8", "8-9", "9-10", "10-11")),
         reference = band == "10-11")

p_b <- ggplot(b, aes(band, estimate)) +
  geom_hline(yintercept = 0, linewidth = 0.3) +
  geom_pointrange(aes(ymin = ci_low, ymax = ci_high, shape = reference), size = 0.25) +
  scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 1), guide = "none") +   # hollow = reference band
  geom_vline(xintercept = 4.5, linetype = "dashed", linewidth = 0.3) +   # KRW 900m
  geom_vline(xintercept = 1.5, linetype = "dotted", linewidth = 0.3) +   # KRW 600m
  scale_x_discrete(labels = c("5-6" = "500m to\n600m", "6-7" = "600m to\n700m", "7-8" = "700m to\n800m",
                              "8-9" = "800m to\n900m", "9-10" = "900m to\n1bn", "10-11" = "1bn to\n1.1bn")) +
  labs(x = "Predicted November 2022 value (KRW)", y = "Log points")
save_ws(p_b, "ws_figure_1b.png")
