# =============================================================================
# 07_figures_tables.R
# Figures and the formatted Table 3.
#
# Input : data/clean/bins_pred.rds, output/tables/*.csv
# Output: output/figures/figure_0_raw_counts.png   raw monthly sales, below vs above
#         output/figures/figure_1a_quarterly.png   event study, quarters
#         output/figures/figure_1b_monthly.png     event study, months in 2023
#         output/tables/table_3.csv                formatted for the writing sample
# =============================================================================

source("R/00_setup.R")
library(ggplot2)
dir.create(file.path(dir_output, "figures"), showWarnings = FALSE)

theme_set(theme_minimal(base_size = 11) +
            theme(panel.grid.minor = element_blank(), legend.position = "bottom"))
save_fig <- function(p, name) ggsave(file.path(dir_output, "figures", name), p, width = 16, height = 9, units = "cm", dpi = 300)

panel <- readRDS(file.path(dir_clean, "bins_pred.rds"))
key_dates <- as.Date(c("2022-12-01", "2023-03-01", "2023-08-01", "2023-09-27"))


# ---- Figure 0: raw counts ------------------------------------------------------------

raw_counts <- panel |>
  filter(bin > 80000, bin <= 100000) |>
  mutate(group = if_else(bin <= 90000, "KRW 800m to 900m (below)", "KRW 900m to 1bn (above)")) |>
  group_by(group, month) |> summarise(sales = sum(n), .groups = "drop") |>
  group_by(group) |>
  mutate(index = 100 * sales / mean(sales[month >= as.Date("2022-07-01") & month <= as.Date("2022-11-01")])) |>
  ungroup()

p0 <- ggplot(raw_counts, aes(month, index, linetype = group)) +
  annotate("rect", xmin = as.Date("2022-12-01"), xmax = as.Date("2023-02-28"), ymin = -Inf, ymax = Inf, alpha = 0.12) +
  geom_vline(xintercept = as.Date("2023-09-27"), linewidth = 0.3) +
  geom_line() +
  labs(x = NULL, y = "Sales (Jul to Nov 2022 = 100)", linetype = NULL,
       caption = "Brokered apartment sales in the capital region by predicted November 2022 value.\nShaded: December 2022 to February 2023. Vertical line: 27 September 2023.")
save_fig(p0, "figure_0_raw_counts.png")


# ---- Figure 1: event studies -----------------------------------------------------------

eq <- read_csv(file.path(dir_output, "tables", "event_quarterly.csv"), show_col_types = FALSE) |>
  mutate(qdate = as.Date(paste0(substr(quarter, 1, 4), "-", (as.integer(substr(quarter, 6, 6)) - 1) * 3 + 1, "-01")))

p1a <- ggplot(eq, aes(qdate, estimate)) +
  annotate("rect", xmin = as.Date("2022-10-01"), xmax = as.Date("2023-03-31"), ymin = -Inf, ymax = Inf, alpha = 0.12) +
  geom_hline(yintercept = 0, linewidth = 0.3) +
  geom_pointrange(aes(ymin = ci_low, ymax = ci_high), size = 0.25) +
  labs(x = NULL, y = "Below x quarter (log points)",
       caption = "Panel A. Reference: January to June 2022. Shaded: quarters overlapping the LTV change and the loan's launch.\nPPML with bin x district and district x month effects; 95% intervals clustered by district.")
save_fig(p1a, "figure_1a_quarterly.png")

em <- read_csv(file.path(dir_output, "tables", "event_monthly.csv"), show_col_types = FALSE) |>
  mutate(mdate = as.Date(paste0(month, "-01")))

p1b <- ggplot(em, aes(mdate, estimate)) +
  geom_hline(yintercept = 0, linewidth = 0.3) +
  geom_vline(xintercept = as.Date("2023-09-27"), linetype = "dashed", linewidth = 0.3) +
  geom_pointrange(aes(ymin = ci_low, ymax = ci_high), size = 0.25) +
  labs(x = NULL, y = "Below x month (log points)",
       caption = "Panel B. Reference: July 2023. Rate rises on 11 August and 7 September; applications for homes above\nKRW 600m closed on 27 September (dashed). Not comparable in level with panel A (different reference).")
save_fig(p1b, "figure_1b_monthly.png")


# ---- Table 3 -------------------------------------------------------------------------

main <- read_csv(file.path(dir_output, "tables", "main_results.csv"), show_col_types = FALSE)
info <- read_csv(file.path(dir_output, "tables", "main_model_info.csv"), show_col_types = FALSE)

stars <- function(p) case_when(p < 0.01 ~ "***", p < 0.05 ~ "**", p < 0.1 ~ "*", TRUE ~ "")
cell  <- function(est, se, p) sprintf("%.3f%s (%.3f)", est, stars(p), se)

rows <- c(below_on = "Below x On (Mar to Jul 2023)", below_aug = "Below x Aug 2023",
          below_sep = "Below x Sep 2023", below_off = "Below x Off", off_minus_on = "Off minus On")

table_3 <- main |>
  filter(term %in% names(rows)) |>
  mutate(row = rows[term], value = cell(estimate, se, p),
         col = substr(model, 1, 3)) |>
  select(row, col, value) |>
  pivot_wider(names_from = col, values_from = value) |>
  arrange(match(row, rows)) |>
  bind_rows(
    tibble(row = "Observations", !!!setNames(as.list(format(info$observations, big.mark = ",", trim = TRUE)), substr(info$model, 1, 3))),
    tibble(row = "Clusters",     !!!setNames(as.list(as.character(info$clusters)), substr(info$model, 1, 3))),
    tibble(row = "Reference period", `(1)` = "Jan to Nov 2022", `(2)` = "On", `(3)` = "Jan to Nov 2022",
           `(4)` = "Jan to Nov 2022")
  )
write_csv(table_3, file.path(dir_output, "tables", "table_3.csv"), na = "")
print(table_3)
