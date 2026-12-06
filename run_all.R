# Run the full pipeline from the project folder (the folder that holds R/).
# Requires DATA_GO_KR_KEY in ~/.Renviron. Download takes 30-60 minutes;
# 06_robustness.R takes a few minutes because of the bootstraps.
steps <- c("R/01_download_data.R", "R/02_clean_transactions.R", "R/03_predicted_values.R",
           "R/04_aggregate_bins.R", "R/05_main_regressions.R", "R/06_robustness.R",
           "R/07_figures_tables.R", "R/08_appendix.R")
for (s in steps) {
  message("\n==== Running ", s, " ====")
  source(s, echo = FALSE, encoding = "UTF-8")
}
writeLines(capture.output(sessionInfo()), "output/session_info.txt")
message("All done.")
