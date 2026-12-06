# Run the full pipeline from the project folder (the folder that holds R/).
# Requires DATA_GO_KR_KEY in ~/.Renviron. The download takes 30 to 60 minutes;
# 06_robustness.R and 09_regional.R take 30 to 60 minutes each with 999
# bootstrap draws (set SBL_N_BOOT=199 for a quicker run).
steps <- c("R/01_download_data.R", "R/02_clean_transactions.R", "R/03_predicted_values.R",
           "R/04_aggregate_bins.R", "R/05_main_regressions.R", "R/06_robustness.R",
           "R/07_figures_tables.R", "R/08_appendix.R", "R/09_regional.R",
           "R/10_band_profile.R", "R/11_reallocation_test.R", "R/12_writing_figures.R")
for (s in steps) {
  message("\n==== Running ", s, " ====")
  source(s, echo = FALSE, encoding = "UTF-8")
}
writeLines(capture.output(sessionInfo()), "output/session_info.txt")
message("All done.")
