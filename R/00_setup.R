# =============================================================================
# 00_setup.R
# Shared settings for every script: packages, folders, study window and the
# list of capital-region districts (si/gun/gu) queried from the MOLIT API.
# Sourced at the top of each numbered script.
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(purrr)
  library(tidyr)
  library(lubridate)
})

# ---- Folders ----------------------------------------------------------------
dir_raw    <- "data/raw"       # one CSV per district-month (not in git)
dir_clean  <- "data/clean"     # cleaned analysis files (not in git)
dir_output <- "output"         # logs, tables and figures (in git)
for (d in c(dir_raw, dir_clean, file.path(dir_output, c("tables", "figures")))) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

# ---- Study window (contract dates) ------------------------------------------
# 2021-01 to 2022-11 : window for the predicted November 2022 value
# 2022-01 to 2024-01 : main estimation sample
window_start <- as.Date("2021-01-01")
window_end   <- as.Date("2024-01-31")
main_start   <- as.Date("2022-01-01")

# Date the raw files were downloaded. Update this when you run 01_download_data.R.
# Late reports and cancellations keep arriving for a while, so record it.
extraction_date <- as.Date("2026-12-02")

# Bootstrap draws in 06_robustness.R. Set SBL_N_BOOT=50 in the environment for
# a quick test run.
n_boot <- as.integer(Sys.getenv("SBL_N_BOOT", "999"))

# ---- Districts ----------------------------------------------------------------
# 5-digit LAWD_CD used by the API. Bucheon (41190) restored its three gu on
# 1 January 2024 (41192, 41194, 41196); all four codes are queried and the
# overlap is removed in 02_clean_transactions.R. `district_fe` keeps one stable
# code per area for fixed effects and clustering.
districts <- tribble(
  ~lawd_cd, ~name,            ~region,
  # Seoul
  "11110", "종로구",          "seoul",
  "11140", "중구",            "seoul",
  "11170", "용산구",          "seoul",
  "11200", "성동구",          "seoul",
  "11215", "광진구",          "seoul",
  "11230", "동대문구",        "seoul",
  "11260", "중랑구",          "seoul",
  "11290", "성북구",          "seoul",
  "11305", "강북구",          "seoul",
  "11320", "도봉구",          "seoul",
  "11350", "노원구",          "seoul",
  "11380", "은평구",          "seoul",
  "11410", "서대문구",        "seoul",
  "11440", "마포구",          "seoul",
  "11470", "양천구",          "seoul",
  "11500", "강서구",          "seoul",
  "11530", "구로구",          "seoul",
  "11545", "금천구",          "seoul",
  "11560", "영등포구",        "seoul",
  "11590", "동작구",          "seoul",
  "11620", "관악구",          "seoul",
  "11650", "서초구",          "seoul",
  "11680", "강남구",          "seoul",
  "11710", "송파구",          "seoul",
  "11740", "강동구",          "seoul",
  # Incheon
  "28110", "중구",            "incheon",
  "28140", "동구",            "incheon",
  "28177", "미추홀구",        "incheon",
  "28185", "연수구",          "incheon",
  "28200", "남동구",          "incheon",
  "28237", "부평구",          "incheon",
  "28245", "계양구",          "incheon",
  "28260", "서구",            "incheon",
  "28710", "강화군",          "incheon",
  "28720", "옹진군",          "incheon",
  # Gyeonggi
  "41111", "수원시 장안구",   "gyeonggi",
  "41113", "수원시 권선구",   "gyeonggi",
  "41115", "수원시 팔달구",   "gyeonggi",
  "41117", "수원시 영통구",   "gyeonggi",
  "41131", "성남시 수정구",   "gyeonggi",
  "41133", "성남시 중원구",   "gyeonggi",
  "41135", "성남시 분당구",   "gyeonggi",
  "41150", "의정부시",        "gyeonggi",
  "41171", "안양시 만안구",   "gyeonggi",
  "41173", "안양시 동안구",   "gyeonggi",
  "41190", "부천시",          "gyeonggi",
  "41192", "부천시 원미구",   "gyeonggi",
  "41194", "부천시 소사구",   "gyeonggi",
  "41196", "부천시 오정구",   "gyeonggi",
  "41210", "광명시",          "gyeonggi",
  "41220", "평택시",          "gyeonggi",
  "41250", "동두천시",        "gyeonggi",
  "41271", "안산시 상록구",   "gyeonggi",
  "41273", "안산시 단원구",   "gyeonggi",
  "41281", "고양시 덕양구",   "gyeonggi",
  "41285", "고양시 일산동구", "gyeonggi",
  "41287", "고양시 일산서구", "gyeonggi",
  "41290", "과천시",          "gyeonggi",
  "41310", "구리시",          "gyeonggi",
  "41360", "남양주시",        "gyeonggi",
  "41370", "오산시",          "gyeonggi",
  "41390", "시흥시",          "gyeonggi",
  "41410", "군포시",          "gyeonggi",
  "41430", "의왕시",          "gyeonggi",
  "41450", "하남시",          "gyeonggi",
  "41461", "용인시 처인구",   "gyeonggi",
  "41463", "용인시 기흥구",   "gyeonggi",
  "41465", "용인시 수지구",   "gyeonggi",
  "41480", "파주시",          "gyeonggi",
  "41500", "이천시",          "gyeonggi",
  "41550", "안성시",          "gyeonggi",
  "41570", "김포시",          "gyeonggi",
  "41590", "화성시",          "gyeonggi",
  "41610", "광주시",          "gyeonggi",
  "41630", "양주시",          "gyeonggi",
  "41650", "포천시",          "gyeonggi",
  "41670", "여주시",          "gyeonggi",
  "41800", "연천군",          "gyeonggi",
  "41820", "가평군",          "gyeonggi",
  "41830", "양평군",          "gyeonggi"
) |>
  mutate(
    district_fe = if_else(lawd_cd %in% c("41192", "41194", "41196"), "41190", lawd_cd),
    # Still regulated after 5 January 2023 (used for a subsample check)
    gangnam3_yongsan = lawd_cd %in% c("11650", "11680", "11710", "11170")
  )

stopifnot(!anyDuplicated(districts$lawd_cd))
