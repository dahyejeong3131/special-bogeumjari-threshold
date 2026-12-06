# =============================================================================
# 02_clean_transactions.R
# Combine the raw district-month files, apply the sample rules fixed in the
# design note, and log how many rows each rule removes.
#
# Input : data/raw/trade_*.csv                     (01_download_data.R)
# Output: data/clean/trades.rds                    all valid sales, January 2021 to January 2024
#         output/sample_flow.csv                   rows left after each step
#         output/check_monthly_counts.csv          sales by region and month
#         output/check_complex_id.csv              shared parcels, renamed complexes, rows without aptSeq
#         output/check_key_duplicates.csv          near duplicates kept for inspection
#
# Rules (design note, section 4):
#   date        contract date (dealYear/Month/Day); report date is not used
#   cancelled   drop rows with a cancellation flag (cdealType)
#   duplicates  drop rows identical in every reported field; count (keep) rows that
#               match only on complex, building, floor, area, price and date
#   brokered    flag direct deals (dealingGbn == "직거래"); main sample = brokered only
#   complex ID  aptSeq; Bucheon rows under the 2024 codes matched back to the
#               pre-2024 aptSeq of the same parcel; parcel key only if aptSeq is missing
#   area type   exclusive area rounded to whole m2; 3 m2 groups for robustness
# =============================================================================

source("R/00_setup.R")

files <- list.files(dir_raw, pattern = "^trade_\\d{5}_\\d{6}\\.csv$", full.names = TRUE)
if (length(files) == 0) stop("No raw files found. Run 01_download_data.R first.")

raw <- map_dfr(files, \(f) read_csv(f, col_types = cols(.default = col_character())))

flow <- list()
log_step <- function(df, step) {
  flow[[length(flow) + 1]] <<- tibble(step = step, rows = nrow(df))
  invisible(df)
}
num <- function(x) parse_number(x)              # "85,000" -> 85000


# ---- 1. Types and basic validity ------------------------------------------------

trades <- raw |>
  log_step("1 raw records (all query files)") |>
  mutate(
    date       = make_date(num(dealYear), num(dealMonth), num(dealDay)),
    price_man  = num(dealAmount),               # unit: 10,000 KRW
    area_m2    = num(excluUseAr),
    floor      = num(floor),
    build_year = num(buildYear),
    cancelled  = !is.na(cdealType) & cdealType != "",
    direct     = !is.na(dealingGbn) & dealingGbn == "\uc9c1\uac70\ub798",   # "직거래" (escaped so it works in any locale)
    lawd_cd    = coalesce(na_if(sggCd, ""), query_lawd_cd)
  ) |>
  filter(!cancelled)                                         |> log_step("2 drop cancelled deals") |>
  filter(!is.na(date), !is.na(price_man), price_man > 0,
         !is.na(area_m2), area_m2 > 0)                       |> log_step("3 drop invalid date, price or area") |>
  filter(date >= window_start, date <= window_end)           |> log_step("4 contracts January 2021 to January 2024")


# ---- 2. Complex identifier ------------------------------------------------------
# aptSeq (the API's complex serial) identifies each complex. A parcel key
# (city + legal dong + parcel number) is not enough: several complexes can
# share one parcel (e.g. 개포주공6단지 and 7단지, 상계주공 고층 and 저층).
# Bucheon's new codes from January 2024 may come with new aptSeq values, so
# those rows are matched back to the pre-2024 aptSeq of the same parcel and
# complex name (or the same parcel alone when only one complex sits on it).

trades <- trades |>
  mutate(
    city4      = substr(lawd_cd, 1, 4),
    jibun      = na_if(trimws(jibun), ""),
    aptSeq     = na_if(trimws(aptSeq), ""),
    parcel_key = if_else(!is.na(jibun), paste(city4, umdNm, jibun, sep = "_"), NA_character_)
  )

new_bucheon <- c("41192", "41194", "41196")
old_seq <- trades |>
  filter(!lawd_cd %in% new_bucheon, city4 == "4119", !is.na(aptSeq), !is.na(parcel_key)) |>
  distinct(parcel_key, aptNm, aptSeq)
by_name   <- old_seq |> group_by(parcel_key, aptNm) |> filter(n_distinct(aptSeq) == 1) |>
  summarise(seq_name = first(aptSeq), .groups = "drop")
by_parcel <- old_seq |> group_by(parcel_key) |> filter(n_distinct(aptSeq) == 1) |>
  summarise(seq_parcel = first(aptSeq), .groups = "drop")

trades <- trades |>
  left_join(by_name, by = c("parcel_key", "aptNm")) |>
  left_join(by_parcel, by = "parcel_key") |>
  mutate(
    bucheon_new = lawd_cd %in% new_bucheon,
    seq_use     = if_else(bucheon_new, coalesce(seq_name, seq_parcel, aptSeq), aptSeq),
    complex_id  = coalesce(seq_use, paste0("parcel_", parcel_key))
  ) |>
  select(-seq_name, -seq_parcel, -seq_use)

bucheon_match <- trades |>
  filter(bucheon_new) |>
  summarise(rows = n(), matched_to_pre2024 = sum(complex_id %in% old_seq$aptSeq))
message(sprintf("Bucheon rows under new codes: %d, matched to a pre-2024 complex: %d",
                bucheon_match$rows, bucheon_match$matched_to_pre2024))


# ---- 3. Duplicates ----------------------------------------------------------------
# Drop a row only if every reported field matches another row. Query metadata,
# sggCd and aptSeq are ignored, since they differ when Bucheon is queried under
# both the old and new codes. Two sales of different units on the same day can
# share complex, floor, area and price when aptDong is blank, so key matches
# are only counted, not dropped.

ignore_cols <- c("query_lawd_cd", "query_month", "sggCd", "aptSeq", "lawd_cd", "city4", "complex_id")
dup_cols    <- setdiff(names(raw), ignore_cols)

trades <- trades |>
  distinct(across(all_of(c(dup_cols, "complex_id"))), .keep_all = TRUE) |>
  log_step("5 drop exact duplicates (all reported fields)")

key_dups <- trades |>
  count(complex_id, aptDong, floor, area_m2, price_man, date, name = "n") |>
  filter(n > 1)
write_csv(key_dups, file.path(dir_output, "check_key_duplicates.csv"))
message(sprintf("Same complex, building, floor, area, price and date but other fields differ: %d groups (kept)",
                nrow(key_dups)))


# ---- 4. Area types, district keys and periods -----------------------------------

period_of <- function(d) {
  m <- floor_date(d, "month")
  case_when(
    m <  as.Date("2022-01-01") ~ "w0_2021",          # value window and appendix only (tax threshold change)
    m <  as.Date("2022-07-01") ~ "w1_pretrend",
    m <  as.Date("2022-12-01") ~ "w2_pre",
    m <  as.Date("2023-03-01") ~ "w3_transition",    # excluded from main estimates
    m <  as.Date("2023-08-01") ~ "w4_post1_on",
    m == as.Date("2023-08-01") ~ "w5_aug_rate_rise",
    m == as.Date("2023-09-01") ~ "w6_sep_last_call",
    TRUE                       ~ "w7_post2_off"
  )
}

trades <- trades |>
  left_join(select(districts, lawd_cd, name, region, district_fe, gangnam3_yongsan), by = "lawd_cd") |>
  mutate(
    area_type   = round(area_m2),                    # whole m2
    area_type3  = floor(area_m2 / 3) * 3,            # 3 m2 groups (robustness)
    cell_id     = paste(complex_id, area_type, sep = "_"),
    cell_id3    = paste(complex_id, area_type3, sep = "_"),
    month       = floor_date(date, "month"),
    period      = period_of(date),
    price_per_m2 = price_man / area_m2,
    # MOLIT reports brokered vs direct deals only from November 2021; earlier
    # rows are all recorded as brokered
    deal_type_reported = date >= as.Date("2021-11-01"),
    age         = year(date) - build_year
  )

unmatched <- trades |> filter(is.na(region)) |> distinct(lawd_cd)
if (nrow(unmatched) > 0) {
  warning("District codes not in 00_setup.R (check for code changes): ",
          paste(unmatched$lawd_cd, collapse = ", "))
}
trades <- trades |> filter(!is.na(region)) |> log_step("6 drop rows with unknown district code")

# Main sample sizes (rows are flagged here, not dropped)
log_step(filter(trades, !direct), "7 brokered only (main specification)")
log_step(filter(trades, !direct, date >= main_start), "8 brokered, January 2022 to January 2024 (main window)")


# ---- 5. Checks --------------------------------------------------------------------

# (a) Complex ID
#   - parcels shared by several complexes (kept apart by aptSeq; expected)
#   - complexes recorded under several names (possible renaming; worth a look)
#   - rows without aptSeq (fall back to the parcel key)
id_check <- bind_rows(
  trades |> filter(!is.na(parcel_key)) |>
    group_by(key = parcel_key) |>
    summarise(n = n_distinct(complex_id), names = paste(unique(aptNm), collapse = " / "), .groups = "drop") |>
    filter(n > 1) |> mutate(type = "parcel shared by several complexes"),
  trades |>
    group_by(key = complex_id) |>
    summarise(n = n_distinct(aptNm), names = paste(unique(aptNm), collapse = " / "), .groups = "drop") |>
    filter(n > 1) |> mutate(type = "complex with several names"),
  trades |> filter(is.na(aptSeq)) |>
    summarise(n = n()) |> mutate(key = "(all)", names = "", type = "rows without aptSeq")
)
write_csv(id_check, file.path(dir_output, "check_complex_id.csv"))
print(count(id_check, type, wt = n, name = "count"))

# (b) Monthly counts by region: look for gaps (missing downloads) or a drop in
#     the last months (late reports).
monthly <- trades |>
  group_by(region, month) |>
  summarise(brokered = sum(!direct), direct = sum(direct), .groups = "drop") |>
  mutate(direct_share = round(direct / (brokered + direct), 3))
write_csv(monthly, file.path(dir_output, "check_monthly_counts.csv"))


# ---- 6. Save --------------------------------------------------------------------

trades <- trades |>
  select(complex_id, aptSeq, parcel_key, aptNm, aptDong, lawd_cd, name, region, district_fe, gangnam3_yongsan,
         umdNm, jibun, date, month, period, price_man, area_m2, price_per_m2,
         area_type, area_type3, cell_id, cell_id3, floor, build_year, age, direct, deal_type_reported)

saveRDS(trades, file.path(dir_clean, "trades.rds"))

# Extraction date: latest download in the log, else the value in 00_setup.R
log_file <- file.path(dir_output, "download_log.csv")
if (file.exists(log_file)) {
  extraction_date <- as.Date(max(as.POSIXct(read_csv(log_file, col_types = cols(.default = "c"))$downloaded_at)))
}
sample_flow <- bind_rows(flow) |> mutate(extraction_date = extraction_date)
write_csv(sample_flow, file.path(dir_output, "sample_flow.csv"))
print(sample_flow, n = Inf)
message(sprintf("Saved %s sales in %s complexes.",
                format(nrow(trades), big.mark = ","), format(n_distinct(trades$complex_id), big.mark = ",")))
