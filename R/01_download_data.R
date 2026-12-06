# =============================================================================
# 01_download_data.R
# Download apartment sale records for every district in Seoul, Incheon and
# Gyeonggi from the MOLIT open API (data.go.kr, "아파트 매매 실거래가 상세 자료"),
# contract months January 2021 to January 2024.
#
# Output: data/raw/trade_<lawd_cd>_<yyyymm>.csv, one file per district-month,
#         so the script can be stopped and re-run; it only fetches missing files.
#         output/download_log.csv (rows expected vs received per file)
#
# Setup:  put your data.go.kr "Decoding" service key in ~/.Renviron as
#         DATA_GO_KR_KEY=xxxxxxxx
#         and restart R. Never write the key in this file.
#
# Volume: 80 codes x 37 months = 2,960 district-months, about 3,600 requests
#         with paging. The development key allows 10,000 requests a day, so one
#         run fits in a day. Expect roughly 30-60 minutes.
# =============================================================================

source("R/00_setup.R")
library(httr2)
library(xml2)

service_key <- Sys.getenv("DATA_GO_KR_KEY")
if (service_key == "") stop("DATA_GO_KR_KEY is not set. Add it to ~/.Renviron and restart R.")

endpoint      <- "https://apis.data.go.kr/1613000/RTMSDataSvcAptTradeDev/getRTMSDataSvcAptTradeDev"
rows_per_page <- 1000
months        <- format(seq(window_start, window_end, by = "month"), "%Y%m")


# ---- Helpers (same logic as the GTX-A repository) ----------------------------

fetch_page <- function(lawd_cd, deal_ymd, page_no) {
  resp <- request(endpoint) |>
    req_url_query(serviceKey = service_key, LAWD_CD = lawd_cd, DEAL_YMD = deal_ymd,
                  pageNo = page_no, numOfRows = rows_per_page) |>
    req_retry(max_tries = 3, backoff = ~ 2) |>
    req_timeout(30) |>
    req_perform()

  doc  <- read_xml(resp_body_string(resp))
  code <- xml_text(xml_find_first(doc, "//resultCode"))
  if (!code %in% c("00", "000")) {
    msg <- xml_text(xml_find_first(doc, "//resultMsg"))
    stop(sprintf("API error %s (%s) for %s %s page %d", code, msg, lawd_cd, deal_ymd, page_no))
  }
  doc
}

# One row per <item>, all fields as text
parse_items <- function(doc) {
  items <- xml_find_all(doc, "//item")
  if (length(items) == 0) return(tibble())
  map_dfr(items, function(it) {
    kids <- xml_children(it)
    as_tibble(as.list(setNames(trimws(xml_text(kids)), xml_name(kids))))
  })
}

fetch_month <- function(lawd_cd, deal_ymd) {
  first <- fetch_page(lawd_cd, deal_ymd, 1)
  total <- as.integer(xml_text(xml_find_first(first, "//totalCount")))
  if (is.na(total) || total == 0) return(list(data = tibble(), total = 0L))

  n_pages <- ceiling(total / rows_per_page)
  pages <- c(list(parse_items(first)),
             map(seq_len(n_pages)[-1], \(p) parse_items(fetch_page(lawd_cd, deal_ymd, p))))
  list(data = bind_rows(pages), total = total)
}


# ---- Main loop -----------------------------------------------------------------

jobs <- expand_grid(lawd_cd = districts$lawd_cd, month = months)
log_rows <- list()

for (i in seq_len(nrow(jobs))) {
  job  <- jobs[i, ]
  file <- file.path(dir_raw, sprintf("trade_%s_%s.csv", job$lawd_cd, job$month))
  if (file.exists(file)) next                       # already downloaded

  if (i %% 50 == 0) message(sprintf("[%d/%d] %s %s", i, nrow(jobs), job$lawd_cd, job$month))

  res <- tryCatch(fetch_month(job$lawd_cd, job$month),
                  error = function(e) { message("  failed: ", conditionMessage(e)); NULL })
  if (is.null(res)) next                            # re-run the script later

  # An empty month is saved as a header-only file so it is not requested again
  out <- res$data |> mutate(query_lawd_cd = job$lawd_cd, query_month = job$month)
  write_csv(out, file)

  log_rows[[length(log_rows) + 1]] <- tibble(
    lawd_cd = job$lawd_cd, month = job$month,
    expected = res$total, received = nrow(res$data), downloaded_at = Sys.time()
  )
  Sys.sleep(0.2)
}


# ---- Download log and checks ---------------------------------------------------

# One row per district-month: a re-download replaces the earlier entry
log_file <- file.path(dir_output, "download_log.csv")
new_log  <- bind_rows(log_rows)
if (nrow(new_log) > 0) {
  old_log <- if (file.exists(log_file)) read_csv(log_file, col_types = cols(.default = "c")) else tibble()
  bind_rows(old_log, mutate(new_log, across(everything(), as.character))) |>
    arrange(lawd_cd, month, as.POSIXct(downloaded_at)) |>
    slice_tail(n = 1, by = c(lawd_cd, month)) |>
    write_csv(log_file)
}

missing <- jobs |>
  filter(!file.exists(file.path(dir_raw, sprintf("trade_%s_%s.csv", lawd_cd, month))))
message(sprintf("Files still missing: %d of %d", nrow(missing), nrow(jobs)))
if (nrow(missing) > 0) print(missing, n = 20)

if (file.exists(log_file)) {
  short <- read_csv(log_file, col_types = cols(.default = "c")) |>
    filter(as.integer(received) != as.integer(expected),
           file.exists(file.path(dir_raw, sprintf("trade_%s_%s.csv", lawd_cd, month))))
  if (nrow(short) > 0) {
    warning(sprintf("%d district-months returned fewer rows than totalCount; delete those files and re-run.", nrow(short)))
    print(short)
  }
}
