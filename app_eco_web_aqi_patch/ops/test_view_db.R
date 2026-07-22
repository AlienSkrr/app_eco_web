#!/usr/bin/env Rscript

source(file.path(Sys.getenv("APP_ECO_WEB_DIR", unset = "/home/vc/app_eco_web"), "ops", "view_db_common.R"))

stopifnot(file.exists(VIEW_DB))

con <- connect_view_db(VIEW_DB, read_only = TRUE)

print(DBI::dbGetQuery(con, "SELECT * FROM meta"))

sample_date <- "2025-01-01"
raw_xlsx <- file.path(DATA_DIR, "2025", "01", "01", "raw_20min.xlsx")
hourly_xlsx <- file.path(DATA_DIR, "2025", "01", "01", "hourly.xlsx")
daily_xlsx <- file.path(DATA_DIR, "2025", "01", "daily_summary.xlsx")

raw_excel <- read_xlsx_safe(raw_xlsx)
hourly_excel <- read_xlsx_safe(hourly_xlsx)
daily_excel <- read_xlsx_safe(daily_xlsx)
sid <- as.integer(raw_excel$StationId[which(!is.na(raw_excel$StationId))[1]])

raw_db <- DBI::dbGetQuery(
  con,
  paste0("SELECT * FROM raw20 WHERE date_str = '", sample_date, "' AND StationId = ", sid, " ORDER BY time_ts")
)
raw_excel_sid <- raw_excel[as.integer(raw_excel$StationId) == sid, , drop = FALSE]
stopifnot(nrow(raw_db) == nrow(raw_excel_sid))

hourly_db <- DBI::dbGetQuery(
  con,
  paste0("SELECT * FROM hourly WHERE date_str = '", sample_date, "' AND StationId = ", sid, " ORDER BY hour_ts")
)
hourly_excel_sid <- hourly_excel[as.integer(hourly_excel$StationId) == sid, , drop = FALSE]
stopifnot(nrow(hourly_db) == nrow(hourly_excel_sid))

daily_db <- DBI::dbGetQuery(
  con,
  paste0("SELECT * FROM daily WHERE date_str = '", sample_date, "' AND StationId = ", sid)
)
daily_excel_sid <- daily_excel[as.integer(daily_excel$StationId) == sid & daily_excel$date_str == sample_date, , drop = FALSE]
stopifnot(nrow(daily_db) == nrow(daily_excel_sid))

timing_hourly <- system.time({
  one_station_hourly <- DBI::dbGetQuery(
    con,
    paste0("SELECT * FROM hourly WHERE date_str >= '2025-01-01' AND date_str <= '2025-06-30' AND StationId = ", sid)
  )
})

timing_raw20 <- system.time({
  one_station_raw20 <- DBI::dbGetQuery(
    con,
    paste0("SELECT * FROM raw20 WHERE date_str >= '2025-01-01' AND date_str <= '2025-12-31' AND StationId = ", sid)
  )
})

cat("SAMPLE_STATION", sid, "\n")
cat("RAW20_DAY_ROWS", nrow(raw_db), "\n")
cat("HOURLY_DAY_ROWS", nrow(hourly_db), "\n")
cat("DAILY_DAY_ROWS", nrow(daily_db), "\n")
cat("HOURLY_6M_ROWS", nrow(one_station_hourly), "ELAPSED", timing_hourly[["elapsed"]], "\n")
cat("RAW20_YEAR_ROWS", nrow(one_station_raw20), "ELAPSED", timing_raw20[["elapsed"]], "\n")
disconnect_view_db(con)
cat("VIEW_DB_TEST_OK\n")
