#!/usr/bin/env Rscript

source("/home/vc/app_eco_web/app/server.R")

sid <- 2L

timed <- function(label, expr) {
  elapsed <- system.time(value <- expr)[["elapsed"]]
  cat(label, "ROWS", nrow(value), "ELAPSED", elapsed, "\n")
  value
}

hourly_hist <- timed("SERVER_HOURLY_6M_DB", read_hourly_range(c("2025-01-01", "2025-06-30"), sid))
raw20_hist <- timed("SERVER_RAW20_YEAR_DB", read_raw20_range(c("2025-01-01", "2025-12-31"), sid))
daily_hist <- timed("SERVER_DAILY_RANGE_DB", read_daily_range(c("2025-01-01", as.character(Sys.Date() - 2)), sid))
hourly_recent <- timed("SERVER_HOURLY_RECENT_EXCEL", read_hourly_range(c(Sys.Date() - 1, Sys.Date()), sid))
raw20_recent <- timed("SERVER_RAW20_RECENT_EXCEL", read_raw20_range(c(Sys.Date() - 1, Sys.Date()), sid))

stopifnot(nrow(hourly_hist) > 0)
stopifnot(nrow(raw20_hist) > 0)
stopifnot(nrow(daily_hist) > 0)
if (!is.null(.view_db_env$con) && DBI::dbIsValid(.view_db_env$con)) {
  DBI::dbDisconnect(.view_db_env$con, shutdown = TRUE)
}
cat("SERVER_FAST_READS_OK\n")
