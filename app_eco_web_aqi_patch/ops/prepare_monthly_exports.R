library(openxlsx)

source("/home/vc/app_eco_web/app/server.R")

args <- commandArgs(trailingOnly = TRUE)
city <- if (length(args) >= 1) args[[1]] else "г. Астана"
with_raw20 <- "--raw20" %in% args

months <- Sys.glob(file.path(DATA_DIR, "[0-9][0-9][0-9][0-9]", "[0-9][0-9]"))
months <- months[dir.exists(months)]
months <- sort(months)

city_key <- whole_city_selection_key(character(0), city)
cat("city:", city, "\n")
cat("city_key:", city_key, "\n")
cat("months:", length(months), "\n")

for (month_dir in months) {
  year_val <- basename(dirname(month_dir))
  month_val <- basename(month_dir)
  ym <- paste(year_val, month_val, sep = "-")
  cat(format(Sys.time(), "[%F %T]"), "month", ym, "\n")

  hourly_month <- file.path(month_dir, "hourly.xlsx")
  if (!file.exists(hourly_month)) {
    dfh <- read_hourly_month(year_val, month_val)
    if (!is.null(dfh) && nrow(dfh) > 0) {
      dfh <- dfh[order(dfh$StationId, dfh$hour_ts), , drop = FALSE]
      write.xlsx(dfh, hourly_month, overwrite = TRUE)
      cat("  hourly month rows:", nrow(dfh), "\n")
    }
  } else {
    dfh <- NULL
    cat("  hourly month exists\n")
  }

  if (!is.na(city_key)) {
    hourly_cache <- month_export_cache_path("hourly", ym, city_key)
    if (!file.exists(hourly_cache)) {
      if (!exists("dfh") || is.null(dfh)) dfh <- read_hourly_month(year_val, month_val)
      if (!is.null(dfh) && nrow(dfh) > 0) {
        out <- filter_download_df(dfh, character(0), city)
        dir.create(dirname(hourly_cache), recursive = TRUE, showWarnings = FALSE)
        write.xlsx(out, hourly_cache, overwrite = TRUE)
        cat("  hourly city cache rows:", nrow(out), "\n")
      }
    } else {
      cat("  hourly city cache exists\n")
    }

    if (with_raw20) {
      raw_cache <- month_export_cache_path("raw20", ym, city_key)
      if (!file.exists(raw_cache)) {
        raw <- read_raw20_month(year_val, month_val)
        if (!is.null(raw) && nrow(raw) > 0) {
          out <- filter_download_df(raw, character(0), city)
          dir.create(dirname(raw_cache), recursive = TRUE, showWarnings = FALSE)
          write.xlsx(out, raw_cache, overwrite = TRUE)
          cat("  raw20 city cache rows:", nrow(out), "\n")
          rm(raw, out)
          gc(FALSE)
        }
      } else {
        cat("  raw20 city cache exists\n")
      }
    }
  }

  rm(dfh)
  gc(FALSE)
}

cat(format(Sys.time(), "[%F %T]"), "prepare exports done\n")
