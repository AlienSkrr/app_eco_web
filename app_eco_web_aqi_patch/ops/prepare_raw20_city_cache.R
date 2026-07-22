library(openxlsx)

source("/home/vc/app_eco_web/app/server.R")

args <- commandArgs(trailingOnly = TRUE)
city <- if (length(args) >= 1) args[[1]] else "г. Астана"
years <- if (length(args) >= 2) strsplit(args[[2]], ",", fixed = TRUE)[[1]] else c("2025")

city_key <- whole_city_selection_key(character(0), city)
if (is.na(city_key)) stop("No whole-city key for city: ", city)

months <- unlist(lapply(years, function(yy) Sys.glob(file.path(DATA_DIR, yy, "[0-9][0-9]"))), use.names = FALSE)
months <- months[dir.exists(months)]
months <- sort(months)

cat("city:", city, "\n")
cat("city_key:", city_key, "\n")
cat("months:", length(months), "\n")

for (month_dir in months) {
  year_val <- basename(dirname(month_dir))
  month_val <- basename(month_dir)
  ym <- paste(year_val, month_val, sep = "-")
  raw_cache <- month_export_cache_path("raw20", ym, city_key)

  cat(format(Sys.time(), "[%F %T]"), "month", ym, "\n")
  if (file.exists(raw_cache)) {
    cat("  raw20 city cache exists\n")
    next
  }

  raw <- read_raw20_month(year_val, month_val)
  if (is.null(raw) || nrow(raw) == 0) {
    cat("  no raw20 data\n")
    next
  }

  out <- filter_download_df(raw, character(0), city)
  dir.create(dirname(raw_cache), recursive = TRUE, showWarnings = FALSE)
  write.xlsx(out, raw_cache, overwrite = TRUE)
  cat("  raw20 city cache rows:", nrow(out), "\n")
  rm(raw, out)
  gc(FALSE)
}

cat(format(Sys.time(), "[%F %T]"), "prepare raw20 cache done\n")
