source("/home/vc/app_eco_web/app/server.R")

make_zip_from_files <- function(kind, start_date, end_date, city = "г. Астана") {
  dates <- seq(as.Date(start_date), as.Date(end_date), by = "day")
  months <- unique(format(dates, "%Y-%m"))
  key <- whole_city_selection_key(character(0), city)
  tmp_dir <- tempfile(paste0(kind, "_zip_test_"))
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE), add = TRUE)
  files <- character(0)
  for (ym in months) {
    cache <- month_export_cache_path(kind, ym, key)
    if (!file.exists(cache)) stop("cache missing: ", cache)
    out <- file.path(tmp_dir, paste0(kind, "_", ym, ".xlsx"))
    file.copy(cache, out, overwrite = TRUE)
    files <- c(files, out)
  }
  zip_file <- tempfile(paste0(kind, "_"), fileext = ".zip")
  zip_output_files(zip_file, files)
  data.frame(kind = kind, months = length(files), zip_exists = file.exists(zip_file), zip_size = file.info(zip_file)$size)
}

print(make_zip_from_files("hourly", "2025-01-01", "2025-06-30"))
print(make_zip_from_files("hourly", "2025-01-01", "2025-12-31"))
print(make_zip_from_files("raw20", "2025-01-01", "2025-12-31"))
