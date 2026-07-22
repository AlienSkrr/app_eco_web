source("/home/vc/app_eco_web/app/server.R")

dates <- seq(as.Date("2025-01-01"), as.Date("2025-01-07"), by = "day")
tmp_dir <- tempfile("eco_hourly_test_")
dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)

df <- read_hourly_dates(dates)
df <- filter_date_str_range(df, dates)
df <- filter_download_df(df, character(0), "ALL")

out_file <- file.path(tmp_dir, "eco_hourly_2025-01.xlsx")
write.xlsx(df, out_file, overwrite = TRUE)

zip_file <- tempfile("eco_hourly_test_", fileext = ".zip")
zip_output_files(zip_file, out_file)

cat("rows:", nrow(df), "\n")
cat("xlsx_exists:", file.exists(out_file), "\n")
cat("zip_exists:", file.exists(zip_file), "\n")
cat("zip_size:", file.info(zip_file)$size, "\n")
