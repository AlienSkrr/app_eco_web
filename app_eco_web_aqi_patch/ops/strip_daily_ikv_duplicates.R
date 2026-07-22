library(openxlsx)

base_dir <- "/home/vc/app_eco_web"
files <- Sys.glob(file.path(base_dir, "data", "[0-9][0-9][0-9][0-9]", "[0-9][0-9]", "daily_summary.xlsx"))
updated <- 0L

for (path in files) {
  df <- tryCatch(read.xlsx(path), error = function(e) NULL)
  if (is.null(df) || nrow(df) == 0) next

  drop_cols <- intersect(c("ikv_max", "ikv_avg"), names(df))
  if (length(drop_cols) == 0) next

  df <- df[, setdiff(names(df), drop_cols), drop = FALSE]
  tmp <- paste0(path, ".tmp")
  write.xlsx(df, tmp, overwrite = TRUE)
  file.rename(tmp, path)
  updated <- updated + 1L
}

cat("daily_summary files checked:", length(files), "\n")
cat("daily_summary files updated:", updated, "\n")
