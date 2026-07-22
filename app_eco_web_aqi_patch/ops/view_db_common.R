BASE_DIR <- Sys.getenv("APP_ECO_WEB_DIR", unset = "/home/vc/app_eco_web")
DATA_DIR <- file.path(BASE_DIR, "data")
CACHE_DIR <- file.path(BASE_DIR, "cache")
VIEW_DB <- file.path(CACHE_DIR, "view.duckdb")

suppressPackageStartupMessages({
  library(DBI)
  library(duckdb)
  library(openxlsx)
})

poll_cols <- c("NO2", "CO", "SO2", "O3", "PM10", "PM2.5")
raw_value_cols <- c("value", "minimum", "maximum")

raw_col <- function(pollutant, field) {
  paste0(pollutant, "_", field)
}

rbind_fill <- function(parts) {
  parts <- Filter(function(x) !is.null(x) && nrow(x) > 0, parts)
  if (length(parts) == 0) return(data.frame())

  all_cols <- unique(unlist(lapply(parts, names), use.names = FALSE))
  parts <- lapply(parts, function(x) {
    for (cc in setdiff(all_cols, names(x))) x[[cc]] <- NA
    x[, all_cols, drop = FALSE]
  })
  do.call(rbind, parts)
}

read_xlsx_safe <- function(path) {
  if (!file.exists(path)) return(data.frame())
  tryCatch(openxlsx::read.xlsx(path, check.names = FALSE), error = function(e) {
    message("Read error ", path, ": ", e$message)
    data.frame()
  })
}

as_int <- function(x) suppressWarnings(as.integer(x))
as_num <- function(x) suppressWarnings(as.numeric(x))
as_chr <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- NA_character_
  x
}

table_schema <- function(table) {
  if (identical(table, "raw20")) {
    cols <- c(
      "StationId", "time_ts", "dt_20min", "hour_ts", "date_str", "year_str", "month_str",
      as.vector(unlist(lapply(poll_cols, function(pc) raw_col(pc, raw_value_cols)), use.names = FALSE))
    )
    out <- data.frame(matrix(nrow = 0, ncol = length(cols)), check.names = FALSE)
    names(out) <- cols
    return(normalize_table(out, table))
  }

  if (identical(table, "hourly")) {
    cols <- c(
      "StationId", "hour_ts", "dt_hour", "date_str", "year_str", "month_str",
      poll_cols, "ikv_total", "ikv_label", "ikv_dominant"
    )
    out <- data.frame(matrix(nrow = 0, ncol = length(cols)), check.names = FALSE)
    names(out) <- cols
    return(normalize_table(out, table))
  }

  cols <- c(
    "StationId", "date_str", "year_str", "month_str", "hours_count", "intervals_count",
    "days_count", "ikv_total", "ikv_label", "ikv_dominant",
    paste0(poll_cols, "_avg"), paste0(poll_cols, "_ikv")
  )
  out <- data.frame(matrix(nrow = 0, ncol = length(cols)), check.names = FALSE)
  names(out) <- cols
  normalize_table(out, table)
}

normalize_table <- function(df, table) {
  if (is.null(df)) df <- data.frame()

  schema_names <- if (identical(table, "raw20")) {
    c(
      "StationId", "time_ts", "dt_20min", "hour_ts", "date_str", "year_str", "month_str",
      as.vector(unlist(lapply(poll_cols, function(pc) raw_col(pc, raw_value_cols)), use.names = FALSE))
    )
  } else if (identical(table, "hourly")) {
    c(
      "StationId", "hour_ts", "dt_hour", "date_str", "year_str", "month_str",
      poll_cols, "ikv_total", "ikv_label", "ikv_dominant"
    )
  } else {
    c(
      "StationId", "date_str", "year_str", "month_str", "hours_count", "intervals_count",
      "days_count", "ikv_total", "ikv_label", "ikv_dominant",
      paste0(poll_cols, "_avg"), paste0(poll_cols, "_ikv")
    )
  }

  for (cc in schema_names) {
    if (!cc %in% names(df)) df[[cc]] <- NA
  }
  df <- df[, schema_names, drop = FALSE]

  if ("StationId" %in% names(df)) df$StationId <- as_int(df$StationId)
  for (cc in intersect(c("time_ts", "hour_ts"), names(df))) df[[cc]] <- as_num(df[[cc]])
  for (cc in intersect(c("dt_20min", "dt_hour", "date_str", "year_str", "month_str", "ikv_label", "ikv_dominant"), names(df))) {
    df[[cc]] <- as_chr(df[[cc]])
  }

  numeric_cols <- setdiff(names(df), c("dt_20min", "dt_hour", "date_str", "year_str", "month_str", "ikv_label", "ikv_dominant"))
  numeric_cols <- setdiff(numeric_cols, "StationId")
  for (cc in numeric_cols) df[[cc]] <- as_num(df[[cc]])

  df
}

table_month_file <- function(table, ym) {
  year_val <- substr(ym, 1, 4)
  month_val <- substr(ym, 6, 7)
  file_name <- switch(table, raw20 = "raw_20min.xlsx", hourly = "hourly.xlsx", daily = "daily_summary.xlsx")
  file.path(DATA_DIR, year_val, month_val, file_name)
}

month_dates <- function(ym) {
  first_day <- as.Date(paste0(ym, "-01"))
  last_day <- seq(first_day, by = "month", length.out = 2)[2] - 1
  seq(first_day, last_day, by = "day")
}

read_table_month <- function(table, ym) {
  month_file <- table_month_file(table, ym)
  if (file.exists(month_file)) {
    return(normalize_table(read_xlsx_safe(month_file), table))
  }

  if (identical(table, "daily")) return(table_schema(table))

  file_name <- if (identical(table, "raw20")) "raw_20min.xlsx" else "hourly.xlsx"
  files <- file.path(DATA_DIR, substr(ym, 1, 4), substr(ym, 6, 7), format(month_dates(ym), "%d"), file_name)
  files <- files[file.exists(files)]
  normalize_table(rbind_fill(lapply(files, read_xlsx_safe)), table)
}

read_table_dates <- function(table, dates) {
  dates <- as.Date(dates)
  dates <- dates[!is.na(dates)]
  if (length(dates) == 0) return(table_schema(table))

  if (identical(table, "daily")) {
    months <- unique(format(dates, "%Y-%m"))
    df <- rbind_fill(lapply(months, function(ym) read_table_month(table, ym)))
    return(filter_dates(normalize_table(df, table), min(dates), max(dates)))
  }

  file_name <- if (identical(table, "raw20")) "raw_20min.xlsx" else "hourly.xlsx"
  files <- file.path(
    DATA_DIR,
    format(dates, "%Y"),
    format(dates, "%m"),
    format(dates, "%d"),
    file_name
  )
  existing <- files[file.exists(files)]
  df <- normalize_table(rbind_fill(lapply(existing, read_xlsx_safe)), table)

  missing_dates <- dates[!file.exists(files)]
  if (length(missing_dates) > 0) {
    months <- unique(format(missing_dates, "%Y-%m"))
    fallback <- rbind_fill(lapply(months, function(ym) read_table_month(table, ym)))
    fallback <- filter_dates(normalize_table(fallback, table), min(missing_dates), max(missing_dates))
    df <- rbind_fill(list(df, fallback))
  }

  filter_dates(normalize_table(df, table), min(dates), max(dates))
}

available_months <- function() {
  years <- list.dirs(DATA_DIR, full.names = FALSE, recursive = FALSE)
  years <- years[grepl("^[0-9]{4}$", years)]
  out <- character(0)
  for (yy in years) {
    months <- list.dirs(file.path(DATA_DIR, yy), full.names = FALSE, recursive = FALSE)
    months <- months[grepl("^[0-9]{2}$", months)]
    out <- c(out, paste(yy, months, sep = "-"))
  }
  sort(unique(out))
}

filter_dates <- function(df, from_date, to_date) {
  if (nrow(df) == 0 || !"date_str" %in% names(df)) return(df)
  row_dates <- suppressWarnings(as.Date(df$date_str))
  keep <- !is.na(row_dates) & row_dates >= as.Date(from_date) & row_dates <= as.Date(to_date)
  df[keep, , drop = FALSE]
}

connect_view_db <- function(path = VIEW_DB, read_only = FALSE) {
  DBI::dbConnect(duckdb::duckdb(), dbdir = path, read_only = read_only)
}

disconnect_view_db <- function(con) {
  try(DBI::dbDisconnect(con, shutdown = TRUE), silent = TRUE)
}

quoted_table <- function(table) {
  DBI::dbQuoteIdentifier(DBI::ANSI(), table)
}

create_view_indexes <- function(con) {
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS raw20_date_station ON raw20(date_str, StationId)")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS raw20_station_time ON raw20(StationId, time_ts)")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS hourly_date_station ON hourly(date_str, StationId)")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS hourly_station_time ON hourly(StationId, hour_ts)")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS daily_date_station ON daily(date_str, StationId)")
  invisible(TRUE)
}

refresh_meta <- function(con) {
  stats <- data.frame(
    key = c("built_at", "raw20_rows", "hourly_rows", "daily_rows", "min_date", "max_date"),
    value = c(
      format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      as.character(DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM raw20")$n[1]),
      as.character(DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM hourly")$n[1]),
      as.character(DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM daily")$n[1]),
      as.character(DBI::dbGetQuery(con, "SELECT MIN(date_str) AS d FROM daily")$d[1]),
      as.character(DBI::dbGetQuery(con, "SELECT MAX(date_str) AS d FROM daily")$d[1])
    ),
    stringsAsFactors = FALSE
  )
  DBI::dbWriteTable(con, "meta", stats, overwrite = TRUE)
  invisible(stats)
}
