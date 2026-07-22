#!/usr/bin/env Rscript

BASE_DIR <- "/home/vc/app_eco_web"
DATA_DIR <- file.path(BASE_DIR, "data")
REF_DIR <- file.path(BASE_DIR, "ref")
ENV_FILE <- file.path(BASE_DIR, ".Renviron")

if (file.exists(ENV_FILE)) {
  readRenviron(ENV_FILE)
}

source(file.path(BASE_DIR, "processing", "ikv_calc.R"))

suppressPackageStartupMessages({
  library(rJava)
  library(RJDBC)
  library(openxlsx)
})

poll_cols <- c("NO2", "CO", "SO2", "O3", "PM10", "PM2.5")
gas_poll_cols <- c("NO2", "CO", "SO2", "O3")
pm_poll_cols <- c("PM10", "PM2.5")
raw_value_cols <- c("Value", "Minimum", "Maximum")
component_ids <- names(component_map)[component_map %in% poll_cols]
report_poll_order <- c("SO2", "PM2.5", "PM10", "NO2", "CO", "O3")
report_poll_cols <- list(
  SO2 = c(4, 5), "PM2.5" = c(6, 7), PM10 = c(8, 9),
  NO2 = c(10, 11), CO = c(12, 13), O3 = c(14, 15)
)
month_names_ru <- c(
  "январь", "февраль", "март", "апрель", "май", "июнь",
  "июль", "август", "сентябрь", "октябрь", "ноябрь", "декабрь"
)

cat(format(Sys.time(), "[%Y-%m-%d %H:%M:%S]"), "fetch.R start\n", sep = "")

get_env <- function(name, default = NA_character_) {
  value <- Sys.getenv(name, unset = NA_character_)
  if (is.na(value) || !nzchar(value)) default else value
}

args <- commandArgs(trailingOnly = TRUE)

arg_value <- function(flag, default = NA_character_) {
  prefixed <- paste0(flag, "=")
  idx <- grep(paste0("^", prefixed), args)
  if (length(idx) > 0) return(sub(paste0("^", prefixed), "", args[idx[1]]))

  idx <- which(args == flag)
  if (length(idx) > 0 && idx[1] < length(args)) return(args[idx[1] + 1])
  default
}

date_start_utc <- function(date_value) {
  as.integer(as.numeric(as.POSIXct(paste(as.Date(date_value), "00:00:00"), tz = "UTC")) - 18000L)
}

date_end_utc <- function(date_value) {
  next_day <- as.Date(date_value) + 1
  as.integer(as.numeric(as.POSIXct(paste(next_day, "00:00:00"), tz = "UTC")) - 18000L - 1L)
}

jdbc_jar <- get_env("ECOWEB_JDBC_JAR")
db_url <- get_env("ECOWEB_DB_URL")
db_user <- get_env("ECOWEB_DB_USER")
db_password <- get_env("ECOWEB_DB_PASSWORD")
lookback_hours <- suppressWarnings(as.numeric(get_env("ECOWEB_LOOKBACK_HOURS", "8")))
if (!is.finite(lookback_hours) || lookback_hours <= 0) lookback_hours <- 8
from_arg <- arg_value("--from")
to_arg <- arg_value("--to")
from_ts_arg <- suppressWarnings(as.numeric(arg_value("--from-ts")))
to_ts_arg <- suppressWarnings(as.numeric(arg_value("--to-ts")))
rebuild_only <- "--rebuild-only" %in% args
skip_rebuild <- "--skip-rebuild" %in% args
period_report_only <- "--period-report" %in% args
period_report_unfiltered_only <- "--period-report-unfiltered" %in% args
replace_outputs <- "--replace" %in% args
out_arg <- arg_value("--out")
station_ids_arg <- arg_value("--station-ids")

if (!rebuild_only && !period_report_only) {
  if (is.na(jdbc_jar) || !nzchar(jdbc_jar)) {
    cat("ECOWEB_JDBC_JAR is not configured\n")
    quit(status = 1)
  }
  if (!file.exists(jdbc_jar)) {
    cat("JDBC jar not found:", jdbc_jar, "\n")
    quit(status = 1)
  }
  if (is.na(db_url) || !nzchar(db_url)) {
    cat("ECOWEB_DB_URL is not configured\n")
    quit(status = 1)
  }
  if (is.na(db_user) || !nzchar(db_user)) {
    cat("ECOWEB_DB_USER is not configured\n")
    quit(status = 1)
  }
  if (is.na(db_password) || !nzchar(db_password)) {
    cat("ECOWEB_DB_PASSWORD is not configured\n")
    quit(status = 1)
  }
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

sort_df <- function(df, cols) {
  cols <- intersect(cols, names(df))
  if (nrow(df) == 0 || length(cols) == 0) return(df)
  df[do.call(order, df[, cols, drop = FALSE]), , drop = FALSE]
}

read_xlsx_safe <- function(path) {
  if (!file.exists(path)) return(data.frame())
  tryCatch(read.xlsx(path), error = function(e) {
    cat("Read error", path, ":", e$message, "\n")
    data.frame()
  })
}

write_xlsx_safe <- function(df, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(pattern = paste0(basename(path), "."), tmpdir = dirname(path), fileext = ".tmp.xlsx")
  backup <- paste0(path, ".bak_last")
  tryCatch({
    write.xlsx(df, tmp, overwrite = TRUE)
    if (file.exists(path)) {
      file.copy(path, backup, overwrite = TRUE)
      if (unlink(path) != 0) stop("Could not remove old file before replace")
    }
    if (!file.rename(tmp, path)) {
      file.copy(tmp, path, overwrite = TRUE)
    }
  }, error = function(e) {
    cat("Write error", path, ":", e$message, "\n")
  }, finally = {
    if (file.exists(tmp)) unlink(tmp)
  })
  ok <- file.exists(path) && is.finite(file.info(path)$size) && file.info(path)$size > 0
  if (!ok && file.exists(backup)) {
    file.copy(backup, path, overwrite = TRUE)
    ok <- file.exists(path) && is.finite(file.info(path)$size) && file.info(path)$size > 0
  }
  if (ok && file.exists(backup)) unlink(backup)
  if (!ok) stop("Failed to write ", path)
}

update_view_db_cache <- function(from_date, to_date) {
  enabled <- tolower(Sys.getenv("APP_ECO_WEB_UPDATE_VIEW_DB", unset = "false")) %in% c("1", "true", "yes", "y")
  if (!enabled) {
    cat("View DB cron update disabled; recent dates are read from daily Excel files\n")
    return(invisible(FALSE))
  }

  script <- file.path(BASE_DIR, "ops", "update_view_db.R")
  db_path <- file.path(BASE_DIR, "cache", "view.duckdb")
  if (!file.exists(script)) {
    cat("View DB update script not found, skip cache update\n")
    return(invisible(FALSE))
  }
  if (!file.exists(db_path)) {
    cat("View DB not found, skip cache update:", db_path, "\n")
    return(invisible(FALSE))
  }

  from_date <- format(as.Date(from_date), "%Y-%m-%d")
  to_date <- format(as.Date(to_date), "%Y-%m-%d")
  cat("Updating view DB cache:", from_date, "to", to_date, "\n")

  result <- tryCatch(
    system2("Rscript", c(script, "--from", from_date, "--to", to_date), stdout = TRUE, stderr = TRUE),
    error = function(e) e$message
  )
  status <- attr(result, "status")
  if (is.null(status)) status <- 0L
  if (!identical(as.integer(status), 0L)) {
    cat("View DB cache update failed with status", status, "\n")
  }
  if (length(result) > 0) cat(paste(utils::tail(result, 20), collapse = "\n"), "\n")
  invisible(identical(as.integer(status), 0L))
}

make_key <- function(df, key_cols) {
  if (nrow(df) == 0) return(character(0))
  values <- lapply(key_cols, function(k) {
    if (k %in% names(df)) as.character(df[[k]]) else rep("", nrow(df))
  })
  do.call(paste, c(values, sep = "\r"))
}

merge_and_write <- function(new_rows, xlsx_path, key_cols, sort_cols = key_cols) {
  old <- read_xlsx_safe(xlsx_path)
  if (nrow(old) > 0) {
    old <- old[!make_key(old, key_cols) %in% make_key(new_rows, key_cols), , drop = FALSE]
  }
  merged <- rbind_fill(list(old, new_rows))
  merged <- sort_df(merged, sort_cols)
  write_xlsx_safe(merged, xlsx_path)
  merged
}

same_value <- function(x, y) {
  if (is.na(y)) is.na(x) else x == y
}

summarise_hourly <- function(df, period_cols) {
  if (is.null(df) || nrow(df) == 0) return(data.frame())

  for (cc in c("StationId", "hour_ts", "date_str", "ikv_total", poll_cols)) {
    if (!cc %in% names(df)) df[[cc]] <- NA
  }
  if (!"year_str" %in% names(df) && "date_str" %in% names(df)) {
    df$year_str <- substr(df$date_str, 1, 4)
  }
  if (!"month_str" %in% names(df) && "date_str" %in% names(df)) {
    df$month_str <- substr(df$date_str, 6, 7)
  }

  keys <- unique(df[, period_cols, drop = FALSE])
  keys <- sort_df(keys, period_cols)
  out <- vector("list", nrow(keys))

  for (i in seq_len(nrow(keys))) {
    mask <- rep(TRUE, nrow(df))
    for (cc in period_cols) {
      mask <- mask & same_value(df[[cc]], keys[[cc]][i])
    }
    sub <- df[mask, , drop = FALSE]
    row <- keys[i, , drop = FALSE]

    row$hours_count <- length(unique(sub$hour_ts[!is.na(sub$hour_ts)]))
    row$days_count <- length(unique(sub$date_str[!is.na(sub$date_str)]))

    ikv <- suppressWarnings(as.numeric(sub$ikv_total))
    ikv <- ikv[is.finite(ikv)]
    row$ikv_max <- if (length(ikv) > 0) round(max(ikv), 2) else NA_real_
    row$ikv_avg <- if (length(ikv) > 0) round(mean(ikv), 2) else NA_real_

    for (pc in poll_cols) {
      vals <- suppressWarnings(as.numeric(sub[[pc]]))
      vals <- vals[is.finite(vals)]
      row[[paste0(pc, "_avg")]] <- if (length(vals) > 0) round(mean(vals), 6) else NA_real_
    }
    out[[i]] <- row
  }

  rbind_fill(out)
}

finite_values <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  x[is.finite(x)]
}

max_or_na <- function(x) {
  x <- finite_values(x)
  if (length(x) == 0) NA_real_ else max(x)
}

mean_or_na <- function(x) {
  x <- finite_values(x)
  if (length(x) == 0) NA_real_ else mean(x)
}

min_or_na <- function(x) {
  x <- finite_values(x)
  if (length(x) == 0) NA_real_ else min(x)
}

percentile_or_na <- function(x, p) {
  x <- finite_values(x)
  if (length(x) == 0) return(NA_real_)
  as.numeric(stats::quantile(x, probs = p, na.rm = TRUE, names = FALSE, type = 7))
}

station_ref <- function() {
  f <- file.path(REF_DIR, "ss.xlsx")
  if (!file.exists(f)) return(data.frame())
  ref <- tryCatch(read.xlsx(f), error = function(e) data.frame())
  if (nrow(ref) == 0 || !"StationId" %in% names(ref)) return(data.frame())
  ref$StationId <- as.integer(ref$StationId)
  ref$city <- if ("city" %in% names(ref)) as.character(ref$city) else ""
  ref$PNZ <- if ("PNZ" %in% names(ref)) as.character(ref$PNZ) else ""
  ref$adress <- if ("adress" %in% names(ref)) as.character(ref$adress) else ""
  ref$pnz_num <- suppressWarnings(as.integer(gsub("[^0-9]", "", ref$PNZ)))
  ref
}

selected_station_ref <- function(station_ids = integer(0)) {
  ref <- station_ref()
  if (nrow(ref) == 0) return(ref)
  if (length(station_ids) > 0) {
    ref <- ref[ref$StationId %in% station_ids, , drop = FALSE]
  }
  if (nrow(ref) == 0) return(ref)
  ref <- ref[order(ref$city, ref$pnz_num, ref$StationId), , drop = FALSE]
  rownames(ref) <- NULL
  ref
}

report_station_ref <- function(station_ids = integer(0), data_station_ids = integer(0)) {
  ref <- station_ref()
  if (nrow(ref) == 0) return(ref)
  if (length(station_ids) > 0) {
    ref <- ref[ref$StationId %in% station_ids, , drop = FALSE]
  } else if (length(data_station_ids) > 0) {
    ref <- ref[ref$StationId %in% data_station_ids, , drop = FALSE]
  }
  if (nrow(ref) == 0) return(ref)
  ref <- ref[order(ref$city, ref$pnz_num, ref$StationId), , drop = FALSE]
  rownames(ref) <- NULL
  ref
}

clean_sheet_part <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- gsub("^г[.]\\s*", "", x)
  x <- gsub("[:\\\\/?*\\[\\]]", " ", x)
  x <- gsub("\\s+", " ", x)
  trimws(x)
}

station_display_name <- function(st_ref) {
  city <- if ("city" %in% names(st_ref)) as.character(st_ref$city[1]) else ""
  pnz <- if ("PNZ" %in% names(st_ref)) as.character(st_ref$PNZ[1]) else ""
  sid <- if ("StationId" %in% names(st_ref)) as.character(st_ref$StationId[1]) else ""
  label <- trimws(paste(city, pnz))
  if (!nzchar(label)) label <- paste0("Станция ", sid)
  label
}

station_sheet_name <- function(st_ref, suffix = "") {
  sid <- if ("StationId" %in% names(st_ref)) as.character(st_ref$StationId[1]) else ""
  pnz <- if ("PNZ" %in% names(st_ref)) clean_sheet_part(st_ref$PNZ[1]) else ""
  city <- if ("city" %in% names(st_ref)) clean_sheet_part(st_ref$city[1]) else ""
  label <- trimws(paste(paste0("ID", sid), pnz, city, suffix))
  if (!nzchar(label)) label <- paste0("ID", sid)
  substr(label, 1, 31)
}

days_in_month <- function(year_str, month_str) {
  start <- as.Date(sprintf("%s-%s-01", year_str, month_str))
  next_month <- seq(start, by = "month", length.out = 2)[2]
  as.integer(next_month - start)
}

period_dates_month <- function(year_str, month_str) {
  start <- as.Date(sprintf("%s-%s-01", year_str, month_str))
  seq(start, by = "day", length.out = days_in_month(year_str, month_str))
}

period_dates_year <- function(year_str) {
  start <- as.Date(sprintf("%s-01-01", year_str))
  end <- as.Date(sprintf("%s-12-31", year_str))
  seq(start, end, by = "day")
}

month_title <- function(year_str, month_str) {
  paste0(month_names_ru[as.integer(month_str)], " ", year_str, " года")
}

month_title_cap <- function(year_str, month_str) {
  label <- month_title(year_str, month_str)
  paste0(toupper(substr(label, 1, 1)), substr(label, 2, nchar(label)))
}

daily_summary_from_hourly <- function(df) {
  if (is.null(df) || nrow(df) == 0) return(data.frame())

  for (cc in c("StationId", "hour_ts", "date_str", poll_cols)) {
    if (!cc %in% names(df)) df[[cc]] <- NA
  }
  df$StationId <- as.integer(df$StationId)
  keys <- unique(df[, c("StationId", "date_str"), drop = FALSE])
  keys <- sort_df(keys, c("StationId", "date_str"))
  out <- vector("list", nrow(keys))

  for (i in seq_len(nrow(keys))) {
    sid <- keys$StationId[i]
    date_str <- as.character(keys$date_str[i])
    sub <- df[df$StationId == sid & df$date_str == date_str, , drop = FALSE]
    sub <- sort_df(sub, "hour_ts")

    conc <- c(
      SO2 = max_or_na(sub$SO2),
      "PM2.5" = mean_or_na(sub$PM2.5),
      PM10 = mean_or_na(sub$PM10),
      NO2 = max_or_na(sub$NO2),
      CO = max_or_na(sub$CO),
      O3 = max_or_na(sub$O3)
    )
    ikv <- setNames(sapply(names(conc), function(p) calc_ikv_one(p, conc[[p]])), names(conc))
    ikv_vals <- finite_values(ikv)
    total <- if (length(ikv_vals) == 0) NA_real_ else max(ikv_vals)
    dominant <- if (is.na(total)) NA_character_ else names(ikv)[which.max(ifelse(is.na(ikv), -Inf, ikv))]

    row <- data.frame(
      StationId = sid,
      date_str = date_str,
      year_str = substr(date_str, 1, 4),
      month_str = substr(date_str, 6, 7),
      hours_count = length(unique(sub$hour_ts[!is.na(sub$hour_ts)])),
      days_count = 1,
      ikv_total = round(total, 2),
      ikv_label = ikv_label(total),
      ikv_dominant = dominant,
      SO2_avg = round(conc[["SO2"]], 6),
      PM2.5_avg = round(conc[["PM2.5"]], 6),
      PM10_avg = round(conc[["PM10"]], 6),
      NO2_avg = round(conc[["NO2"]], 6),
      CO_avg = round(conc[["CO"]], 6),
      O3_avg = round(conc[["O3"]], 6),
      SO2_ikv = round(ikv[["SO2"]], 2),
      PM2.5_ikv = round(ikv[["PM2.5"]], 2),
      PM10_ikv = round(ikv[["PM10"]], 2),
      NO2_ikv = round(ikv[["NO2"]], 2),
      CO_ikv = round(ikv[["CO"]], 2),
      O3_ikv = round(ikv[["O3"]], 2),
      stringsAsFactors = FALSE
    )
    out[[i]] <- row
  }

  rbind_fill(out)
}

raw_col <- function(pollutant, field) {
  paste0(pollutant, "_", tolower(field))
}

daily_summary_from_raw20 <- function(df) {
  if (is.null(df) || nrow(df) == 0) return(data.frame())

  for (cc in c("StationId", "time_ts", "hour_ts", "date_str")) {
    if (!cc %in% names(df)) df[[cc]] <- NA
  }
  for (pc in poll_cols) {
    for (vc in raw_value_cols) {
      cc <- raw_col(pc, vc)
      if (!cc %in% names(df)) df[[cc]] <- NA_real_
    }
  }

  df$StationId <- as.integer(df$StationId)
  keys <- unique(df[, c("StationId", "date_str"), drop = FALSE])
  keys <- sort_df(keys, c("StationId", "date_str"))
  out <- vector("list", nrow(keys))

  for (i in seq_len(nrow(keys))) {
    sid <- keys$StationId[i]
    date_str <- as.character(keys$date_str[i])
    sub <- df[df$StationId == sid & df$date_str == date_str, , drop = FALSE]
    sub <- sort_df(sub, "time_ts")

    conc <- c(
      SO2 = max_or_na(sub[[raw_col("SO2", "Value")]]),
      "PM2.5" = mean_or_na(sub[[raw_col("PM2.5", "Value")]]),
      PM10 = mean_or_na(sub[[raw_col("PM10", "Value")]]),
      NO2 = max_or_na(sub[[raw_col("NO2", "Value")]]),
      CO = max_or_na(sub[[raw_col("CO", "Value")]]),
      O3 = max_or_na(sub[[raw_col("O3", "Value")]])
    )
    ikv <- setNames(sapply(names(conc), function(p) calc_ikv_one(p, conc[[p]])), names(conc))
    ikv_vals <- finite_values(ikv)
    total <- if (length(ikv_vals) == 0) NA_real_ else max(ikv_vals)
    dominant <- if (is.na(total)) NA_character_ else names(ikv)[which.max(ifelse(is.na(ikv), -Inf, ikv))]

    row <- data.frame(
      StationId = sid,
      date_str = date_str,
      year_str = substr(date_str, 1, 4),
      month_str = substr(date_str, 6, 7),
      hours_count = length(unique(sub$hour_ts[!is.na(sub$hour_ts)])),
      intervals_count = length(unique(sub$time_ts[!is.na(sub$time_ts)])),
      days_count = 1,
      ikv_total = round(total, 2),
      ikv_label = ikv_label(total),
      ikv_dominant = dominant,
      SO2_avg = round(conc[["SO2"]], 6),
      PM2.5_avg = round(conc[["PM2.5"]], 6),
      PM10_avg = round(conc[["PM10"]], 6),
      NO2_avg = round(conc[["NO2"]], 6),
      CO_avg = round(conc[["CO"]], 6),
      O3_avg = round(conc[["O3"]], 6),
      SO2_ikv = round(ikv[["SO2"]], 2),
      PM2.5_ikv = round(ikv[["PM2.5"]], 2),
      PM10_ikv = round(ikv[["PM10"]], 2),
      NO2_ikv = round(ikv[["NO2"]], 2),
      CO_ikv = round(ikv[["CO"]], 2),
      O3_ikv = round(ikv[["O3"]], 2),
      stringsAsFactors = FALSE
    )
    out[[i]] <- row
  }

  rbind_fill(out)
}

hourly_from_raw20 <- function(df) {
  if (is.null(df) || nrow(df) == 0) return(data.frame())

  for (cc in c("StationId", "hour_ts")) {
    if (!cc %in% names(df)) df[[cc]] <- NA
  }
  for (pc in poll_cols) {
    cc <- raw_col(pc, "Value")
    if (!cc %in% names(df)) df[[cc]] <- NA_real_
  }

  df$StationId <- suppressWarnings(as.integer(df$StationId))
  df$hour_ts <- suppressWarnings(as.numeric(df$hour_ts))
  df <- df[!is.na(df$StationId) & is.finite(df$hour_ts), , drop = FALSE]
  if (nrow(df) == 0) return(data.frame())

  wide <- unique(df[, c("StationId", "hour_ts"), drop = FALSE])
  wide <- sort_df(wide, c("StationId", "hour_ts"))
  row_key <- paste(wide$StationId, wide$hour_ts, sep = "\r")

  for (pc in poll_cols) {
    value_col <- raw_col(pc, "Value")
    sub <- df[, c("StationId", "hour_ts", value_col), drop = FALSE]
    names(sub)[3] <- "hour_value"
    sub$hour_value <- suppressWarnings(as.numeric(sub$hour_value))
    sub <- sub[is.finite(sub$hour_value), , drop = FALSE]
    if (nrow(sub) == 0) {
      wide[[pc]] <- NA_real_
      next
    }

    fun <- if (pc %in% gas_poll_cols) max else mean
    agg <- aggregate(
      hour_value ~ StationId + hour_ts,
      data = sub,
      FUN = function(x) fun(x, na.rm = TRUE)
    )
    sub_key <- paste(agg$StationId, agg$hour_ts, sep = "\r")
    wide[[pc]] <- agg$hour_value[match(row_key, sub_key)]
  }

  dt_hour <- as.POSIXct(wide$hour_ts, origin = "1970-01-01", tz = "UTC")
  wide$dt_hour <- format(dt_hour, "%Y-%m-%d %H:%M")
  wide$date_str <- substr(wide$dt_hour, 1, 10)
  wide$year_str <- substr(wide$dt_hour, 1, 4)
  wide$month_str <- substr(wide$dt_hour, 6, 7)

  wide$ikv_total <- NA_real_
  wide$ikv_label <- NA_character_
  wide$ikv_dominant <- NA_character_

  for (i in seq_len(nrow(wide))) {
    row_values <- as.list(wide[i, poll_cols, drop = FALSE])
    ikv <- calc_row_ikv(row_values)
    wide$ikv_total[i] <- ikv$total
    wide$ikv_label[i] <- ikv$label
    wide$ikv_dominant[i] <- ikv$dominant
  }

  hourly_cols <- c(
    "StationId", "hour_ts", "dt_hour", "date_str", "year_str", "month_str",
    poll_cols, "ikv_total", "ikv_label", "ikv_dominant"
  )
  wide[, hourly_cols, drop = FALSE]
}

period_report_from_daily <- function(df, period_cols) {
  if (is.null(df) || nrow(df) == 0) return(data.frame())
  if (!"year_str" %in% names(df)) df$year_str <- substr(df$date_str, 1, 4)
  if (!"month_str" %in% names(df)) df$month_str <- substr(df$date_str, 6, 7)

  keys <- unique(df[, period_cols, drop = FALSE])
  keys <- sort_df(keys, period_cols)
  out <- vector("list", nrow(keys))

  for (i in seq_len(nrow(keys))) {
    mask <- rep(TRUE, nrow(df))
    for (cc in period_cols) mask <- mask & same_value(df[[cc]], keys[[cc]][i])
    sub <- df[mask, , drop = FALSE]
    vals <- finite_values(sub$ikv_total)

    row <- keys[i, , drop = FALSE]
    row$days_aqi <- length(vals)
    row$days_good <- sum(vals >= 0 & vals <= 50)
    row$days_moderate <- sum(vals > 50 & vals <= 100)
    row$days_sensitive <- sum(vals > 100 & vals <= 150)
    row$days_unhealthy <- sum(vals > 150 & vals <= 200)
    row$days_very_unhealthy <- sum(vals > 200 & vals <= 300)
    row$days_hazardous <- sum(vals > 300)
    row$aqi_max <- if (length(vals) == 0) NA_real_ else round(max(vals), 2)
    row$aqi_p90 <- round(percentile_or_na(vals, 0.9), 2)
    row$aqi_p95 <- round(percentile_or_na(vals, 0.95), 2)
    row$aqi_p98 <- round(percentile_or_na(vals, 0.98), 2)
    row$aqi_median <- if (length(vals) == 0) NA_real_ else round(stats::median(vals), 2)

    for (pc in report_poll_order) {
      ikv_col <- paste0(pc, "_ikv")
      out_col <- paste0("days_", gsub("[.]", "", pc))
      pv <- if (ikv_col %in% names(sub)) finite_values(sub[[ikv_col]]) else numeric(0)
      row[[out_col]] <- if (length(pv) == 0) NA_real_ else sum(pv > 50)
    }

    row$hours_count <- sum(finite_values(sub$hours_count))
    row$days_count <- row$days_aqi
    row$ikv_max <- row$aqi_max
    row$ikv_avg <- row$aqi_median

    for (pc in poll_cols) {
      avg_col <- paste0(pc, "_avg")
      row[[avg_col]] <- if (avg_col %in% names(sub)) round(max_or_na(sub[[avg_col]]), 6) else NA_real_
    }
    out[[i]] <- row
  }

  rbind_fill(out)
}

report_row_for_station <- function(summary_df, station_id) {
  row <- summary_df[summary_df$StationId == station_id, , drop = FALSE]
  if (nrow(row) == 0) return(NULL)
  row[1, , drop = FALSE]
}

report_summary_values <- function(st_ref, summary_row) {
  station_label <- station_display_name(st_ref)
  if (is.null(summary_row)) {
    return(data.frame(
      station = station_label,
      days_aqi = NA_real_, days_good = NA_real_, days_moderate = NA_real_,
      days_sensitive = NA_real_, days_unhealthy = NA_real_, days_very_unhealthy = NA_real_,
      days_hazardous = NA_real_, aqi_max = NA_real_, aqi_p90 = NA_real_,
      aqi_p95 = NA_real_, aqi_p98 = NA_real_, aqi_median = NA_real_,
      days_PM25 = NA_real_, days_PM10 = NA_real_,
      days_SO2 = NA_real_, days_NO2 = NA_real_, days_CO = NA_real_, days_O3 = NA_real_,
      stringsAsFactors = FALSE
    ))
  }
  data.frame(
    station = station_label,
    days_aqi = summary_row$days_aqi,
    days_good = summary_row$days_good,
    days_moderate = summary_row$days_moderate,
    days_sensitive = summary_row$days_sensitive,
    days_unhealthy = summary_row$days_unhealthy,
    days_very_unhealthy = summary_row$days_very_unhealthy,
    days_hazardous = summary_row$days_hazardous,
    aqi_max = summary_row$aqi_max,
    aqi_p90 = summary_row$aqi_p90,
    aqi_p95 = summary_row$aqi_p95,
    aqi_p98 = summary_row$aqi_p98,
    aqi_median = summary_row$aqi_median,
    days_PM25 = summary_row$days_PM25,
    days_PM10 = summary_row$days_PM10,
    days_SO2 = summary_row$days_SO2,
    days_NO2 = summary_row$days_NO2,
    days_CO = summary_row$days_CO,
    days_O3 = summary_row$days_O3,
    stringsAsFactors = FALSE
  )
}

pollution_matrix <- function(daily, dates) {
  out <- matrix(NA, nrow = length(dates), ncol = 15)
  for (i in seq_along(dates)) {
    d <- format(dates[i], "%Y-%m-%d")
    row <- daily[daily$date_str == d, , drop = FALSE]
    out[i, 1] <- as.numeric(as.Date(d)) + 25569
    if (nrow(row) == 0) next
    ikvs <- c(row$SO2_ikv, row$PM2.5_ikv, row$PM10_ikv, row$NO2_ikv, row$CO_ikv, row$O3_ikv)
    out[i, 2] <- min_or_na(ikvs)
    out[i, 3] <- row$ikv_total
    out[i, 4] <- row$SO2_avg
    out[i, 5] <- row$SO2_ikv
    out[i, 6] <- row$PM2.5_avg
    out[i, 7] <- row$PM2.5_ikv
    out[i, 8] <- row$PM10_avg
    out[i, 9] <- row$PM10_ikv
    out[i, 10] <- row$NO2_avg
    out[i, 11] <- row$NO2_ikv
    out[i, 12] <- row$CO_avg
    out[i, 13] <- row$CO_ikv
    out[i, 14] <- row$O3_avg
    out[i, 15] <- row$O3_ikv
  }
  out
}

category_count_rows <- function(daily) {
  categories <- data.frame(
    name = c("Хорошо", "Умеренно", "Вредно для чувств-х групп населения", "Вредно", "Очень вредно", "Опасно"),
    low = c(0, 51, 101, 151, 201, 301),
    high = c(50, 100, 150, 200, 300, 500),
    stringsAsFactors = FALSE
  )
  out <- matrix(NA, nrow = nrow(categories), ncol = 15)
  out[, 1] <- categories$name
  out[, 2] <- categories$low
  out[, 3] <- categories$high

  for (pc in report_poll_order) {
    cols <- report_poll_cols[[pc]]
    ikv_col <- paste0(pc, "_ikv")
    vals <- if (ikv_col %in% names(daily)) finite_values(daily[[ikv_col]]) else numeric(0)
    out[, cols[2]] <- if (length(vals) == 0) NA_real_ else sapply(seq_len(nrow(categories)), function(i) {
      if (i < nrow(categories)) sum(vals >= categories$low[i] & vals <= categories$high[i]) else sum(vals >= categories$low[i])
    })
  }

  out
}

max_row <- function(daily, label) {
  out <- matrix(NA, nrow = 1, ncol = 15)
  out[1, 1] <- label
  vals <- finite_values(daily$ikv_total)
  out[1, 2] <- min_or_na(vals)
  out[1, 3] <- max_or_na(vals)
  for (pc in report_poll_order) {
    cols <- report_poll_cols[[pc]]
    avg_col <- paste0(pc, "_avg")
    ikv_col <- paste0(pc, "_ikv")
    out[1, cols[1]] <- if (avg_col %in% names(daily)) max_or_na(daily[[avg_col]]) else NA_real_
    out[1, cols[2]] <- if (ikv_col %in% names(daily)) max_or_na(daily[[ikv_col]]) else NA_real_
  }
  out
}

fill_station_sheet <- function(wb, sheet, st_ref, daily, dates, total_label, clear_to_row) {
  deleteData(wb, sheet, cols = 1:15, rows = 17:clear_to_row, gridExpand = TRUE)
  station_no <- if (!is.na(st_ref$pnz_num[1])) st_ref$pnz_num[1] else st_ref$PNZ[1]
  writeData(
    wb, sheet,
    matrix(c(st_ref$city[1], station_no, st_ref$adress[1]), nrow = 1),
    startRow = 12, startCol = 1, colNames = FALSE
  )

  daily <- daily[daily$StationId == st_ref$StationId, , drop = FALSE]
  data_rows <- pollution_matrix(daily, dates)
  writeData(wb, sheet, data_rows, startRow = 17, startCol = 1, colNames = FALSE, keepNA = FALSE)

  summary_row <- 17 + length(dates)
  writeData(wb, sheet, max_row(daily, total_label), startRow = summary_row, startCol = 1, colNames = FALSE, keepNA = FALSE)
  writeData(wb, sheet, category_count_rows(daily), startRow = summary_row + 1, startCol = 1, colNames = FALSE, keepNA = FALSE)
}

style_report_summary_sheet <- function(wb, sheet, data_rows, n_cols) {
  if (!sheet %in% names(wb) || n_cols == 0) return(invisible(FALSE))

  rows_total <- max(3 + data_rows, 20)
  base_style <- createStyle(fgFill = "#FFFFFF", fontColour = "#000000")
  title_style <- createStyle(
    textDecoration = "bold", fontSize = 12, fontColour = "#000000",
    fgFill = "#FFFFFF", border = "Bottom", borderColour = "#000000"
  )
  header_style <- createStyle(
    textDecoration = "bold", fontColour = "#000000", fgFill = "#FFFFFF",
    border = "TopBottomLeftRight", borderColour = "#000000",
    halign = "center", valign = "center", wrapText = TRUE
  )
  data_style <- createStyle(
    fgFill = "#FFFFFF", border = "TopBottomLeftRight", borderColour = "#000000",
    valign = "center"
  )
  station_style <- createStyle(
    textDecoration = "bold", fgFill = "#00B050", fontColour = "#000000",
    border = "TopBottomLeftRight", borderColour = "#000000"
  )
  num_style <- createStyle(numFmt = "0.######", border = "TopBottomLeftRight", borderColour = "#000000")

  addStyle(wb, sheet, base_style, rows = 1:rows_total, cols = 1:n_cols, gridExpand = TRUE, stack = FALSE)
  addStyle(wb, sheet, title_style, rows = 1, cols = 1:n_cols, gridExpand = TRUE, stack = FALSE)
  addStyle(wb, sheet, header_style, rows = 2, cols = 1:n_cols, gridExpand = TRUE, stack = FALSE)
  if (data_rows > 0) {
    data_range <- 3:(2 + data_rows)
    addStyle(wb, sheet, data_style, rows = data_range, cols = 1:n_cols, gridExpand = TRUE, stack = FALSE)
    addStyle(wb, sheet, station_style, rows = data_range, cols = 1, gridExpand = TRUE, stack = FALSE)
    addStyle(wb, sheet, num_style, rows = data_range, cols = 2:n_cols, gridExpand = TRUE, stack = TRUE)
  }

  header_fills <- c(
    "3" = "#00B050", "4" = "#FFFF00", "5" = "#FFC000",
    "6" = "#FF0000", "7" = "#7030A0", "8" = "#990000"
  )
  for (cc in names(header_fills)) {
    addStyle(
      wb, sheet,
      createStyle(
        textDecoration = "bold", fontColour = if (cc %in% c("6", "7", "8")) "#FFFFFF" else "#000000",
        fgFill = header_fills[[cc]], border = "TopBottomLeftRight",
        borderColour = "#000000", halign = "center", valign = "center", wrapText = TRUE
      ),
      rows = 2, cols = as.integer(cc), stack = FALSE
    )
  }

  setRowHeights(wb, sheet, rows = 1, heights = 22)
  setRowHeights(wb, sheet, rows = 2, heights = 70)
  setColWidths(wb, sheet, cols = 1, widths = 34)
  setColWidths(wb, sheet, cols = 2:n_cols, widths = 12)
  setColWidths(wb, sheet, cols = c(5, 10, 11, 12), widths = 16)
  freezePane(wb, sheet, firstActiveRow = 3, firstActiveCol = 2)
  invisible(TRUE)
}

write_report_summary_sheet <- function(wb, sheet, title, st_ref, period_summary) {
  headers <- c(
    "Населенный пункт, ПНЗ", "Дни  с AQI", "Дни Хорошо", "Дни Умеренно",
    "Дни Вредно для чувств-х групп населения", "Дни Вредно", "Дни Очень вредно",
    "Дни Опасно", "AQI Max", "AQI 90-й процентиль", "AQI 95-й процентиль",
    "AQI 98-й процентиль", "AQI Медиана",
    "Дни РМ-2,5", "Дни РМ-10", "Дни SO2", "Дни NO2", "Дни CO", "Дни O3"
  )
  deleteData(wb, sheet, cols = 1:19, rows = 1:100, gridExpand = TRUE)
  writeData(wb, sheet, title, startRow = 1, startCol = 1, colNames = FALSE)
  writeData(wb, sheet, matrix(headers, nrow = 1), startRow = 2, startCol = 1, colNames = FALSE)

  rows <- lapply(seq_len(nrow(st_ref)), function(i) {
    report_summary_values(st_ref[i, , drop = FALSE], report_row_for_station(period_summary, st_ref$StationId[i]))
  })
  data <- do.call(rbind, rows)
  writeData(wb, sheet, data, startRow = 3, startCol = 1, colNames = FALSE, keepNA = FALSE)
  style_report_summary_sheet(wb, sheet, nrow(data), length(headers))
}

ensure_template_station_sheets <- function(wb, st_ref, suffix = "") {
  if (nrow(st_ref) == 0 || length(names(wb)) < 2) return(character(0))
  template_sheet <- names(wb)[2]
  desired <- vapply(seq_len(nrow(st_ref)), function(i) {
    station_sheet_name(st_ref[i, , drop = FALSE], suffix)
  }, character(1))

  # Sheet names must be unique after Excel's 31-character limit.
  if (anyDuplicated(desired)) {
    desired <- vapply(seq_len(nrow(st_ref)), function(i) {
      station_sheet_name(st_ref[i, , drop = FALSE], paste0("ID", st_ref$StationId[i], suffix))
    }, character(1))
  }

  for (sheet in desired) {
    if (!sheet %in% names(wb)) {
      cloneWorksheet(wb, sheetName = sheet, clonedSheet = template_sheet)
    }
  }
  keep <- c("для правил", desired, "РАССЧЕТ 2026")
  for (s in setdiff(names(wb), keep)) {
    removeWorksheet(wb, s)
  }
  worksheetOrder(wb) <- match(keep[keep %in% names(wb)], names(wb))
  desired
}

write_month_report <- function(daily, period_summary, year_str, month_str) {
  data_station_ids <- if ("StationId" %in% names(daily)) unique(daily$StationId) else integer(0)
  st_ref <- report_station_ref(data_station_ids = data_station_ids)
  if (nrow(st_ref) == 0) return(FALSE)
  template <- file.path(REF_DIR, "ikv_month.xlsx")
  if (!file.exists(template)) return(FALSE)

  wb <- loadWorkbook(template)
  sheet_names <- ensure_template_station_sheets(wb, st_ref)
  dates <- period_dates_month(year_str, month_str)
  total_label <- paste0("за ", month_title(year_str, month_str))
  clear_to_row <- 17 + length(dates) + 7

  for (i in seq_len(nrow(st_ref))) {
    sheet <- sheet_names[i]
    if (!sheet %in% sheet_names) next
    fill_station_sheet(wb, sheet, st_ref[i, , drop = FALSE], daily, dates, total_label, clear_to_row)
  }
  if ("РАССЧЕТ 2026" %in% names(wb)) {
    write_report_summary_sheet(wb, "РАССЧЕТ 2026", month_title_cap(year_str, month_str), st_ref, period_summary)
  }

  out <- file.path(DATA_DIR, year_str, month_str, "monthly_report.xlsx")
  saveWorkbook(wb, out, overwrite = TRUE)
  cat("Monthly report:", out, "\n")
  TRUE
}

ensure_year_sheets <- function(wb, st_ref, year_str) {
  ensure_template_station_sheets(wb, st_ref, suffix = year_str)
}

year_template_path <- function(pnz_num) {
  candidates <- c(
    file.path(REF_DIR, "year_templates", paste0("ikv_year_p", pnz_num, ".xlsx")),
    file.path(REF_DIR, paste0("ikv_year_p", pnz_num, ".xlsx")),
    file.path(REF_DIR, "ikv_year_p5.xlsx")
  )
  candidates <- candidates[file.exists(candidates)]
  if (length(candidates) == 0) NA_character_ else candidates[1]
}

write_year_station_reports <- function(daily, period_summary, year_str, st_ref, dates, total_label, clear_to_row) {
  out_dir <- file.path(DATA_DIR, year_str)

  for (i in seq_len(nrow(st_ref))) {
    pnz_num <- st_ref$pnz_num[i]
    template <- year_template_path(pnz_num)
    if (is.na(template) || !file.exists(template)) next

    wb <- loadWorkbook(template)
    if (length(names(wb)) < 2) next

    station_sheet <- names(wb)[2]
    desired_station_sheet <- paste0("ПНЗ №", pnz_num, " ", year_str)
    if (!desired_station_sheet %in% names(wb)) {
      renameWorksheet(wb, station_sheet, desired_station_sheet)
    }
    station_sheet <- desired_station_sheet

    fill_station_sheet(
      wb, station_sheet, st_ref[i, , drop = FALSE], daily, dates,
      total_label, clear_to_row
    )

    if ("РАССЧЕТ 2026" %in% names(wb)) {
      write_report_summary_sheet(
        wb, "РАССЧЕТ 2026", paste0(year_str, " год"),
        st_ref[i, , drop = FALSE], period_summary
      )
    }

    desired_order <- c("для правил", station_sheet, "РАССЧЕТ 2026")
    worksheetOrder(wb) <- match(desired_order[desired_order %in% names(wb)], names(wb))

    out <- file.path(out_dir, paste0("yearly_report_pnz", pnz_num, ".xlsx"))
    saveWorkbook(wb, out, overwrite = TRUE)
    cat("Yearly station report:", out, "\n")
  }
}

write_year_report <- function(daily, period_summary, year_str) {
  data_station_ids <- if ("StationId" %in% names(daily)) unique(daily$StationId) else integer(0)
  st_ref <- report_station_ref(data_station_ids = data_station_ids)
  if (nrow(st_ref) == 0) return(FALSE)
  template <- file.path(REF_DIR, "ikv_year_p5.xlsx")
  if (!file.exists(template)) return(FALSE)

  wb <- loadWorkbook(template)
  sheet_names <- ensure_year_sheets(wb, st_ref, year_str)
  dates <- period_dates_year(year_str)
  total_label <- paste0("за ", year_str, " год")
  clear_to_row <- 17 + length(dates) + 7

  for (i in seq_len(nrow(st_ref))) {
    sheet <- sheet_names[i]
    fill_station_sheet(wb, sheet, st_ref[i, , drop = FALSE], daily, dates, total_label, clear_to_row)
  }
  if ("РАССЧЕТ 2026" %in% names(wb)) {
    write_report_summary_sheet(wb, "РАССЧЕТ 2026", paste0(year_str, " год"), st_ref, period_summary)
  }
  desired_order <- c("для правил", sheet_names, "РАССЧЕТ 2026")
  worksheetOrder(wb) <- match(desired_order[desired_order %in% names(wb)], names(wb))

  out <- file.path(DATA_DIR, year_str, "yearly_report.xlsx")
  saveWorkbook(wb, out, overwrite = TRUE)
  cat("Yearly report:", out, "\n")
  TRUE
}

read_daily_range_outputs <- function(start_date, end_date) {
  dates <- seq(as.Date(start_date), as.Date(end_date), by = "day")
  months <- unique(format(dates, "%Y-%m"))
  files <- file.path(DATA_DIR, substr(months, 1, 4), substr(months, 6, 7), "daily_summary.xlsx")
  files <- files[file.exists(files)]
  daily <- rbind_fill(lapply(files, read_xlsx_safe))
  if (nrow(daily) == 0 || !"date_str" %in% names(daily)) return(data.frame())
  row_dates <- as.Date(daily$date_str)
  daily[!is.na(row_dates) & row_dates >= min(dates) & row_dates <= max(dates), , drop = FALSE]
}

parse_station_ids <- function(value) {
  if (is.na(value) || !nzchar(value)) return(integer(0))
  ids <- suppressWarnings(as.integer(strsplit(value, ",", fixed = TRUE)[[1]]))
  ids[!is.na(ids)]
}

ensure_period_sheets <- function(wb, st_ref) {
  ensure_template_station_sheets(wb, st_ref)
}

generic_report_labels <- function() {
  c(
    StationId = "ID станции",
    city = "Город",
    PNZ = "ПНЗ",
    adress = "Адрес",
    date_str = "Дата",
    year_str = "Год",
    month_str = "Месяц",
    hours_count = "Количество часов",
    intervals_count = "Количество 20-минутных интервалов",
    days_count = "Количество дней",
    days_aqi = "Дни с ИКВ",
    days_good = "Дни Хорошо",
    days_moderate = "Дни Умеренно",
    days_sensitive = "Дни Вредно для чувствительных групп",
    days_unhealthy = "Дни Вредно",
    days_very_unhealthy = "Дни Очень вредно",
    days_hazardous = "Дни Опасно",
    aqi_max = "ИКВ максимум",
    aqi_p90 = "ИКВ 90-й процентиль",
    aqi_p95 = "ИКВ 95-й процентиль",
    aqi_p98 = "ИКВ 98-й процентиль",
    aqi_median = "ИКВ медиана",
    ikv_total = "ИКВ",
    ikv_label = "Категория ИКВ",
    ikv_dominant = "Основной загрязнитель",
    SO2_avg = "SO2 среднее/расчетное, мг/м3",
    PM2.5_avg = "PM2.5 среднее/расчетное, мг/м3",
    PM10_avg = "PM10 среднее/расчетное, мг/м3",
    NO2_avg = "NO2 среднее/расчетное, мг/м3",
    CO_avg = "CO среднее/расчетное, мг/м3",
    O3_avg = "O3 среднее/расчетное, мг/м3",
    SO2_ikv = "SO2 ИКВ",
    PM2.5_ikv = "PM2.5 ИКВ",
    PM10_ikv = "PM10 ИКВ",
    NO2_ikv = "NO2 ИКВ",
    CO_ikv = "CO ИКВ",
    O3_ikv = "O3 ИКВ",
    days_PM25 = "Дни PM2.5",
    days_PM10 = "Дни PM10",
    days_SO2 = "Дни SO2",
    days_NO2 = "Дни NO2",
    days_CO = "Дни CO",
    days_O3 = "Дни O3"
  )
}

add_station_meta_for_report <- function(df, station_ids = integer(0)) {
  if (is.null(df) || nrow(df) == 0 || !"StationId" %in% names(df)) return(df)
  ref <- selected_station_ref(station_ids)
  if (nrow(ref) == 0) return(df)

  row_id <- seq_len(nrow(df))
  df$.row_id <- row_id
  ref_cols <- intersect(c("StationId", "city", "PNZ", "adress"), names(ref))
  for (cc in setdiff(ref_cols, "StationId")) {
    if (cc %in% names(df)) df[[cc]] <- NULL
  }
  df <- merge(df, ref[, ref_cols, drop = FALSE], by = "StationId", all.x = TRUE)
  df <- df[order(df$.row_id), , drop = FALSE]
  df$.row_id <- NULL
  df
}

format_report_visible_dates <- function(df) {
  if (is.null(df) || nrow(df) == 0) return(df)
  if ("date_str" %in% names(df)) {
    d <- suppressWarnings(as.Date(df$date_str))
    ok <- !is.na(d)
    df$date_str[ok] <- format(d[ok], "%d.%m.%Y")
  }
  df
}

label_report_columns <- function(df) {
  if (is.null(df) || nrow(df) == 0) return(df)
  labels <- generic_report_labels()
  names(df) <- ifelse(names(df) %in% names(labels), labels[names(df)], names(df))
  df
}

style_generic_report_sheet <- function(wb, sheet, df) {
  if (!sheet %in% names(wb)) return(invisible(FALSE))
  title_style <- createStyle(textDecoration = "bold", fontSize = 12)
  header_style <- createStyle(
    textDecoration = "bold", fgFill = "#D9EAF7",
    border = "TopBottomLeftRight", borderColour = "#B8CAD8",
    halign = "center", valign = "center", wrapText = TRUE
  )
  data_style <- createStyle(border = "Bottom", borderColour = "#E2E8F0", valign = "center")
  addStyle(wb, sheet, title_style, rows = 1, cols = 1, stack = TRUE)
  if (nrow(df) > 0 && ncol(df) > 0) {
    addStyle(wb, sheet, header_style, rows = 3, cols = seq_len(ncol(df)), gridExpand = TRUE, stack = TRUE)
    addStyle(wb, sheet, data_style, rows = 4:(3 + nrow(df)), cols = seq_len(ncol(df)), gridExpand = TRUE, stack = TRUE)
    freezePane(wb, sheet, firstActiveRow = 4)
    setColWidths(wb, sheet, cols = seq_len(ncol(df)), widths = "auto")
  }
  invisible(TRUE)
}

write_generic_report_sheet <- function(wb, sheet, title, df) {
  addWorksheet(wb, sheet)
  writeData(wb, sheet, title, startRow = 1, startCol = 1, colNames = FALSE)
  if (is.null(df) || nrow(df) == 0) {
    df <- data.frame(Сообщение = "Нет данных за выбранный период", stringsAsFactors = FALSE)
  }
  df <- label_report_columns(format_report_visible_dates(df))
  writeData(wb, sheet, df, startRow = 3, startCol = 1, colNames = TRUE, keepNA = FALSE)
  style_generic_report_sheet(wb, sheet, df)
}

write_generic_period_report <- function(start_date, end_date, out_path, station_ids = integer(0)) {
  daily <- read_daily_range_outputs(start_date, end_date)
  if (nrow(daily) > 0 && length(station_ids) > 0) {
    daily <- daily[daily$StationId %in% station_ids, , drop = FALSE]
  }
  period_summary <- period_report_from_daily(daily, c("StationId"))
  period_summary <- sort_df(period_summary, "StationId")

  period_summary <- add_station_meta_for_report(period_summary, station_ids)
  daily <- add_station_meta_for_report(daily, station_ids)

  summary_cols <- c(
    "StationId", "city", "PNZ", "adress", "days_aqi", "days_good", "days_moderate",
    "days_sensitive", "days_unhealthy", "days_very_unhealthy", "days_hazardous",
    "aqi_max", "aqi_p90", "aqi_p95", "aqi_p98", "aqi_median",
    "days_PM25", "days_PM10", "days_SO2", "days_NO2", "days_CO", "days_O3"
  )
  daily_cols <- c(
    "date_str", "StationId", "city", "PNZ", "adress", "hours_count", "intervals_count",
    "ikv_total", "ikv_label", "ikv_dominant",
    "SO2_avg", "PM2.5_avg", "PM10_avg", "NO2_avg", "CO_avg", "O3_avg",
    "SO2_ikv", "PM2.5_ikv", "PM10_ikv", "NO2_ikv", "CO_ikv", "O3_ikv"
  )
  period_summary <- period_summary[, c(intersect(summary_cols, names(period_summary)), setdiff(names(period_summary), summary_cols)), drop = FALSE]
  daily <- daily[, c(intersect(daily_cols, names(daily)), setdiff(names(daily), daily_cols)), drop = FALSE]

  wb <- createWorkbook()
  title <- paste0("Итог за период ", format(start_date, "%d.%m.%Y"), "-", format(end_date, "%d.%m.%Y"))
  write_generic_report_sheet(wb, "Сводка", title, period_summary)
  write_generic_report_sheet(wb, "Дневные данные", "Дневные данные по выбранным станциям", daily)

  dir.create(dirname(out_path), recursive = TRUE, showWarnings = FALSE)
  saveWorkbook(wb, out_path, overwrite = TRUE)
  cat("Generic period report:", out_path, "\n")
  TRUE
}

write_period_report <- function(start_date, end_date, out_path, station_ids = integer(0)) {
  start_date <- as.Date(start_date)
  end_date <- as.Date(end_date)
  if (is.na(start_date) || is.na(end_date) || start_date > end_date) {
    stop("Invalid period report date range", call. = FALSE)
  }

  daily <- read_daily_range_outputs(start_date, end_date)
  if (nrow(daily) > 0 && length(station_ids) > 0) {
    daily <- daily[daily$StationId %in% station_ids, , drop = FALSE]
  }

  data_station_ids <- if ("StationId" %in% names(daily)) unique(daily$StationId) else integer(0)
  st_ref <- report_station_ref(station_ids, data_station_ids)
  if (nrow(st_ref) == 0) {
    stop("No station metadata found in ss.xlsx for selected stations", call. = FALSE)
  }
  if (nrow(daily) > 0) {
    daily <- daily[daily$StationId %in% st_ref$StationId, , drop = FALSE]
  }
  period_summary <- period_report_from_daily(daily, c("StationId"))
  period_summary <- sort_df(period_summary, "StationId")

  render_period_report(
    daily, period_summary, st_ref, start_date, end_date, out_path,
    paste0("Период ", format(start_date, "%d.%m.%Y"), "-", format(end_date, "%d.%m.%Y"))
  )
}

# Fills the ИКВ report template (ikv_year_p5.xlsx) with one sheet per station.
# Shared by the standard (filtered) and the unfiltered period/annual reports so
# both produce the identical layout approved in the example files.
render_period_report <- function(daily, period_summary, st_ref, start_date, end_date, out_path, summary_title) {
  start_date <- as.Date(start_date)
  end_date <- as.Date(end_date)

  template <- file.path(REF_DIR, "ikv_year_p5.xlsx")
  if (!file.exists(template)) stop("Year report template not found", call. = FALSE)

  wb <- loadWorkbook(template)
  sheet_names <- ensure_period_sheets(wb, st_ref)

  dates <- seq(start_date, end_date, by = "day")
  total_label <- paste0("за период ", format(start_date, "%d.%m.%Y"), "-", format(end_date, "%d.%m.%Y"))
  clear_to_row <- 17 + length(dates) + 7
  for (i in seq_len(nrow(st_ref))) {
    sheet <- sheet_names[i]
    fill_station_sheet(wb, sheet, st_ref[i, , drop = FALSE], daily, dates, total_label, clear_to_row)
  }
  if ("РАССЧЕТ 2026" %in% names(wb)) {
    write_report_summary_sheet(wb, "РАССЧЕТ 2026", summary_title, st_ref, period_summary)
  }

  dir.create(dirname(out_path), recursive = TRUE, showWarnings = FALSE)
  saveWorkbook(wb, out_path, overwrite = TRUE)
  cat("Period report:", out_path, "\n")
  TRUE
}

# Pulls raw 20-minute rows straight from EcoWeb Averages for a date range, with
# NO upper filter (>30/>35 are kept) and negatives kept as-is, then pivots them
# into the wide raw20 shape expected by daily_summary_from_raw20().
fetch_raw20_unfiltered_range <- function(con, start_date, end_date, station_ids) {
  start_date <- as.Date(start_date)
  end_date <- as.Date(end_date)
  ids <- sort(unique(suppressWarnings(as.integer(station_ids))))
  ids <- ids[!is.na(ids)]
  if (length(ids) == 0) stop("Не задан список станций для сырого отчета", call. = FALSE)

  from_utc <- date_start_utc(start_date)
  to_utc <- date_end_utc(end_date)
  sql <- paste0(
    "SELECT a.StationId, a.ComponentId, a.EndTimeValue, a.Value, a.Minimum, a.Maximum ",
    "FROM Averages a ",
    "WHERE a.StationId IN (", paste(ids, collapse = ","), ") ",
    "AND a.EndTimeValue >= ", from_utc, " AND a.EndTimeValue <= ", to_utc, " ",
    "AND a.ComponentId IN (", paste(component_ids, collapse = ","), ") ",
    "ORDER BY a.StationId, a.ComponentId, a.EndTimeValue"
  )

  raw <- dbGetQuery(con, sql)
  if (nrow(raw) == 0) return(data.frame())

  for (vc in raw_value_cols) {
    if (!vc %in% names(raw)) raw[[vc]] <- NA_real_
    raw[[vc]] <- suppressWarnings(as.numeric(raw[[vc]]))
  }
  raw <- raw[rowSums(!is.na(raw[, raw_value_cols, drop = FALSE])) > 0, , drop = FALSE]
  if (nrow(raw) == 0) return(data.frame())

  raw$utc5_ts <- raw$EndTimeValue + 18000L
  raw$time_ts <- raw$utc5_ts
  raw$hour_ts <- (raw$utc5_ts %/% 3600L) * 3600L
  raw$pollutant <- unname(component_map[as.character(raw$ComponentId)])
  raw <- raw[!is.na(raw$pollutant), , drop = FALSE]
  if (nrow(raw) == 0) return(data.frame())

  raw20 <- unique(raw[, c("StationId", "time_ts", "hour_ts"), drop = FALSE])
  raw20 <- sort_df(raw20, c("StationId", "time_ts"))
  raw20_key <- paste(raw20$StationId, raw20$time_ts, sep = "\r")

  for (pc in poll_cols) {
    sub <- raw[raw$pollutant == pc, c("StationId", "time_ts", raw_value_cols), drop = FALSE]
    sub_key <- paste(sub$StationId, sub$time_ts, sep = "\r")
    for (vc in raw_value_cols) {
      raw20[[raw_col(pc, vc)]] <- sub[[vc]][match(raw20_key, sub_key)]
    }
  }

  dt_20min <- as.POSIXct(raw20$time_ts, origin = "1970-01-01", tz = "UTC")
  raw20$dt_20min <- format(dt_20min, "%Y-%m-%d %H:%M")
  raw20$date_str <- substr(raw20$dt_20min, 1, 10)
  raw20$year_str <- substr(raw20$dt_20min, 1, 4)
  raw20$month_str <- substr(raw20$dt_20min, 6, 7)
  raw20
}

# Builds the ИКВ report (same template/layout as write_period_report) but sources
# daily averages from unfiltered EcoWeb data. Data is fetched month-by-month to
# bound memory; daily aggregation + ИКВ then go through the shared pipeline.
write_period_report_unfiltered <- function(start_date, end_date, out_path, station_ids = integer(0)) {
  start_date <- as.Date(start_date)
  end_date <- as.Date(end_date)
  if (is.na(start_date) || is.na(end_date) || start_date > end_date) {
    stop("Invalid period report date range", call. = FALSE)
  }

  st_ref <- report_station_ref(station_ids)
  if (nrow(st_ref) == 0) {
    stop("No station metadata found in ss.xlsx for selected stations", call. = FALSE)
  }
  ids <- st_ref$StationId

  drv <- JDBC("com.microsoft.sqlserver.jdbc.SQLServerDriver", jdbc_jar)
  con <- dbConnect(drv, db_url, db_user, db_password)
  on.exit(try(dbDisconnect(con), silent = TRUE), add = TRUE)

  dates <- seq(start_date, end_date, by = "day")
  months <- unique(format(dates, "%Y-%m"))
  daily_parts <- list()
  for (ym in months) {
    md <- dates[format(dates, "%Y-%m") == ym]
    raw20 <- fetch_raw20_unfiltered_range(con, min(md), max(md), ids)
    if (nrow(raw20) == 0) next
    d <- daily_summary_from_raw20(raw20)
    if (nrow(d) > 0) daily_parts[[length(daily_parts) + 1L]] <- d
    rm(raw20, d)
    gc(FALSE)
  }

  daily <- rbind_fill(daily_parts)
  if (nrow(daily) > 0) {
    daily <- daily[daily$StationId %in% st_ref$StationId, , drop = FALSE]
  }
  period_summary <- period_report_from_daily(daily, c("StationId"))
  period_summary <- sort_df(period_summary, "StationId")

  render_period_report(
    daily, period_summary, st_ref, start_date, end_date, out_path,
    paste0("Период ", format(start_date, "%d.%m.%Y"), "-", format(end_date, "%d.%m.%Y"),
           ", без верхнего фильтра значений")
  )
}

read_month_hourly <- function(year_str, month_str) {
  month_dir <- file.path(DATA_DIR, year_str, month_str)
  if (!dir.exists(month_dir)) return(data.frame())
  day_dirs <- list.dirs(month_dir, full.names = TRUE, recursive = FALSE)
  files <- file.path(day_dirs, "hourly.xlsx")
  files <- files[file.exists(files)]
  rbind_fill(lapply(files, read_xlsx_safe))
}

read_month_raw20 <- function(year_str, month_str) {
  month_dir <- file.path(DATA_DIR, year_str, month_str)
  if (!dir.exists(month_dir)) return(data.frame())
  day_dirs <- list.dirs(month_dir, full.names = TRUE, recursive = FALSE)
  files <- file.path(day_dirs, "raw_20min.xlsx")
  files <- files[file.exists(files)]
  rbind_fill(lapply(files, read_xlsx_safe))
}

write_month_raw20 <- function(raw20, year_str, month_str) {
  if (is.null(raw20) || nrow(raw20) == 0) return(FALSE)
  month_dir <- file.path(DATA_DIR, year_str, month_str)
  raw20 <- sort_df(raw20, c("StationId", "time_ts"))
  write_xlsx_safe(raw20, file.path(month_dir, "raw_20min.xlsx"))
  TRUE
}

write_month_hourly <- function(hourly, year_str, month_str) {
  if (is.null(hourly) || nrow(hourly) == 0) return(FALSE)
  month_dir <- file.path(DATA_DIR, year_str, month_str)
  hourly <- sort_df(hourly, c("StationId", "hour_ts"))
  write_xlsx_safe(hourly, file.path(month_dir, "hourly.xlsx"))
  TRUE
}

rebuild_month_outputs <- function(year_str, month_str) {
  month_dir <- file.path(DATA_DIR, year_str, month_str)
  hourly <- read_month_hourly(year_str, month_str)
  raw20 <- read_month_raw20(year_str, month_str)
  if (nrow(hourly) == 0 && nrow(raw20) == 0) return(FALSE)

  if (nrow(raw20) > 0) {
    write_month_raw20(raw20, year_str, month_str)
    hourly <- hourly_from_raw20(raw20)
    if (nrow(hourly) > 0) {
      day_dates <- unique(hourly$date_str[!is.na(hourly$date_str)])
      for (date_str in day_dates) {
        parts <- strsplit(date_str, "-", fixed = TRUE)[[1]]
        day_dir <- file.path(DATA_DIR, parts[1], parts[2], parts[3])
        rows <- hourly[hourly$date_str == date_str, , drop = FALSE]
        rows <- sort_df(rows, c("StationId", "hour_ts"))
        write_xlsx_safe(rows, file.path(day_dir, "hourly.xlsx"))
      }
      write_month_hourly(hourly, year_str, month_str)
    }
    daily <- daily_summary_from_raw20(raw20)
  } else {
    if (nrow(hourly) > 0) {
      write_month_hourly(hourly, year_str, month_str)
    }
    daily <- daily_summary_from_hourly(hourly)
  }
  daily <- sort_df(daily, c("StationId", "date_str"))
  write_xlsx_safe(daily, file.path(month_dir, "daily_summary.xlsx"))

  monthly <- period_report_from_daily(daily, c("StationId", "year_str", "month_str"))
  monthly <- sort_df(monthly, c("StationId", "year_str", "month_str"))
  write_xlsx_safe(monthly, file.path(month_dir, "monthly_summary.xlsx"))
  write_month_report(daily, monthly, year_str, month_str)

  cat("Rebuilt month:", month_dir, "daily rows", nrow(daily), "monthly rows", nrow(monthly), "\n")
  TRUE
}

rebuild_year_outputs <- function(year_str) {
  year_dir <- file.path(DATA_DIR, year_str)
  if (!dir.exists(year_dir)) return(FALSE)

  month_dirs <- list.dirs(year_dir, full.names = TRUE, recursive = FALSE)
  files <- file.path(month_dirs, "daily_summary.xlsx")
  files <- files[file.exists(files)]
  daily <- rbind_fill(lapply(files, read_xlsx_safe))
  if (nrow(daily) == 0) return(FALSE)

  yearly <- period_report_from_daily(daily, c("StationId", "year_str"))
  yearly <- sort_df(yearly, c("StationId", "year_str"))
  write_xlsx_safe(yearly, file.path(year_dir, "yearly_summary.xlsx"))
  write_year_report(daily, yearly, year_str)

  cat("Rebuilt year:", year_dir, "yearly rows", nrow(yearly), "\n")
  TRUE
}

available_months <- function() {
  year_dirs <- list.dirs(DATA_DIR, full.names = FALSE, recursive = FALSE)
  year_dirs <- year_dirs[grepl("^[0-9]{4}$", year_dirs)]
  out <- character(0)
  for (yy in year_dirs) {
    month_dirs <- list.dirs(file.path(DATA_DIR, yy), full.names = FALSE, recursive = FALSE)
    month_dirs <- month_dirs[grepl("^[0-9]{2}$", month_dirs)]
    out <- c(out, paste(yy, month_dirs, sep = "-"))
  }
  sort(unique(out))
}

rebuild_only_outputs <- function() {
  if (!is.na(from_arg) && nzchar(from_arg) && !is.na(to_arg) && nzchar(to_arg)) {
    start_date <- as.Date(from_arg)
    end_date <- as.Date(to_arg)
    if (is.na(start_date) || is.na(end_date) || start_date > end_date) {
      cat("Invalid rebuild date range:", from_arg, to_arg, "\n")
      quit(status = 1)
    }
    months <- unique(format(seq(start_date, end_date, by = "day"), "%Y-%m"))
  } else {
    months <- available_months()
  }

  months <- months[dir.exists(file.path(DATA_DIR, substr(months, 1, 4), substr(months, 6, 7)))]
  if (length(months) == 0) {
    cat("No months to rebuild\n")
    quit(status = 0)
  }

  for (ym in months) {
    rebuild_month_outputs(substr(ym, 1, 4), substr(ym, 6, 7))
  }
  for (year_str in unique(substr(months, 1, 4))) {
    rebuild_year_outputs(year_str)
  }

  cache_start <- if (!is.na(from_arg) && nzchar(from_arg)) {
    start_date
  } else {
    as.Date(paste0(min(months), "-01"))
  }
  last_ym <- max(months)
  cache_end <- if (!is.na(to_arg) && nzchar(to_arg)) {
    end_date
  } else {
    seq(as.Date(paste0(last_ym, "-01")), by = "month", length.out = 2)[2] - 1
  }
  update_view_db_cache(cache_start, cache_end)

  cat(format(Sys.time(), "[%Y-%m-%d %H:%M:%S]"), "rebuild-only done\n", sep = "")
  quit(status = 0)
}

if (rebuild_only) {
  rebuild_only_outputs()
}

if (period_report_only) {
  if (is.na(from_arg) || !nzchar(from_arg) || is.na(to_arg) || !nzchar(to_arg) ||
      is.na(out_arg) || !nzchar(out_arg)) {
    cat("--period-report requires --from, --to and --out\n")
    quit(status = 1)
  }
  write_period_report(from_arg, to_arg, out_arg, parse_station_ids(station_ids_arg))
  quit(status = 0)
}

if (period_report_unfiltered_only) {
  if (is.na(from_arg) || !nzchar(from_arg) || is.na(to_arg) || !nzchar(to_arg) ||
      is.na(out_arg) || !nzchar(out_arg)) {
    cat("--period-report-unfiltered requires --from, --to and --out\n")
    quit(status = 1)
  }
  write_period_report_unfiltered(from_arg, to_arg, out_arg, parse_station_ids(station_ids_arg))
  quit(status = 0)
}

drv <- tryCatch(
  JDBC("com.microsoft.sqlserver.jdbc.SQLServerDriver", jdbc_jar),
  error = function(e) {
    cat("JDBC error:", e$message, "\n")
    quit(status = 1)
  }
)

con <- tryCatch(
  dbConnect(drv, db_url, db_user, db_password),
  error = function(e) {
    cat("Connect error:", e$message, "\n")
    quit(status = 1)
  }
)
on.exit(try(dbDisconnect(con), silent = TRUE), add = TRUE)

now_utc <- as.integer(as.numeric(Sys.time()))
to_utc <- now_utc
from_utc <- now_utc - as.integer(lookback_hours * 3600)
range_label <- paste("lookback_hours:", lookback_hours)

if (!is.na(from_ts_arg) && is.finite(from_ts_arg)) {
  from_utc <- as.integer(from_ts_arg)
}
if (!is.na(to_ts_arg) && is.finite(to_ts_arg)) {
  to_utc <- as.integer(to_ts_arg)
}
if (!is.na(from_arg) && nzchar(from_arg)) {
  from_utc <- date_start_utc(from_arg)
}
if (!is.na(to_arg) && nzchar(to_arg)) {
  to_utc <- date_end_utc(to_arg)
}
if ((!is.na(from_arg) && nzchar(from_arg)) || (!is.na(to_arg) && nzchar(to_arg)) ||
    (!is.na(from_ts_arg) && is.finite(from_ts_arg)) || (!is.na(to_ts_arg) && is.finite(to_ts_arg))) {
  range_label <- paste("range_utc:", from_utc, "to", to_utc)
}
if (!is.finite(from_utc) || !is.finite(to_utc) || from_utc > to_utc) {
  cat("Invalid time range:", from_utc, to_utc, "\n")
  quit(status = 1)
}

sql <- paste0(
  "SELECT a.StationId, a.ComponentId, a.EndTimeValue, a.Value, a.Minimum, a.Maximum ",
  "FROM Averages a ",
  "WHERE a.EndTimeValue >= ", from_utc, " AND a.EndTimeValue <= ", to_utc,
  " AND a.ComponentId IN (", paste(component_ids, collapse = ","), ") ",
  "ORDER BY a.StationId, a.ComponentId, a.EndTimeValue"
)

raw <- tryCatch(dbGetQuery(con, sql), error = function(e) {
  cat("Query error:", e$message, "\n")
  data.frame()
})
cat("Rows fetched:", nrow(raw), range_label, "\n")
if (nrow(raw) == 0) {
  cat("No data\n")
  quit(status = 0)
}

for (vc in raw_value_cols) {
  if (!vc %in% names(raw)) raw[[vc]] <- NA_real_
  raw[[vc]] <- suppressWarnings(as.numeric(raw[[vc]]))
  raw[[vc]][raw[[vc]] < 0 | raw[[vc]] > 30] <- NA_real_
}
raw <- raw[rowSums(!is.na(raw[, raw_value_cols, drop = FALSE])) > 0, , drop = FALSE]
raw$utc5_ts <- raw$EndTimeValue + 18000L
raw$time_ts <- raw$utc5_ts
raw$hour_ts <- (raw$utc5_ts %/% 3600L) * 3600L
raw$pollutant <- unname(component_map[as.character(raw$ComponentId)])
raw <- raw[!is.na(raw$pollutant), , drop = FALSE]

raw20 <- unique(raw[, c("StationId", "time_ts", "hour_ts"), drop = FALSE])
raw20 <- sort_df(raw20, c("StationId", "time_ts"))
raw20_key <- paste(raw20$StationId, raw20$time_ts, sep = "\r")

for (pc in poll_cols) {
  sub <- raw[raw$pollutant == pc, c("StationId", "time_ts", raw_value_cols), drop = FALSE]
  sub_key <- paste(sub$StationId, sub$time_ts, sep = "\r")
  for (vc in raw_value_cols) {
    raw20[[raw_col(pc, vc)]] <- sub[[vc]][match(raw20_key, sub_key)]
  }
}

dt_20min <- as.POSIXct(raw20$time_ts, origin = "1970-01-01", tz = "UTC")
raw20$dt_20min <- format(dt_20min, "%Y-%m-%d %H:%M")
raw20$date_str <- substr(raw20$dt_20min, 1, 10)
raw20$year_str <- substr(raw20$dt_20min, 1, 4)
raw20$month_str <- substr(raw20$dt_20min, 6, 7)
raw20 <- raw20[, c(
  "StationId", "time_ts", "dt_20min", "hour_ts", "date_str", "year_str", "month_str",
  unlist(lapply(poll_cols, function(pc) raw_col(pc, raw_value_cols)), use.names = FALSE)
), drop = FALSE]

wide <- hourly_from_raw20(raw20)

affected_months <- unique(wide[, c("year_str", "month_str"), drop = FALSE])

for (date_str in unique(raw20$date_str)) {
  parts <- strsplit(date_str, "-", fixed = TRUE)[[1]]
  day_dir <- file.path(DATA_DIR, parts[1], parts[2], parts[3])
  rows <- raw20[raw20$date_str == date_str, , drop = FALSE]
  rows <- sort_df(rows, c("StationId", "time_ts"))
  xlsx_path <- file.path(day_dir, "raw_20min.xlsx")
  if (replace_outputs) {
    write_xlsx_safe(rows, xlsx_path)
    merged <- rows
  } else {
    merged <- merge_and_write(rows, xlsx_path, c("StationId", "time_ts"), c("StationId", "time_ts"))
  }
  cat("Saved:", xlsx_path, "new rows", nrow(rows), "total rows", nrow(merged), "\n")
}

for (date_str in unique(wide$date_str)) {
  parts <- strsplit(date_str, "-", fixed = TRUE)[[1]]
  day_dir <- file.path(DATA_DIR, parts[1], parts[2], parts[3])
  rows <- wide[wide$date_str == date_str, , drop = FALSE]
  rows <- sort_df(rows, c("StationId", "hour_ts"))
  xlsx_path <- file.path(day_dir, "hourly.xlsx")
  if (replace_outputs) {
    write_xlsx_safe(rows, xlsx_path)
    merged <- rows
  } else {
    merged <- merge_and_write(rows, xlsx_path, c("StationId", "hour_ts"), c("StationId", "hour_ts"))
  }
  cat("Saved:", xlsx_path, "new rows", nrow(rows), "total rows", nrow(merged), "\n")
}

if (!skip_rebuild) {
  for (i in seq_len(nrow(affected_months))) {
    rebuild_month_outputs(affected_months$year_str[i], affected_months$month_str[i])
  }

  for (year_str in unique(affected_months$year_str)) {
    rebuild_year_outputs(year_str)
  }
  update_view_db_cache(min(raw20$date_str), max(raw20$date_str))
} else {
  cat("Skipped summary/report rebuild\n")
  cat("Skipped view DB cache update\n")
}

cat(format(Sys.time(), "[%Y-%m-%d %H:%M:%S]"), "fetch.R done\n", sep = "")
