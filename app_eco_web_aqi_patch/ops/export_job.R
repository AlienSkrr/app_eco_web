#!/usr/bin/env Rscript

BASE_DIR <- Sys.getenv("APP_ECO_WEB_DIR", unset = "/home/vc/app_eco_web")
source(file.path(BASE_DIR, "app", "server.R"))

args <- commandArgs(trailingOnly = TRUE)

arg_value <- function(flag, default = NA_character_) {
  prefixed <- paste0(flag, "=")
  idx <- grep(paste0("^", prefixed), args)
  if (length(idx) > 0) return(sub(paste0("^", prefixed), "", args[idx[1]]))

  idx <- which(args == flag)
  if (length(idx) > 0 && idx[1] < length(args)) return(args[idx[1] + 1])
  default
}

parse_ids <- function(value) {
  if (is.na(value) || !nzchar(value)) return(integer(0))
  ids <- suppressWarnings(as.integer(strsplit(value, ",", fixed = TRUE)[[1]]))
  sort(unique(ids[!is.na(ids)]))
}

job_id <- arg_value("--job-id")
job_type <- arg_value("--type")
from_arg <- arg_value("--from")
to_arg <- arg_value("--to")
year_arg <- arg_value("--year")
station_ids <- parse_ids(arg_value("--station-ids"))
cache_key <- arg_value("--cache-key", if (length(station_ids) > 0) station_id_set_key(station_ids) else "all")
request_key <- arg_value("--request-key", export_request_key(job_type, from_arg, to_arg, year_arg, station_ids, cache_key))
label_arg <- arg_value("--label", export_job_type_label(job_type))

if (is.na(job_id) || !nzchar(job_id) || is.na(job_type) || !nzchar(job_type)) {
  stop("--job-id and --type are required", call. = FALSE)
}

job_dir <- file.path(JOB_OUTPUT_DIR, job_id)
dir.create(job_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(JOB_LOG_DIR, recursive = TRUE, showWarnings = FALSE)

read_existing_job <- function() {
  path <- export_job_status_path(job_id)
  if (!file.exists(path)) return(NULL)
  read_export_job_status(path)
}

existing_field <- function(existing, name) {
  if (is.null(existing) || !name %in% names(existing)) return("")
  value <- as.character(existing[[name]][1])
  if (is.na(value) || !nzchar(value)) "" else value
}

job_status <- function(status, progress, message = "", filename = "", file_path = "") {
  existing <- read_existing_job()
  created_at_prev <- existing_field(existing, "created_at")
  started_at_prev <- existing_field(existing, "started_at")
  created_at <- if (nzchar(created_at_prev)) created_at_prev else format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  started_at <- if (nzchar(started_at_prev)) {
    started_at_prev
  } else if (identical(status, "running")) {
    format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  } else {
    ""
  }
  finished_at <- if (status %in% c("done", "error")) format(Sys.time(), "%Y-%m-%d %H:%M:%S") else ""
  job <- data.frame(
    job_id = job_id,
    type = job_type,
    label = label_arg,
    status = status,
    progress = progress,
    created_at = created_at,
    started_at = started_at,
    finished_at = finished_at,
    message = message,
    file = file_path,
    filename = filename,
    request_key = request_key,
    params = paste(c(
      if (!is.na(from_arg) && nzchar(from_arg)) paste0("с=", from_arg),
      if (!is.na(to_arg) && nzchar(to_arg)) paste0("по=", to_arg),
      if (!is.na(year_arg) && nzchar(year_arg)) paste0("год=", year_arg),
      paste0("станции=", if (length(station_ids) == 0) "все" else length(station_ids))
    ), collapse = "; "),
    stringsAsFactors = FALSE
  )
  write_export_job_status(job)
}

filter_job_stations <- function(df) {
  filter_station_ids_df(df, station_ids)
}

read_raw20_month_for_job <- function(year_val, month_val, month_dates) {
  df <- read_raw20_month(year_val, month_val)
  if (is.null(df) || nrow(df) == 0) {
    df <- bind_rows_fill(lapply(month_dates, function(d) read_raw20_excel(d, station_ids)))
  }
  df
}

job_cache_path <- function(kind, ym) {
  if (is.na(cache_key) || !nzchar(cache_key)) return(NA_character_)
  month_export_cache_path(kind, ym, cache_key)
}

build_zip_job <- function(kind, from_date, to_date, out_file) {
  dates <- seq(as.Date(from_date), as.Date(to_date), by = "day")
  months <- unique(format(dates, "%Y-%m"))
  tmp_dir <- tempfile(paste0("eco_", kind, "_"))
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE), add = TRUE)

  out_files <- character(0)
  for (i in seq_along(months)) {
    ym <- months[i]
    year_val <- substr(ym, 1, 4)
    month_val <- substr(ym, 6, 7)
    month_dates <- dates[format(dates, "%Y-%m") == ym]
    title <- if (identical(kind, "hourly")) {
      paste0("Почасовые данные за ", ym)
    } else {
      paste0("20-минутные данные за ", ym)
    }
    out_path <- file.path(tmp_dir, paste0(if (identical(kind, "hourly")) "eco_hourly_" else "eco_20min_", ym, ".xlsx"))
    cache_path <- job_cache_path(if (identical(kind, "hourly")) "hourly_ru" else "raw20_ru", ym)

    if (is_full_month_dates(month_dates, ym) && !is.na(cache_path) && file.exists(cache_path)) {
      file.copy(cache_path, out_path, overwrite = TRUE)
      out_files <- c(out_files, out_path)
      job_status("running", round(i / length(months) * 90), paste("Взято из кеша:", ym))
      next
    }

    df <- if (identical(kind, "hourly")) {
      read_hourly_month(year_val, month_val)
    } else {
      read_raw20_month_for_job(year_val, month_val, month_dates)
    }
    if (!is.null(df) && nrow(df) > 0) {
      df <- filter_date_str_range(df, month_dates)
      df <- filter_job_stations(df)
    }

    if (is.null(df) || nrow(df) == 0) {
      job_status("running", round(i / length(months) * 90), paste("Нет данных:", ym))
      next
    }

    if (is_full_month_dates(month_dates, ym) && !is.na(cache_path)) {
      dir.create(dirname(cache_path), recursive = TRUE, showWarnings = FALSE)
      write_export_xlsx(df, cache_path, kind, title)
      file.copy(cache_path, out_path, overwrite = TRUE)
    } else {
      write_export_xlsx(df, out_path, kind, title)
    }
    out_files <- c(out_files, out_path)
    job_status("running", round(i / length(months) * 90), paste("Готов месяц:", ym))
    rm(df)
    gc(FALSE)
  }

  if (length(out_files) == 0) {
    no_data <- file.path(tmp_dir, "eco_no_data.xlsx")
    write_export_xlsx(data.frame(), no_data, kind)
    out_files <- no_data
  }
  zip_output_files(out_file, out_files)
}

build_daily_job <- function(from_date, to_date, out_file) {
  df <- read_daily_range(c(from_date, to_date), station_ids)
  if (!is.null(df) && nrow(df) > 0) df <- simplify_daily_summary(df)
  write_export_xlsx(df, out_file, "daily", paste0("Дневная сводка ", from_date, " - ", to_date))
}

build_report_job <- function(from_date, to_date, out_file, annual_year = NA_character_) {
  period_key <- if (is.na(annual_year) || !nzchar(annual_year)) {
    paste0(from_date, "_", to_date)
  } else if (as.integer(annual_year) == as.integer(format(Sys.Date(), "%Y"))) {
    paste0(annual_year, "_to_", to_date)
  } else {
    annual_year
  }
  cache_name <- if (is.na(annual_year) || !nzchar(annual_year)) {
    paste0("period_report_", period_key, "_", cache_key, ".xlsx")
  } else {
    paste0("annual_report_", period_key, "_", cache_key, ".xlsx")
  }
  cache_path <- file.path(DATA_DIR, "exports", cache_name)
  if (file.exists(cache_path)) {
    file.copy(cache_path, out_file, overwrite = TRUE)
    return(invisible(TRUE))
  }

  args <- c(
    file.path(BASE_DIR, "processing", "fetch.R"),
    "--period-report",
    "--from", as.character(from_date),
    "--to", as.character(to_date),
    "--out", out_file
  )
  if (length(station_ids) > 0) args <- c(args, "--station-ids", paste(station_ids, collapse = ","))

  result <- system2("Rscript", args = args, stdout = TRUE, stderr = TRUE)
  status <- attr(result, "status")
  if (is.null(status)) status <- 0L
  if (!identical(as.integer(status), 0L) || !file.exists(out_file)) {
    stop(paste(c("Не удалось сформировать отчет.", result), collapse = "\n"), call. = FALSE)
  }

  dir.create(dirname(cache_path), recursive = TRUE, showWarnings = FALSE)
  file.copy(out_file, cache_path, overwrite = TRUE)
  invisible(TRUE)
}

tryCatch({
  job_status("running", 1, "Задача началась")

  if (identical(job_type, "hourly")) {
    filename <- paste0("eco_hourly_", from_arg, "_", to_arg, ".zip")
    output <- file.path(job_dir, filename)
    build_zip_job("hourly", from_arg, to_arg, output)
  } else if (identical(job_type, "raw20")) {
    filename <- paste0("eco_20min_", from_arg, "_", to_arg, ".zip")
    output <- file.path(job_dir, filename)
    build_zip_job("raw20", from_arg, to_arg, output)
  } else if (identical(job_type, "daily")) {
    filename <- paste0("eco_daily_", from_arg, "_", to_arg, ".xlsx")
    output <- file.path(job_dir, filename)
    build_daily_job(from_arg, to_arg, output)
  } else if (identical(job_type, "period")) {
    filename <- paste0("eco_period_report_", from_arg, "_", to_arg, ".xlsx")
    output <- file.path(job_dir, filename)
    build_report_job(from_arg, to_arg, output)
  } else if (identical(job_type, "annual")) {
    year_val <- as.integer(year_arg)
    if (!is.finite(year_val)) stop("Invalid year", call. = FALSE)
    from_date <- paste0(year_val, "-01-01")
    to_date <- if (year_val == as.integer(format(Sys.Date(), "%Y"))) as.character(Sys.Date()) else paste0(year_val, "-12-31")
    filename <- paste0("eco_year_report_", year_val, ".xlsx")
    output <- file.path(job_dir, filename)
    build_report_job(from_date, to_date, output, annual_year = as.character(year_val))
  } else {
    stop("Unknown export type: ", job_type, call. = FALSE)
  }

  if (!file.exists(output) || file.info(output)$size <= 0) stop("Output file was not created", call. = FALSE)
  publish_export_job_file(job_id, output, filename)
  job_status("done", 100, "Готово", filename = filename, file_path = output)
}, error = function(e) {
  job_status("error", 100, e$message)
  quit(status = 1)
}, finally = {
  if (exists(".view_db_env") && !is.null(.view_db_env$con)) {
    try(DBI::dbDisconnect(.view_db_env$con, shutdown = TRUE), silent = TRUE)
  }
})
