library(shiny)
library(shinydashboard)
library(DT)
library(openxlsx)
library(plotly)

BASE_DIR <- "/home/vc/app_eco_web"
DATA_DIR <- file.path(BASE_DIR, "data")
REF_DIR <- file.path(BASE_DIR, "ref")
CACHE_DIR <- file.path(BASE_DIR, "cache")
VIEW_DB <- file.path(CACHE_DIR, "view.duckdb")
JOBS_DIR <- file.path(BASE_DIR, "jobs")
JOB_STATUS_DIR <- file.path(JOBS_DIR, "status")
JOB_OUTPUT_DIR <- file.path(JOBS_DIR, "files")
JOB_LOG_DIR <- file.path(JOBS_DIR, "logs")
JOB_PUBLIC_DIR <- file.path(BASE_DIR, "app", "www", "export_jobs")
source(file.path(BASE_DIR, "processing", "ikv_calc.R"))

dir.create(JOB_STATUS_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(JOB_OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(JOB_LOG_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(JOB_PUBLIC_DIR, recursive = TRUE, showWarnings = FALSE)
try(addResourcePath("export_jobs", JOB_OUTPUT_DIR), silent = TRUE)

.view_db_env <- new.env(parent = emptyenv())

poll_display_cols <- c("NO2", "CO", "SO2", "O3", "PM10", "PM2.5")
poll_colors <- c(
  NO2 = "#e74c3c", CO = "#3498db", SO2 = "#f39c12",
  O3 = "#2ecc71", PM10 = "#9b59b6", "PM2.5" = "#e91e63"
)

empty_stations <- function() {
  data.frame(
    StationId = integer(0), label = character(0), city = character(0),
    PNZ = character(0), adress = character(0), stringsAsFactors = FALSE
  )
}

load_stations <- function() {
  f <- file.path(REF_DIR, "ss.xlsx")
  if (!file.exists(f)) return(empty_stations())

  tryCatch({
    df <- read.xlsx(f)
    if (!"StationId" %in% names(df)) return(empty_stations())

    df <- df[!is.na(df$StationId), , drop = FALSE]
    df$StationId <- as.integer(df$StationId)
    df$city <- if ("city" %in% names(df)) as.character(df$city) else ""
    df$PNZ <- if ("PNZ" %in% names(df)) as.character(df$PNZ) else as.character(df$StationId)
    df$adress <- if ("adress" %in% names(df)) as.character(df$adress) else ""

    df$label <- paste(df$city, df$PNZ, sep = " | ")
    has_addr <- nzchar(df$adress) & !is.na(df$adress)
    df$label[has_addr] <- paste(df$label[has_addr], df$adress[has_addr], sep = " | ")
    df$label <- paste0(df$label, " (ID ", df$StationId, ")")

    df <- df[order(df$city, df$PNZ, df$StationId), , drop = FALSE]
    rownames(df) <- NULL
    df
  }, error = function(e) empty_stations())
}

stations_df <- load_stations()

station_cities <- function() {
  if (nrow(stations_df) == 0 || !"city" %in% names(stations_df)) return(character(0))
  sort(unique(stations_df$city[nzchar(stations_df$city) & !is.na(stations_df$city)]))
}

default_city <- function() {
  cities <- station_cities()
  if ("г. Астана" %in% cities) "г. Астана" else "ALL"
}

value_or_default <- function(value, default) {
  if (is.null(value) || length(value) == 0) return(default)
  value <- value[1]
  if (is.na(value) || !nzchar(value)) default else value
}

filter_stations <- function(city_value) {
  if (nrow(stations_df) == 0) return(stations_df)
  city_value <- value_or_default(city_value, default_city())
  if (identical(city_value, "ALL")) return(stations_df)
  stations_df[stations_df$city == city_value, , drop = FALSE]
}

station_ids_for_city <- function(city_value) {
  filter_stations(city_value)$StationId
}

station_choices <- function(df) {
  if (nrow(df) == 0) return(character(0))
  setNames(as.character(df$StationId), df$label)
}

station_ids_from_input <- function(station_value, city_value) {
  if (is.null(station_value) || length(station_value) == 0) return(integer(0))
  station_value <- station_value[!is.na(station_value) & nzchar(station_value)]
  if (length(station_value) == 0) return(integer(0))
  if (any(station_value == "ALL", na.rm = TRUE)) {
    return(station_ids_for_city(city_value))
  }
  ids <- suppressWarnings(as.integer(station_value))
  ids[!is.na(ids)]
}

station_label_map <- function() {
  if (nrow(stations_df) == 0) return(setNames(character(0), character(0)))
  labels <- paste(stations_df$PNZ, paste0("ID ", stations_df$StationId))
  setNames(labels, as.character(stations_df$StationId))
}

read_xlsx_safe <- function(path) {
  if (!file.exists(path)) return(NULL)
  tryCatch(read.xlsx(path), error = function(e) NULL)
}

view_db_available <- function() {
  file.exists(VIEW_DB) &&
    requireNamespace("DBI", quietly = TRUE) &&
    requireNamespace("duckdb", quietly = TRUE)
}

sql_date <- function(x) {
  d <- as.Date(x)
  if (is.na(d)) stop("Invalid date: ", x)
  format(d, "%Y-%m-%d")
}

sql_station_clause <- function(station_ids) {
  ids <- suppressWarnings(as.integer(station_ids))
  ids <- sort(unique(ids[!is.na(ids)]))
  if (length(ids) == 0) return("")
  paste0(" AND StationId IN (", paste(ids, collapse = ","), ")")
}

read_view_db <- function(table, date_range, station_ids = integer(0)) {
  if (!view_db_available()) return(NULL)
  if (!table %in% c("raw20", "hourly", "daily")) return(NULL)

  from_date <- sql_date(date_range[1])
  to_date <- sql_date(date_range[2])
  order_by <- switch(
    table,
    raw20 = "StationId, time_ts",
    hourly = "StationId, hour_ts",
    daily = "StationId, date_str"
  )
  sql <- paste0(
    "SELECT * FROM ", table,
    " WHERE date_str >= '", from_date, "' AND date_str <= '", to_date, "'",
    sql_station_clause(station_ids),
    " ORDER BY ", order_by
  )

  con <- tryCatch({
    if (!is.null(.view_db_env$con) && DBI::dbIsValid(.view_db_env$con)) {
      .view_db_env$con
    } else {
      .view_db_env$con <- DBI::dbConnect(duckdb::duckdb(), dbdir = VIEW_DB, read_only = TRUE)
      .view_db_env$con
    }
  }, error = function(e) NULL)
  if (is.null(con)) return(NULL)

  tryCatch({
    DBI::dbGetQuery(con, sql)
  }, error = function(e) {
    try(DBI::dbDisconnect(con, shutdown = TRUE), silent = TRUE)
    .view_db_env$con <- NULL
    NULL
  })
}

filter_station_ids_df <- function(df, station_ids) {
  if (is.null(df) || nrow(df) == 0 || !"StationId" %in% names(df)) return(df)
  ids <- suppressWarnings(as.integer(station_ids))
  ids <- ids[!is.na(ids)]
  if (length(ids) == 0) return(df)
  df[!is.na(df$StationId) & df$StationId %in% ids, , drop = FALSE]
}

read_hourly_excel <- function(date_val, station_ids = integer(0)) {
  d <- format(as.Date(date_val), "%Y-%m-%d")
  parts <- strsplit(d, "-", fixed = TRUE)[[1]]
  filter_station_ids_df(read_xlsx_safe(file.path(DATA_DIR, parts[1], parts[2], parts[3], "hourly.xlsx")), station_ids)
}

read_raw20_excel <- function(date_val, station_ids = integer(0)) {
  d <- format(as.Date(date_val), "%Y-%m-%d")
  parts <- strsplit(d, "-", fixed = TRUE)[[1]]
  filter_station_ids_df(read_xlsx_safe(file.path(DATA_DIR, parts[1], parts[2], parts[3], "raw_20min.xlsx")), station_ids)
}

read_daily_excel <- function(date_val, station_ids = integer(0)) {
  d <- format(as.Date(date_val), "%Y-%m-%d")
  parts <- strsplit(d, "-", fixed = TRUE)[[1]]
  df <- read_daily_summary(parts[1], parts[2])
  if (is.null(df) || nrow(df) == 0 || !"date_str" %in% names(df)) return(df)
  df <- df[df$date_str == d, , drop = FALSE]
  filter_station_ids_df(df, station_ids)
}

recent_excel_start <- function() {
  Sys.Date() - 1
}

read_range_fast <- function(table, date_range, station_ids, excel_reader) {
  dates <- seq(as.Date(date_range[1]), as.Date(date_range[2]), by = "day")
  if (length(dates) == 0) return(data.frame())

  cutoff <- recent_excel_start()
  db_dates <- dates[dates < cutoff]
  recent_dates <- dates[dates >= cutoff]
  parts <- list()

  if (length(db_dates) > 0) {
    db_df <- read_view_db(table, range(db_dates), station_ids)
    if (is.null(db_df)) {
      db_df <- bind_rows_fill(lapply(db_dates, function(d) excel_reader(d, station_ids)))
    }
    parts[[length(parts) + 1]] <- db_df
  }

  if (length(recent_dates) > 0) {
    parts[[length(parts) + 1]] <- bind_rows_fill(lapply(recent_dates, function(d) excel_reader(d, station_ids)))
  }

  bind_rows_fill(parts)
}

read_hourly <- function(date_val, station_ids = integer(0)) {
  read_hourly_range(c(date_val, date_val), station_ids)
}

read_hourly_range <- function(date_range, station_ids = integer(0)) {
  read_range_fast("hourly", date_range, station_ids, read_hourly_excel)
}

read_hourly_dates <- function(dates, station_ids = integer(0)) {
  if (length(dates) == 0) return(data.frame())
  df <- read_hourly_range(range(as.Date(dates)), station_ids)
  if (nrow(df) > 0 && "date_str" %in% names(df)) {
    df <- df[as.Date(df$date_str) %in% as.Date(dates), , drop = FALSE]
  }
  df
}

read_hourly_month <- function(year_val, month_val) {
  month_file <- file.path(DATA_DIR, year_val, month_val, "hourly.xlsx")
  if (file.exists(month_file)) return(read_xlsx_safe(month_file))

  month_dir <- file.path(DATA_DIR, year_val, month_val)
  if (!dir.exists(month_dir)) return(data.frame())
  day_dirs <- list.dirs(month_dir, full.names = TRUE, recursive = FALSE)
  files <- file.path(day_dirs, "hourly.xlsx")
  files <- files[file.exists(files)]
  bind_rows_fill(lapply(files, read_xlsx_safe))
}

read_raw20_month <- function(year_val, month_val) {
  read_xlsx_safe(file.path(DATA_DIR, year_val, month_val, "raw_20min.xlsx"))
}

read_raw20_range <- function(date_range, station_ids = integer(0)) {
  read_range_fast("raw20", date_range, station_ids, read_raw20_excel)
}

read_daily_summary <- function(year_val, month_val) {
  read_xlsx_safe(file.path(DATA_DIR, year_val, month_val, "daily_summary.xlsx"))
}

read_daily_range <- function(date_range, station_ids = integer(0)) {
  read_range_fast("daily", date_range, station_ids, read_daily_excel)
}

add_station_meta <- function(df) {
  if (nrow(df) == 0 || nrow(stations_df) == 0 || !"StationId" %in% names(df)) return(df)
  ref_cols <- intersect(c("StationId", "city", "PNZ", "adress"), names(stations_df))
  merge(df, stations_df[, ref_cols, drop = FALSE], by = "StationId", all.x = TRUE)
}

read_monthly_summary <- function(year_val, month_val) {
  read_xlsx_safe(file.path(DATA_DIR, year_val, month_val, "monthly_summary.xlsx"))
}

read_yearly_summary <- function(year_val) {
  read_xlsx_safe(file.path(DATA_DIR, year_val, "yearly_summary.xlsx"))
}

available_years <- function() {
  years <- list.dirs(DATA_DIR, full.names = FALSE, recursive = FALSE)
  years <- years[grepl("^[0-9]{4}$", years)]
  sort(years, decreasing = TRUE)
}

monthly_report_path <- function(date_range) {
  dates <- seq(as.Date(date_range[1]), as.Date(date_range[2]), by = "day")
  months <- unique(format(dates, "%Y-%m"))
  if (length(months) != 1) return(NA_character_)
  file.path(DATA_DIR, substr(months, 1, 4), substr(months, 6, 7), "monthly_report.xlsx")
}

yearly_report_path <- function(date_range) {
  dates <- seq(as.Date(date_range[1]), as.Date(date_range[2]), by = "day")
  years <- unique(format(dates, "%Y"))
  if (length(years) != 1) return(NA_character_)
  file.path(DATA_DIR, years, "yearly_report.xlsx")
}

station_pnz_num <- function(station_value) {
  if (is.null(station_value) || length(station_value) != 1 || identical(station_value, "ALL")) return(NA_integer_)
  if (is.na(station_value) || !nzchar(station_value)) return(NA_integer_)
  if (nrow(stations_df) == 0) return(NA_integer_)

  sid <- suppressWarnings(as.integer(station_value))
  row <- stations_df[!is.na(stations_df$StationId) & stations_df$StationId == sid, , drop = FALSE]
  if (nrow(row) == 0 || !"PNZ" %in% names(row)) return(NA_integer_)

  pnz_num <- suppressWarnings(as.integer(gsub("[^0-9]", "", as.character(row$PNZ[1]))))
  if (is.na(pnz_num)) NA_integer_ else pnz_num
}

yearly_station_report_path <- function(date_range, station_value) {
  dates <- seq(as.Date(date_range[1]), as.Date(date_range[2]), by = "day")
  years <- unique(format(dates, "%Y"))
  if (length(years) != 1) return(NA_character_)

  pnz_num <- station_pnz_num(station_value)
  if (is.na(pnz_num)) return(NA_character_)

  file.path(DATA_DIR, years, paste0("yearly_report_pnz", pnz_num, ".xlsx"))
}

bind_rows_fill <- function(parts) {
  parts <- Filter(function(x) !is.null(x) && nrow(x) > 0, parts)
  if (length(parts) == 0) return(data.frame())

  all_cols <- unique(unlist(lapply(parts, names), use.names = FALSE))
  parts <- lapply(parts, function(x) {
    for (cc in setdiff(all_cols, names(x))) x[[cc]] <- NA
    x[, all_cols, drop = FALSE]
  })
  do.call(rbind, parts)
}

filter_download_df <- function(df, station_value, city_value) {
  if (nrow(df) == 0 || !"StationId" %in% names(df)) return(df)

  station_ids <- station_ids_from_input(station_value, city_value)
  if (length(station_ids) > 0) {
    return(df[!is.na(df$StationId) & df$StationId %in% station_ids, , drop = FALSE])
  }

  city_value <- value_or_default(city_value, "ALL")
  if (!identical(city_value, "ALL")) {
    ids <- station_ids_for_city(city_value)
    df <- df[!is.na(df$StationId) & df$StationId %in% ids, , drop = FALSE]
  }
  df
}

filter_date_str_range <- function(df, dates) {
  if (is.null(df) || nrow(df) == 0 || !"date_str" %in% names(df)) return(df)
  row_dates <- as.Date(df$date_str)
  df[!is.na(row_dates) & row_dates >= min(dates) & row_dates <= max(dates), , drop = FALSE]
}

simplify_daily_summary <- function(df) {
  if (is.null(df) || nrow(df) == 0) return(df)
  drop_cols <- intersect(c("ikv_max", "ikv_avg"), names(df))
  df[, setdiff(names(df), drop_cols), drop = FALSE]
}

write_no_data_xlsx <- function(path) {
  write.xlsx(data.frame(Сообщение = "Нет данных за выбранный период"), path, overwrite = TRUE)
}

export_column_labels <- function() {
  labels <- c(
    StationId = "ID станции",
    city = "Город",
    PNZ = "ПНЗ",
    adress = "Адрес",
    dt_20min = "Дата и время (20 минут, UTC+5)",
    dt_hour = "Дата и час (UTC+5)",
    date_str = "Дата",
    year_str = "Год",
    month_str = "Месяц",
    time_ts = "Unix время 20 минут (UTC+5)",
    hour_ts = "Unix час (UTC+5)",
    hours_count = "Количество часов",
    intervals_count = "Количество 20-минутных интервалов",
    days_count = "Количество дней",
    ikv_total = "ИКВ",
    ikv_label = "Категория ИКВ",
    ikv_dominant = "Основной загрязнитель"
  )

  for (pc in poll_display_cols) {
    labels[pc] <- paste0(pc, ", мг/м3")
    labels[paste0(pc, "_avg")] <- paste0(pc, " среднее/расчетное, мг/м3")
    labels[paste0(pc, "_ikv")] <- paste0(pc, " ИКВ")
    labels[paste0(pc, "_value")] <- paste0(pc, " Value, мг/м3")
    labels[paste0(pc, "_minimum")] <- paste0(pc, " Minimum, мг/м3")
    labels[paste0(pc, "_maximum")] <- paste0(pc, " Maximum, мг/м3")
  }
  labels
}

export_title <- function(type) {
  switch(
    type,
    raw20 = "20-минутные данные",
    hourly = "Почасовые данные",
    daily = "Дневная сводка",
    "Данные"
  )
}

add_station_meta_for_export <- function(df) {
  if (is.null(df) || nrow(df) == 0 || !"StationId" %in% names(df) || nrow(stations_df) == 0) return(df)

  row_id <- seq_len(nrow(df))
  df$.row_id <- row_id
  ref_cols <- intersect(c("StationId", "city", "PNZ", "adress"), names(stations_df))
  for (cc in setdiff(ref_cols, "StationId")) {
    if (cc %in% names(df)) df[[cc]] <- NULL
  }
  df <- merge(df, stations_df[, ref_cols, drop = FALSE], by = "StationId", all.x = TRUE)
  df <- df[order(df$.row_id), , drop = FALSE]
  df$.row_id <- NULL
  df
}

prepare_export_df <- function(df, type) {
  if (is.null(df) || nrow(df) == 0) return(data.frame())
  df <- add_station_meta_for_export(df)

  raw_cols <- as.vector(unlist(lapply(poll_display_cols, function(pc) {
    c(paste0(pc, "_value"), paste0(pc, "_minimum"), paste0(pc, "_maximum"))
  }), use.names = FALSE))
  order_cols <- switch(
    type,
    raw20 = c("dt_20min", "date_str", "StationId", "city", "PNZ", "adress", raw_cols),
    hourly = c("dt_hour", "date_str", "StationId", "city", "PNZ", "adress",
               poll_display_cols, "ikv_total", "ikv_label", "ikv_dominant"),
    daily = c("date_str", "StationId", "city", "PNZ", "adress",
              "hours_count", "intervals_count", "days_count",
              "ikv_total", "ikv_label", "ikv_dominant",
              paste0(poll_display_cols, "_avg"), paste0(poll_display_cols, "_ikv")),
    names(df)
  )
  order_cols <- intersect(order_cols, names(df))
  extra_cols <- setdiff(names(df), order_cols)
  df <- df[, c(order_cols, extra_cols), drop = FALSE]

  labels <- export_column_labels()
  names(df) <- ifelse(names(df) %in% names(labels), labels[names(df)], names(df))
  df
}

write_export_xlsx <- function(df, path, type, title = NULL) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  if (is.null(df) || nrow(df) == 0) {
    write_no_data_xlsx(path)
    return(invisible(FALSE))
  }

  df <- prepare_export_df(df, type)
  title <- value_or_default(title, export_title(type))

  wb <- createWorkbook()
  addWorksheet(wb, "Данные", gridLines = FALSE)
  writeData(wb, "Данные", title, startRow = 1, startCol = 1, colNames = FALSE)
  if (ncol(df) > 1) mergeCells(wb, "Данные", cols = 1:ncol(df), rows = 1)
  writeData(wb, "Данные", df, startRow = 3, startCol = 1, keepNA = FALSE)

  title_style <- createStyle(textDecoration = "bold", fontSize = 14, fontColour = "#173544", halign = "left")
  header_style <- createStyle(
    textDecoration = "bold", fontColour = "#FFFFFF", fgFill = "#2f83b7",
    border = "TopBottomLeftRight", borderColour = "#9fb6c6",
    halign = "center", valign = "center", wrapText = TRUE
  )
  body_style <- createStyle(border = "TopBottomLeftRight", borderColour = "#d9e1e8", valign = "top")
  num_style <- createStyle(numFmt = "0.000000", border = "TopBottomLeftRight", borderColour = "#d9e1e8")

  addStyle(wb, "Данные", title_style, rows = 1, cols = 1, stack = FALSE)
  addStyle(wb, "Данные", header_style, rows = 3, cols = seq_len(ncol(df)), gridExpand = TRUE, stack = FALSE)
  addStyle(wb, "Данные", body_style, rows = 4:(nrow(df) + 3), cols = seq_len(ncol(df)), gridExpand = TRUE, stack = FALSE)

  numeric_cols <- which(vapply(df, is.numeric, logical(1)))
  numeric_cols <- setdiff(numeric_cols, which(names(df) %in% c("ID станции", "Год", "Месяц", "Количество часов", "Количество 20-минутных интервалов", "Количество дней")))
  if (length(numeric_cols) > 0) {
    addStyle(wb, "Данные", num_style, rows = 4:(nrow(df) + 3), cols = numeric_cols, gridExpand = TRUE, stack = TRUE)
  }

  freezePane(wb, "Данные", firstActiveRow = 4)
  addFilter(wb, "Данные", rows = 3, cols = seq_len(ncol(df)))
  setRowHeights(wb, "Данные", rows = 3, heights = 36)
  setColWidths(wb, "Данные", cols = seq_len(ncol(df)), widths = "auto")
  wide_cols <- which(names(df) %in% c("Адрес", "Категория ИКВ", "Основной загрязнитель"))
  if (length(wide_cols) > 0) setColWidths(wb, "Данные", cols = wide_cols, widths = 24)

  saveWorkbook(wb, path, overwrite = TRUE)
  invisible(TRUE)
}

zip_output_files <- function(zip_path, files) {
  zip_bin <- Sys.which("zip")
  if (nzchar(zip_bin)) {
    status <- system2(zip_bin, args = c("-q", "-j", "-0", zip_path, files))
    if (identical(status, 0L)) return(invisible(TRUE))
  }

  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(dirname(files[1]))
  utils::zip(zipfile = zip_path, files = basename(files))
  invisible(TRUE)
}

download_has_filter <- function(station_value, city_value) {
  station_value <- station_value[!is.na(station_value) & nzchar(station_value)]
  if (length(station_value) > 0) return(TRUE)
  !identical(value_or_default(city_value, "ALL"), "ALL")
}

station_id_set_key <- function(ids) {
  ids <- sort(unique(suppressWarnings(as.integer(ids))))
  ids <- ids[!is.na(ids)]
  if (length(ids) == 0) return(NA_character_)
  checksum <- sum((ids %% 100000L) * (seq_along(ids) %% 997L))
  paste0("ids_", length(ids), "_", min(ids), "_", max(ids), "_", checksum)
}

whole_city_selection_key <- function(station_value, city_value) {
  city_value <- value_or_default(city_value, "ALL")
  if (identical(city_value, "ALL")) return(NA_character_)

  city_ids <- sort(unique(station_ids_for_city(city_value)))
  city_ids <- city_ids[!is.na(city_ids)]
  if (length(city_ids) == 0) return(NA_character_)

  selected <- station_ids_from_input(station_value, city_value)
  if (length(selected) == 0 || setequal(selected, city_ids)) {
    return(station_id_set_key(city_ids))
  }
  NA_character_
}

download_export_cache_key <- function(station_value, city_value) {
  station_ids <- station_ids_from_input(station_value, city_value)
  if (length(station_ids) > 0) return(station_id_set_key(station_ids))

  city_value <- value_or_default(city_value, "ALL")
  if (identical(city_value, "ALL")) return("all")

  station_id_set_key(station_ids_for_city(city_value))
}

month_export_cache_path <- function(kind, ym, key) {
  if (is.na(key) || !nzchar(key)) return(NA_character_)
  file.path(DATA_DIR, substr(ym, 1, 4), substr(ym, 6, 7), "exports", paste0(kind, "_", key, ".xlsx"))
}

export_job_type_label <- function(type) {
  switch(
    type,
    hourly = "Почасовые данные ZIP",
    raw20 = "20-минутные данные ZIP",
    daily = "Дневная сводка Excel",
    period = "Итог за период Excel",
    annual = "Годовой итог Excel",
    type
  )
}

new_export_job_id <- function(type) {
  suffix <- paste(sample(c(0:9, letters), 8, replace = TRUE), collapse = "")
  paste0(format(Sys.time(), "%Y%m%d_%H%M%S"), "_", type, "_", suffix)
}

export_job_status_path <- function(job_id) {
  file.path(JOB_STATUS_DIR, paste0(job_id, ".csv"))
}

write_export_job_status <- function(job) {
  dir.create(JOB_STATUS_DIR, recursive = TRUE, showWarnings = FALSE)
  path <- export_job_status_path(job$job_id[1])
  tmp <- tempfile(pattern = "job_status_", tmpdir = JOB_STATUS_DIR, fileext = ".csv")
  write.csv(job, tmp, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  file.rename(tmp, path)
  invisible(path)
}

export_job_public_path <- function(job_id, filename) {
  file.path(JOB_PUBLIC_DIR, job_id, filename)
}

publish_export_job_file <- function(job_id, source_file, filename) {
  if (is.na(job_id) || !nzchar(job_id) || is.na(filename) || !nzchar(filename)) return(FALSE)
  if (is.na(source_file) || !nzchar(source_file) || !file.exists(source_file)) return(FALSE)

  public_dir <- file.path(JOB_PUBLIC_DIR, job_id)
  dir.create(public_dir, recursive = TRUE, showWarnings = FALSE)
  public_path <- file.path(public_dir, filename)
  if (file.exists(public_path)) unlink(public_path, force = TRUE)

  linked <- tryCatch(file.link(source_file, public_path), warning = function(w) FALSE, error = function(e) FALSE)
  if (!isTRUE(linked)) {
    linked <- tryCatch(file.copy(source_file, public_path, overwrite = TRUE), warning = function(w) FALSE, error = function(e) FALSE)
  }
  isTRUE(linked) && file.exists(public_path)
}

read_export_job_status <- function(path) {
  tryCatch(read.csv(path, stringsAsFactors = FALSE, fileEncoding = "UTF-8"), error = function(e) NULL)
}

cleanup_export_jobs <- function(max_age_days = 14) {
  status_files <- list.files(JOB_STATUS_DIR, pattern = "[.]csv$", full.names = TRUE)
  if (length(status_files) == 0) return(invisible(FALSE))
  cutoff <- Sys.time() - max_age_days * 86400
  for (path in status_files) {
    info <- file.info(path)
    if (is.na(info$mtime) || info$mtime >= cutoff) next
    job_id <- sub("[.]csv$", "", basename(path))
    unlink(path, force = TRUE)
    unlink(file.path(JOB_OUTPUT_DIR, job_id), recursive = TRUE, force = TRUE)
    unlink(file.path(JOB_PUBLIC_DIR, job_id), recursive = TRUE, force = TRUE)
    unlink(file.path(JOB_LOG_DIR, paste0(job_id, ".log")), force = TRUE)
  }
  invisible(TRUE)
}

read_export_jobs <- function(limit = 50) {
  cleanup_export_jobs()
  status_files <- list.files(JOB_STATUS_DIR, pattern = "[.]csv$", full.names = TRUE)
  if (length(status_files) == 0) return(data.frame())
  parts <- Filter(function(x) !is.null(x) && nrow(x) > 0, lapply(status_files, read_export_job_status))
  if (length(parts) == 0) return(data.frame())
  df <- bind_rows_fill(parts)
  if ("created_at" %in% names(df)) {
    df <- df[order(df$created_at, decreasing = TRUE), , drop = FALSE]
  }
  head(df, limit)
}

resolve_export_station_ids <- function(station_value, city_value) {
  ids <- station_ids_from_input(station_value, city_value)
  if (length(ids) > 0) return(sort(unique(ids)))
  city_value <- value_or_default(city_value, "ALL")
  if (!identical(city_value, "ALL")) return(sort(unique(station_ids_for_city(city_value))))
  integer(0)
}

export_job_download_url <- function(job_id, filename) {
  if (is.na(filename) || !nzchar(filename)) return("")
  paste0("export_jobs/", job_id, "/", utils::URLencode(filename, reserved = TRUE))
}

export_request_key <- function(type, from_date, to_date, year_val, station_ids, cache_key) {
  ids <- sort(unique(suppressWarnings(as.integer(station_ids))))
  ids <- ids[!is.na(ids)]
  paste(
    type,
    value_or_default(from_date, ""),
    value_or_default(to_date, ""),
    value_or_default(year_val, ""),
    value_or_default(cache_key, "all"),
    if (length(ids) == 0) "all" else paste(ids, collapse = ","),
    sep = "|"
  )
}

find_export_job_by_key <- function(request_key) {
  if (is.na(request_key) || !nzchar(request_key)) return(NULL)
  jobs <- read_export_jobs(200)
  if (is.null(jobs) || nrow(jobs) == 0 || !"request_key" %in% names(jobs)) return(NULL)
  jobs$request_key <- as.character(jobs$request_key)
  jobs$status <- as.character(jobs$status)
  hits <- jobs[!is.na(jobs$request_key) & jobs$request_key == request_key &
                 jobs$status %in% c("queued", "running", "done"), , drop = FALSE]
  if (nrow(hits) == 0) return(NULL)
  hits[1, , drop = FALSE]
}

data_file_date <- function(path) {
  rel <- sub(paste0("^", normalizePath(DATA_DIR, winslash = "/", mustWork = FALSE), "/?"), "", normalizePath(path, winslash = "/", mustWork = FALSE))
  parts <- strsplit(rel, "/", fixed = TRUE)[[1]]
  if (length(parts) >= 3 && grepl("^[0-9]{4}$", parts[1]) && grepl("^[0-9]{2}$", parts[2]) && grepl("^[0-9]{2}$", parts[3])) {
    return(as.Date(paste(parts[1], parts[2], parts[3], sep = "-")))
  }
  if (length(parts) >= 2 && grepl("^[0-9]{4}$", parts[1]) && grepl("^[0-9]{2}$", parts[2])) {
    return(as.Date(paste0(parts[1], "-", parts[2], "-01")))
  }
  if (length(parts) >= 1 && grepl("^[0-9]{4}$", parts[1])) {
    return(as.Date(paste0(parts[1], "-01-01")))
  }
  as.Date(NA)
}

latest_data_file_info <- function(pattern) {
  files <- list.files(DATA_DIR, pattern = pattern, recursive = TRUE, full.names = TRUE)
  files <- files[file.exists(files)]
  if (length(files) == 0) return(list(date = NA_character_, mtime = NA_character_, rows = NA_character_, path = ""))

  dates <- vapply(files, function(p) as.character(data_file_date(p)), character(1))
  mtimes <- file.info(files)$mtime
  ord <- order(dates, mtimes, decreasing = TRUE, na.last = TRUE)
  file <- files[ord[1]]
  df <- read_xlsx_safe(file)
  list(
    date = value_or_default(dates[ord[1]], ""),
    mtime = if (is.na(file.info(file)$mtime)) "" else format(file.info(file)$mtime, "%Y-%m-%d %H:%M"),
    rows = if (is.null(df)) "" else format(nrow(df), big.mark = " "),
    path = sub(paste0("^", DATA_DIR, "/?"), "", file)
  )
}

fetch_log_tail <- function(n = 80) {
  path <- file.path(BASE_DIR, "logs", "fetch.log")
  if (!file.exists(path)) return("Лог обработки пока не найден.")
  lines <- tryCatch(readLines(path, warn = FALSE, encoding = "UTF-8"), error = function(e) character(0))
  if (length(lines) == 0) return("Лог пустой.")
  paste(tail(lines, n), collapse = "\n")
}

last_fetch_done_time <- function() {
  text <- fetch_log_tail(300)
  lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  done <- grep("\\]fetch[.]R done", lines, value = TRUE)
  if (length(done) == 0) return("")
  sub("^\\[([^]]+)\\].*$", "\\1", tail(done, 1))
}

disk_status <- function() {
  out <- tryCatch(system2("df", args = c("-h", BASE_DIR), stdout = TRUE, stderr = FALSE), error = function(e) character(0))
  if (length(out) < 2) return(list(used = "", avail = "", pct = "", color = "blue"))
  cols <- strsplit(gsub("[[:space:]]+", " ", trimws(out[2])), " ", fixed = TRUE)[[1]]
  pct <- if (length(cols) >= 5) cols[5] else ""
  used_num <- suppressWarnings(as.integer(gsub("[^0-9]", "", pct)))
  color <- if (is.na(used_num)) "blue" else if (used_num >= 90) "red" else if (used_num >= 75) "yellow" else "green"
  list(
    used = if (length(cols) >= 3) cols[3] else "",
    avail = if (length(cols) >= 4) cols[4] else "",
    pct = pct,
    color = color
  )
}

year_coverage_df <- function() {
  years <- list.dirs(DATA_DIR, recursive = FALSE, full.names = FALSE)
  years <- years[grepl("^[0-9]{4}$", years)]
  if (length(years) == 0) return(data.frame())

  rows <- lapply(sort(years), function(year_val) {
    ydir <- file.path(DATA_DIR, year_val)
    raw_files <- list.files(ydir, pattern = "^raw_20min[.]xlsx$", recursive = TRUE, full.names = TRUE)
    hourly_files <- list.files(ydir, pattern = "^hourly[.]xlsx$", recursive = TRUE, full.names = TRUE)
    daily_files <- list.files(ydir, pattern = "^daily_summary[.]xlsx$", recursive = TRUE, full.names = TRUE)
    monthly_files <- list.files(ydir, pattern = "^monthly_summary[.]xlsx$", recursive = TRUE, full.names = TRUE)
    dates <- suppressWarnings(as.Date(vapply(c(raw_files, hourly_files), function(p) as.character(data_file_date(p)), character(1))))
    dates <- dates[!is.na(dates)]
    size <- sum(file.info(list.files(ydir, recursive = TRUE, full.names = TRUE))$size, na.rm = TRUE)
    data.frame(
      `Год` = year_val,
      `Месяцев` = length(unique(basename(dirname(c(daily_files, monthly_files))))),
      `Дней 20 минут` = sum(grepl("/[0-9]{2}/[0-9]{2}/raw_20min[.]xlsx$", raw_files)),
      `Дней почасово` = sum(grepl("/[0-9]{2}/[0-9]{2}/hourly[.]xlsx$", hourly_files)),
      `Месячных сводок` = length(daily_files),
      `Последняя дата` = if (length(dates) == 0) "" else as.character(max(dates)),
      `Размер` = paste0(round(size / 1024 / 1024, 1), " MB"),
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

queue_status_df <- function() {
  jobs <- read_export_jobs(20)
  if (is.null(jobs) || nrow(jobs) == 0) return(data.frame(Сообщение = "Очередь пуста."))
  for (cc in c("created_at", "label", "status", "progress", "message", "params")) {
    if (!cc %in% names(jobs)) jobs[[cc]] <- ""
    jobs[[cc]] <- as.character(jobs[[cc]])
  }
  labels <- c(queued = "В очереди", running = "В работе", done = "Готово", error = "Ошибка")
  status <- ifelse(jobs$status %in% names(labels), labels[jobs$status], jobs$status)
  progress <- suppressWarnings(as.integer(jobs$progress))
  progress[is.na(progress)] <- 0
  data.frame(
    `Создано` = jobs$created_at,
    `Тип` = jobs$label,
    `Статус` = status,
    `Готово` = paste0(progress, "%"),
    `Сообщение` = short_text(jobs$message, 70),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

is_full_month_dates <- function(dates, ym) {
  first_day <- as.Date(paste0(ym, "-01"))
  last_day <- seq(first_day, by = "month", length.out = 2)[2] - 1
  min(dates) <= first_day && max(dates) >= last_day
}

short_text <- function(x, width = 64) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  too_long <- nchar(x, type = "width") > width
  x[too_long] <- paste0(substr(x[too_long], 1, width - 1), "...")
  x
}

format_job_params <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- gsub("(^|; )from=", "\\1с=", x, perl = TRUE)
  x <- gsub("(^|; )to=", "\\1по=", x, perl = TRUE)
  x <- gsub("(^|; )year=", "\\1год=", x, perl = TRUE)
  x <- gsub("(^|; )stations=all", "\\1станции=все", x, perl = TRUE)
  x <- gsub("(^|; )stations=", "\\1станции=", x, perl = TRUE)
  x
}

format_table_df <- function(df, show_cols) {
  df <- df[, show_cols, drop = FALSE]

  if ("adress" %in% names(df)) df$adress <- short_text(df$adress, 70)

  numeric_cols <- names(df)[vapply(df, is.numeric, logical(1))]
  for (cc in numeric_cols) {
    if (cc %in% c("StationId", "hours_count", "days_count")) {
      df[[cc]] <- as.integer(round(df[[cc]]))
    } else if (grepl("ikv|aqi", cc, ignore.case = TRUE)) {
      df[[cc]] <- round(df[[cc]], 2)
    } else {
      df[[cc]] <- round(df[[cc]], 6)
    }
  }

  display_names <- c(
    dt_20min = "Дата/20 мин", dt_hour = "Дата/час", date_str = "Дата",
    StationId = "ID", city = "Город", PNZ = "ПНЗ", adress = "Адрес",
    hours_count = "Часов", days_count = "Дней",
    NO2 = "NO2", CO = "CO", SO2 = "SO2", O3 = "O3", PM10 = "PM10", "PM2.5" = "PM2.5",
    NO2_avg = "NO2", CO_avg = "CO", SO2_avg = "SO2", O3_avg = "O3",
    PM10_avg = "PM10", "PM2.5_avg" = "PM2.5",
    ikv_total = "ИКВ", ikv_max = "ИКВ макс.", ikv_avg = "ИКВ сред.",
    ikv_label = "Категория", ikv_dominant = "Главный загрязнитель",
    SO2_ikv = "SO2 ИКВ", "PM2.5_ikv" = "PM2.5 ИКВ", PM10_ikv = "PM10 ИКВ",
    NO2_ikv = "NO2 ИКВ", CO_ikv = "CO ИКВ", O3_ikv = "O3 ИКВ"
  )
  for (pc in poll_display_cols) {
    display_names[paste0(pc, "_value")] <- paste(pc, "Value")
    display_names[paste0(pc, "_minimum")] <- paste(pc, "Minimum")
    display_names[paste0(pc, "_maximum")] <- paste(pc, "Maximum")
  }
  names(df) <- ifelse(names(df) %in% names(display_names), display_names[names(df)], names(df))
  df
}

dt_language <- list(
  search = "Поиск:",
  lengthMenu = "Показать _MENU_ строк",
  info = "Строки _START_-_END_ из _TOTAL_",
  infoEmpty = "Нет строк",
  infoFiltered = "(отфильтровано из _MAX_)",
  zeroRecords = "Нет данных",
  paginate = list(previous = "Назад", `next` = "Вперед")
)

dt_options <- function(df, page_length = 25) {
  numeric_targets <- which(vapply(df, is.numeric, logical(1))) - 1
  wrap_targets <- which(names(df) %in% c("Адрес", "Категория", "Главный загрязнитель")) - 1
  column_defs <- list()
  if (length(numeric_targets) > 0) {
    column_defs[[length(column_defs) + 1]] <- list(className = "dt-right", targets = numeric_targets)
  }
  if (length(wrap_targets) > 0) {
    column_defs[[length(column_defs) + 1]] <- list(className = "dt-wrap", targets = wrap_targets)
  }
  list(
    pageLength = page_length,
    lengthMenu = list(c(10, 25, 50, 100, -1), c("10", "25", "50", "100", "Все")),
    scrollX = TRUE,
    autoWidth = FALSE,
    ordering = TRUE,
    searchHighlight = TRUE,
    dom = "<'row'<'col-sm-6'l><'col-sm-6'f>>tip",
    language = dt_language,
    columnDefs = column_defs
  )
}

render_eco_table <- function(df, page_length = 25) {
  datatable(
    df,
    class = "compact stripe hover row-border",
    options = dt_options(df, page_length),
    rownames = FALSE
  )
}

date_count <- function(date_range) {
  length(seq(as.Date(date_range[1]), as.Date(date_range[2]), by = "day"))
}

estimated_view_rows <- function(date_range, station_ids, multiplier) {
  date_count(date_range) * length(station_ids) * multiplier
}

too_large_hourly_request <- function(date_range, station_ids) {
  estimated_view_rows(date_range, station_ids, 24) > 15000
}

too_large_raw20_request <- function(date_range, station_ids) {
  estimated_view_rows(date_range, station_ids, 72) > 30000
}

too_large_daily_request <- function(date_range, station_ids) {
  estimated_view_rows(date_range, station_ids, 1) > 50000
}

too_large_message <- function(label, date_range, station_ids, multiplier, limit_rows) {
  paste0(
    "Слишком большой запрос для просмотра: ", label, ", примерно ",
    format(estimated_view_rows(date_range, station_ids, multiplier), big.mark = " "),
    " строк. Лимит экрана: ", format(limit_rows, big.mark = " "),
    " строк. Уменьшите период/количество станций или скачайте полный период во вкладке 'Скачать'."
  )
}

safe_view_read <- function(expr, type, station_ids) {
  tryCatch(
    list(type = type, df = add_station_meta(expr), station_ids = station_ids),
    error = function(e) {
      list(
        type = type, df = data.frame(), station_ids = station_ids,
        message = paste("Не удалось загрузить данные для просмотра:", e$message)
      )
    }
  )
}

finite_numeric <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  x[is.finite(x)]
}

format_poll_value <- function(x, digits = 6) {
  x <- suppressWarnings(as.numeric(x))
  if (length(x) == 0 || !is.finite(x[1])) return("NA")
  format(round(x[1], digits), scientific = FALSE, trim = TRUE)
}

station_plot_labels <- function(ids) {
  ids_chr <- as.character(ids)
  labels <- station_label_map()[ids_chr]
  missing <- is.na(labels) | !nzchar(labels)
  labels[missing] <- paste0("ID ", ids_chr[missing])
  as.character(labels)
}

plotly_message <- function(message) {
  p <- plotly::plot_ly(type = "scatter", mode = "markers")
  p <- plotly::layout(
    p,
    xaxis = list(visible = FALSE, zeroline = FALSE),
    yaxis = list(visible = FALSE, zeroline = FALSE),
    annotations = list(list(
      text = message, x = 0.5, y = 0.5, xref = "paper", yref = "paper",
      showarrow = FALSE, font = list(size = 16, color = "#5d6b76")
    )),
    paper_bgcolor = "#ffffff",
    plot_bgcolor = "#ffffff",
    margin = list(l = 20, r = 20, t = 20, b = 20)
  )
  plotly::config(p, displaylogo = FALSE)
}

parse_time_values <- function(df, value_col, fallback_ts_col = NULL) {
  if (nrow(df) == 0) return(as.POSIXct(character(0), tz = "Asia/Qyzylorda"))

  out <- rep(as.POSIXct(NA, tz = "Asia/Qyzylorda"), nrow(df))
  if (value_col %in% names(df)) {
    x <- df[[value_col]]
    if (inherits(x, "POSIXt")) {
      out <- as.POSIXct(x, tz = "Asia/Qyzylorda")
    } else if (inherits(x, "Date")) {
      out <- as.POSIXct(x, tz = "Asia/Qyzylorda")
    } else if (is.numeric(x)) {
      out <- tryCatch(as.POSIXct(openxlsx::convertToDateTime(x), tz = "Asia/Qyzylorda"), error = function(e) out)
    } else {
      x_chr <- gsub("T", " ", as.character(x), fixed = TRUE)
      out <- suppressWarnings(as.POSIXct(
        x_chr, tz = "Asia/Qyzylorda",
        tryFormats = c("%Y-%m-%d %H:%M:%S", "%Y-%m-%d %H:%M", "%Y-%m-%d")
      ))
    }
  }

  if (all(is.na(out)) && !is.null(fallback_ts_col) && fallback_ts_col %in% names(df)) {
    ts <- suppressWarnings(as.numeric(df[[fallback_ts_col]]))
    out <- as.POSIXct(ts, origin = "1970-01-01", tz = "Asia/Qyzylorda")
  }
  out
}

hex_to_rgba <- function(color, alpha = 1) {
  rgb <- grDevices::col2rgb(color)
  sprintf("rgba(%d,%d,%d,%.2f)", rgb[1], rgb[2], rgb[3], alpha)
}

plot_layout_common <- function(p, y_title) {
  p <- plotly::layout(
    p,
    hovermode = "x unified",
    paper_bgcolor = "#ffffff",
    plot_bgcolor = "#ffffff",
    margin = list(l = 64, r = 24, t = 28, b = 82),
    legend = list(orientation = "h", x = 0, y = -0.18, font = list(size = 11)),
    xaxis = list(
      title = "",
      type = "date",
      showgrid = TRUE,
      gridcolor = "#e8edf2",
      zeroline = FALSE,
      rangeslider = list(visible = FALSE)
    ),
    yaxis = list(
      title = y_title,
      rangemode = "tozero",
      showgrid = TRUE,
      gridcolor = "#e8edf2",
      zeroline = TRUE,
      zerolinecolor = "#c8d3dc"
    )
  )
  plotly::config(
    p,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c("lasso2d", "select2d")
  )
}

plot_metric_col <- function(df, type, metric) {
  if (identical(type, "hourly")) {
    if (identical(metric, "IKV")) "ikv_total" else metric
  } else {
    if (identical(metric, "IKV")) {
      if ("ikv_total" %in% names(df)) "ikv_total" else "ikv_max"
    } else {
      paste0(metric, "_avg")
    }
  }
}

plot_metric_timeseries <- function(df, type, metric) {
  metric_col <- plot_metric_col(df, type, metric)
  if (!metric_col %in% names(df)) {
    return(plotly_message("Нет данных по выбранному показателю."))
  }

  df$plot_value <- suppressWarnings(as.numeric(df[[metric_col]]))
  time_col <- if (identical(type, "hourly")) "dt_hour" else "date_str"
  ts_col <- if (identical(type, "hourly")) "hour_ts" else NULL
  df$x_time <- parse_time_values(df, time_col, ts_col)
  df <- df[is.finite(df$plot_value) & !is.na(df$StationId) & !is.na(df$x_time), , drop = FALSE]
  if (nrow(df) == 0) return(plotly_message("Нет числовых данных для графика."))

  rank_df <- aggregate(plot_value ~ StationId, data = df, FUN = max, na.rm = TRUE)
  rank_df <- rank_df[order(rank_df$plot_value, decreasing = TRUE), , drop = FALSE]
  top_ids <- head(rank_df$StationId, 12)
  df <- df[df$StationId %in% top_ids, , drop = FALSE]

  ids <- sort(unique(df$StationId))
  labels <- station_plot_labels(ids)
  colors <- grDevices::hcl.colors(length(ids), palette = "Dark 3")
  p <- plotly::plot_ly()

  for (i in seq_along(ids)) {
    sub <- df[df$StationId == ids[i], , drop = FALSE]
    sub <- sub[order(sub$x_time), , drop = FALSE]
    hover <- paste0(
      "<b>", labels[i], "</b><br>",
      "Время: ", format(sub$x_time, "%Y-%m-%d %H:%M"), "<br>",
      metric, ": ", vapply(sub$plot_value, format_poll_value, character(1))
    )
    p <- plotly::add_trace(
      p,
      x = sub$x_time, y = sub$plot_value,
      type = "scatter", mode = "lines+markers",
      name = labels[i],
      text = hover, hoverinfo = "text",
      line = list(color = colors[i], width = 2.2),
      marker = list(size = 5, color = colors[i])
    )
  }

  y_title <- if (identical(metric, "IKV")) "ИКВ" else "мг/м³"
  plot_layout_common(p, y_title)
}

plot_raw20_timeseries <- function(df, metric) {
  if (identical(metric, "IKV")) {
    return(plotly_message("Для 20-минутного графика выберите вещество: NO2, CO, SO2, O3, PM10 или PM2.5."))
  }

  value_col <- paste0(metric, "_value")
  min_col <- paste0(metric, "_minimum")
  max_col <- paste0(metric, "_maximum")
  required_cols <- c(value_col, min_col, max_col)
  if (!all(required_cols %in% names(df))) {
    return(plotly_message("В 20-минутных данных нет Value/Minimum/Maximum по выбранному веществу."))
  }

  df$y_value <- suppressWarnings(as.numeric(df[[value_col]]))
  df$y_min <- suppressWarnings(as.numeric(df[[min_col]]))
  df$y_max <- suppressWarnings(as.numeric(df[[max_col]]))
  df$x_time <- parse_time_values(df, "dt_20min", "time_ts")
  keep <- !is.na(df$StationId) & !is.na(df$x_time) & (
    is.finite(df$y_value) | is.finite(df$y_min) | is.finite(df$y_max)
  )
  df <- df[keep, , drop = FALSE]
  if (nrow(df) == 0) return(plotly_message("Нет числовых 20-минутных данных для графика."))

  df$rank_value <- ifelse(is.finite(df$y_max), df$y_max, df$y_value)
  rank_df <- aggregate(rank_value ~ StationId, data = df[is.finite(df$rank_value), , drop = FALSE], FUN = max, na.rm = TRUE)
  rank_df <- rank_df[order(rank_df$rank_value, decreasing = TRUE), , drop = FALSE]
  top_ids <- head(rank_df$StationId, 4)
  df <- df[df$StationId %in% top_ids, , drop = FALSE]

  ids <- sort(unique(df$StationId))
  labels <- station_plot_labels(ids)
  colors <- grDevices::hcl.colors(length(ids), palette = "Dark 3")
  p <- plotly::plot_ly()

  for (i in seq_along(ids)) {
    sub <- df[df$StationId == ids[i], , drop = FALSE]
    sub <- sub[order(sub$x_time), , drop = FALSE]
    base_hover <- paste0(
      "<b>", labels[i], "</b><br>",
      "Время: ", format(sub$x_time, "%Y-%m-%d %H:%M"), "<br>"
    )

    p <- plotly::add_trace(
      p,
      x = sub$x_time, y = sub$y_min,
      type = "scatter", mode = "lines",
      name = paste(labels[i], "Minimum"),
      legendgroup = paste0("station_", ids[i]),
      text = paste0(base_hover, metric, " Minimum: ", vapply(sub$y_min, format_poll_value, character(1))),
      hoverinfo = "text",
      line = list(color = hex_to_rgba(colors[i], 0.45), width = 1.4, dash = "dot")
    )
    p <- plotly::add_trace(
      p,
      x = sub$x_time, y = sub$y_max,
      type = "scatter", mode = "lines",
      name = paste(labels[i], "Maximum"),
      legendgroup = paste0("station_", ids[i]),
      text = paste0(base_hover, metric, " Maximum: ", vapply(sub$y_max, format_poll_value, character(1))),
      hoverinfo = "text",
      fill = "tonexty",
      fillcolor = hex_to_rgba(colors[i], 0.10),
      line = list(color = hex_to_rgba(colors[i], 0.65), width = 1.6, dash = "dash")
    )
    p <- plotly::add_trace(
      p,
      x = sub$x_time, y = sub$y_value,
      type = "scatter", mode = "lines",
      name = paste(labels[i], "Value"),
      legendgroup = paste0("station_", ids[i]),
      text = paste0(base_hover, metric, " Value: ", vapply(sub$y_value, format_poll_value, character(1))),
      hoverinfo = "text",
      line = list(color = colors[i], width = 3)
    )
  }

  plot_layout_common(p, paste0(metric, ", мг/м³"))
}

server <- function(input, output, session) {
  jobs_refresh <- reactiveVal(Sys.time())
  status_refresh <- reactiveVal(Sys.time())

  output$city_select_ui <- renderUI({
    cities <- station_cities()
    choices <- c("Все города" = "ALL", setNames(cities, cities))
    selectInput("sel_city", "Город", choices = choices, selected = default_city())
  })

  output$station_select_ui <- renderUI({
    df <- filter_stations(input$sel_city)
    if (nrow(df) == 0) {
      return(selectizeInput("sel_station", "Станции", choices = character(0), multiple = TRUE))
    }
    selectizeInput(
      "sel_station", "Станции", choices = station_choices(df),
      selected = as.character(head(df$StationId, 1)), multiple = TRUE,
      options = list(
        placeholder = "Начните вводить ПНЗ, адрес или ID",
        plugins = list("remove_button"),
        maxOptions = 1000
      )
    )
  })

  output$ov_city_ui <- renderUI({
    cities <- station_cities()
    choices <- c("Все города" = "ALL", setNames(cities, cities))
    selectInput("ov_city", "Город", choices = choices, selected = default_city())
  })

  output$dl_city_ui <- renderUI({
    cities <- station_cities()
    choices <- c("Все города" = "ALL", setNames(cities, cities))
    selectInput("dl_city", "Город", choices = choices, selected = default_city())
  })

  output$dl_station_ui <- renderUI({
    df <- filter_stations(input$dl_city)
    selectizeInput(
      "dl_station", "Станции", choices = station_choices(df),
      selected = character(0), multiple = TRUE,
      options = list(
        placeholder = "Оставьте пустым или выберите нужные станции",
        plugins = list("remove_button"),
        maxOptions = 1000
      )
    )
  })

  output$dl_year_ui <- renderUI({
    years <- available_years()
    selected <- if (length(years) > 0) years[1] else format(Sys.Date(), "%Y")
    selectInput("dl_year", "Год", choices = years, selected = selected)
  })

  queue_export_job <- function(type) {
    if (!type %in% c("hourly", "raw20", "daily", "period", "annual")) {
      showNotification("Неизвестный тип выгрузки.", type = "error")
      return(invisible(FALSE))
    }

    station_ids <- resolve_export_station_ids(input$dl_station, input$dl_city)
    cache_key <- if (length(station_ids) > 0) station_id_set_key(station_ids) else download_export_cache_key(input$dl_station, input$dl_city)
    if (is.na(cache_key) || !nzchar(cache_key)) cache_key <- "all"

    from_date <- ""
    to_date <- ""
    year_val <- ""
    if (identical(type, "annual")) {
      if (is.null(input$dl_year) || is.na(input$dl_year) || !nzchar(as.character(input$dl_year))) {
        showNotification("Выберите год для годового отчета.", type = "error")
        return(invisible(FALSE))
      }
      year_val <- as.character(input$dl_year)
      from_date <- paste0(year_val, "-01-01")
      to_date <- if (as.integer(year_val) == as.integer(format(Sys.Date(), "%Y"))) as.character(Sys.Date()) else paste0(year_val, "-12-31")
    } else {
      if (is.null(input$dl_range) || length(input$dl_range) < 2 || any(is.na(input$dl_range))) {
        showNotification("Выберите период выгрузки.", type = "error")
        return(invisible(FALSE))
      }
      from_date <- as.character(as.Date(input$dl_range[1]))
      to_date <- as.character(as.Date(input$dl_range[2]))
    }

    job_id <- new_export_job_id(type)
    label <- export_job_type_label(type)
    log_path <- file.path(JOB_LOG_DIR, paste0(job_id, ".log"))
    worker_script <- file.path(BASE_DIR, "ops", "export_job.R")
    if (!file.exists(worker_script)) {
      showNotification("Не найден скрипт фоновой выгрузки.", type = "error")
      return(invisible(FALSE))
    }

    request_key <- export_request_key(type, from_date, to_date, year_val, station_ids, cache_key)
    existing_job <- find_export_job_by_key(request_key)
    if (!is.null(existing_job) && nrow(existing_job) > 0) {
      existing_status <- as.character(existing_job$status[1])
      existing_label <- if ("label" %in% names(existing_job)) as.character(existing_job$label[1]) else label
      if (existing_status %in% c("queued", "running")) {
        showNotification(
          paste0(existing_label, ": такая же задача уже есть в очереди или выполняется."),
          type = "warning", duration = 6
        )
        jobs_refresh(Sys.time())
        return(invisible(FALSE))
      }
      existing_file <- if ("file" %in% names(existing_job)) as.character(existing_job$file[1]) else ""
      existing_name <- if ("filename" %in% names(existing_job)) as.character(existing_job$filename[1]) else ""
      if (is.na(existing_file)) existing_file <- ""
      if (is.na(existing_name)) existing_name <- ""
      if (identical(existing_status, "done") && nzchar(existing_file) && nzchar(existing_name) && file.exists(existing_file)) {
        publish_export_job_file(as.character(existing_job$job_id[1]), existing_file, existing_name)
        showNotification(
          paste0(existing_label, ": такой файл уже готов, скачайте его из таблицы статусов."),
          type = "message", duration = 7
        )
        jobs_refresh(Sys.time())
        return(invisible(TRUE))
      }
    }

    params <- paste(c(
      if (nzchar(from_date)) paste0("с=", from_date),
      if (nzchar(to_date)) paste0("по=", to_date),
      if (nzchar(year_val)) paste0("год=", year_val),
      paste0("станции=", if (length(station_ids) == 0) "все" else length(station_ids))
    ), collapse = "; ")

    write_export_job_status(data.frame(
      job_id = job_id,
      type = type,
      label = label,
      status = "queued",
      progress = 0,
      created_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      started_at = "",
      finished_at = "",
      message = "Ожидает очереди",
      file = "",
      filename = "",
      request_key = request_key,
      params = params,
      stringsAsFactors = FALSE
    ))

    cmd_args <- c(
      worker_script,
      "--job-id", job_id,
      "--type", type,
      "--cache-key", cache_key,
      "--request-key", request_key,
      "--label", label
    )
    if (length(station_ids) > 0) cmd_args <- c(cmd_args, "--station-ids", paste(station_ids, collapse = ","))
    if (identical(type, "annual")) {
      cmd_args <- c(cmd_args, "--year", year_val)
    } else {
      cmd_args <- c(cmd_args, "--from", from_date, "--to", to_date)
    }

    r_cmd <- paste(c("Rscript", shQuote(cmd_args)), collapse = " ")
    out_redir <- paste(">>", shQuote(log_path), "2>&1")
    queue_cmd <- paste(
      "if command -v flock >/dev/null 2>&1; then",
      "nohup flock -w 86400 /tmp/app_eco_web_export_queue.lock", r_cmd, out_redir, "&",
      "else",
      "nohup", r_cmd, out_redir, "&",
      "fi"
    )

    ok <- tryCatch({
      status <- system(paste("bash -lc", shQuote(queue_cmd)), wait = TRUE)
      if (!identical(as.integer(status), 0L)) stop("Команда фоновой выгрузки завершилась с кодом ", status)
      TRUE
    }, error = function(e) {
      write_export_job_status(data.frame(
        job_id = job_id,
        type = type,
        label = label,
        status = "error",
        progress = 100,
        created_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
        started_at = "",
        finished_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
        message = e$message,
        file = "",
        filename = "",
        request_key = request_key,
        params = params,
        stringsAsFactors = FALSE
      ))
      FALSE
    })

    jobs_refresh(Sys.time())
    if (ok) {
      showNotification(paste0(label, ": задача поставлена в очередь."), type = "message", duration = 5)
    } else {
      showNotification("Не удалось запустить фоновую задачу.", type = "error")
    }
    invisible(ok)
  }

  observeEvent(input$btn_job_hourly, queue_export_job("hourly"))
  observeEvent(input$btn_job_raw20, queue_export_job("raw20"))
  observeEvent(input$btn_job_daily, queue_export_job("daily"))
  observeEvent(input$btn_job_period, queue_export_job("period"))
  observeEvent(input$btn_job_annual, queue_export_job("annual"))
  observeEvent(input$btn_jobs_refresh, jobs_refresh(Sys.time()))
  observeEvent(input$btn_status_refresh, {
    status_refresh(Sys.time())
    jobs_refresh(Sys.time())
  })

  observeEvent(input$btn_station_all, {
    df <- filter_stations(input$sel_city)
    updateSelectizeInput(session, "sel_station", selected = as.character(df$StationId))
  })

  observeEvent(input$btn_station_clear, {
    updateSelectizeInput(session, "sel_station", selected = character(0))
  })

  observeEvent(input$btn_dl_all, {
    df <- filter_stations(input$dl_city)
    updateSelectizeInput(session, "dl_station", selected = as.character(df$StationId))
  })

  observeEvent(input$btn_dl_clear, {
    updateSelectizeInput(session, "dl_station", selected = character(0))
  })

  observeEvent(input$btn_range_today, {
    updateDateRangeInput(session, "sel_range", start = Sys.Date(), end = Sys.Date())
  })

  observeEvent(input$btn_range_7, {
    updateDateRangeInput(session, "sel_range", start = Sys.Date() - 6, end = Sys.Date())
  })

  observeEvent(input$btn_range_month, {
    start <- as.Date(format(Sys.Date(), "%Y-%m-01"))
    updateDateRangeInput(session, "sel_range", start = start, end = Sys.Date())
  })

  observeEvent(input$btn_range_year, {
    start <- as.Date(format(Sys.Date(), "%Y-01-01"))
    updateDateRangeInput(session, "sel_range", start = start, end = Sys.Date())
  })

  observeEvent(input$btn_ov_today, {
    updateDateInput(session, "ov_date", value = Sys.Date())
  })

  observeEvent(input$btn_ov_yesterday, {
    updateDateInput(session, "ov_date", value = Sys.Date() - 1)
  })

  observeEvent(input$btn_ov_week, {
    updateDateInput(session, "ov_date", value = Sys.Date() - 7)
  })

  observeEvent(input$btn_dl_today, {
    updateDateRangeInput(session, "dl_range", start = Sys.Date(), end = Sys.Date())
  })

  observeEvent(input$btn_dl_7, {
    updateDateRangeInput(session, "dl_range", start = Sys.Date() - 6, end = Sys.Date())
  })

  observeEvent(input$btn_dl_month, {
    start <- as.Date(format(Sys.Date(), "%Y-%m-01"))
    updateDateRangeInput(session, "dl_range", start = start, end = Sys.Date())
  })

  observeEvent(input$btn_dl_year, {
    start <- as.Date(format(Sys.Date(), "%Y-01-01"))
    updateDateRangeInput(session, "dl_range", start = start, end = Sys.Date())
  })

  loaded <- eventReactive(input$btn_load, {
    req(input$sel_range)
    station_value <- input$sel_station
    if (is.null(station_value)) {
      city_stations <- filter_stations(input$sel_city)
      station_value <- as.character(head(city_stations$StationId, 1))
    }
    station_ids <- station_ids_from_input(station_value, input$sel_city)
    if (length(station_ids) == 0) {
      return(list(type = input$view_type, df = data.frame(), station_ids = integer(0), message = "Выберите хотя бы одну станцию."))
    }

    if (identical(input$view_type, "raw20") && too_large_raw20_request(input$sel_range, station_ids)) {
      msg <- too_large_message("20-минутные данные", input$sel_range, station_ids, 72, 30000)
      return(list(type = input$view_type, df = data.frame(), station_ids = station_ids, message = msg))
    }

    if (identical(input$view_type, "hourly") && too_large_hourly_request(input$sel_range, station_ids)) {
      msg <- too_large_message("почасовые данные", input$sel_range, station_ids, 24, 15000)
      return(list(type = input$view_type, df = data.frame(), station_ids = station_ids, message = msg))
    }

    if (identical(input$view_type, "daily") && too_large_daily_request(input$sel_range, station_ids)) {
      msg <- too_large_message("дневная сводка", input$sel_range, station_ids, 1, 50000)
      return(list(type = input$view_type, df = data.frame(), station_ids = station_ids, message = msg))
    }

    if (input$view_type == "raw20") {
      safe_view_read({
        df <- read_raw20_range(input$sel_range, station_ids)
        if (!is.null(df) && nrow(df) > 0) {
          df <- df[!is.na(df$StationId) & df$StationId %in% station_ids, , drop = FALSE]
        }
        df
      }, "raw20", station_ids)
    } else if (input$view_type == "hourly") {
      safe_view_read({
        df <- read_hourly_range(input$sel_range, station_ids)
        if (!is.null(df) && nrow(df) > 0) {
          df <- df[!is.na(df$StationId) & df$StationId %in% station_ids, , drop = FALSE]
        }
        df
      }, "hourly", station_ids)
    } else {
      safe_view_read({
        df <- read_daily_range(input$sel_range, station_ids)
        if (!is.null(df) && nrow(df) > 0) {
          df <- df[!is.na(df$StationId) & df$StationId %in% station_ids, , drop = FALSE]
        }
        df
      }, "daily", station_ids)
    }
  }, ignoreNULL = FALSE)

  output$data_info_ui <- renderUI({
    d <- loaded()
    if (is.null(d) || is.null(d$df)) return(NULL)
    if (!is.null(d$message) && nzchar(d$message)) {
      return(p(class = "help-mini", style = "color:#9a4b00;font-weight:600;", d$message))
    }
    rows <- nrow(d$df)
    station_count <- if ("StationId" %in% names(d$df)) length(unique(d$df$StationId)) else length(d$station_ids)
    plot_limit <- if (identical(d$type, "raw20")) 4 else 12
    plot_note <- if (station_count > plot_limit) {
      paste0(" На графике показываются ", plot_limit, " станций с максимальным значением.")
    } else {
      ""
    }
    p(
      class = "help-mini",
      paste0("Строк: ", rows, ". Станций: ", station_count, ".", plot_note)
    )
  })

  output$ikv_boxes <- renderUI({
    d <- loaded()
    if (is.null(d) || is.null(d$df) || nrow(d$df) == 0) return(NULL)
    df <- d$df

    if (identical(d$type, "raw20")) {
      metric <- value_or_default(input$plot_metric, "NO2")
      if (identical(metric, "IKV")) return(NULL)
      value_col <- paste0(metric, "_value")
      min_col <- paste0(metric, "_minimum")
      max_col <- paste0(metric, "_maximum")
      if (!all(c(value_col, min_col, max_col) %in% names(df))) return(NULL)

      min_vals <- finite_numeric(df[[min_col]])
      value_vals <- finite_numeric(df[[value_col]])
      max_vals <- finite_numeric(df[[max_col]])
      if (length(min_vals) == 0 && length(value_vals) == 0 && length(max_vals) == 0) return(NULL)

      min_value <- if (length(min_vals) > 0) min(min_vals) else NA_real_
      avg_value <- if (length(value_vals) > 0) mean(value_vals) else NA_real_
      max_value <- if (length(max_vals) > 0) max(max_vals) else NA_real_
      fluidRow(
        valueBox(format_poll_value(min_value), paste(metric, "Minimum"), icon = icon("arrow-down"), color = "green", width = 4),
        valueBox(format_poll_value(avg_value), paste(metric, "Value среднее"), icon = icon("chart-line"), color = "yellow", width = 4),
        valueBox(format_poll_value(max_value), paste(metric, "Maximum"), icon = icon("arrow-up"), color = "red", width = 4)
      )
    } else if (d$type == "hourly" && "ikv_total" %in% names(df)) {
      vals <- df$ikv_total[!is.na(df$ikv_total)]
      if (length(vals) == 0) return(NULL)
      mx <- max(vals)
      avg <- round(mean(vals), 1)
      lbl <- ikv_label(mx)
      fluidRow(
        valueBox(round(mx, 1), "ИКВ максимум", icon = icon("exclamation-triangle"), color = "red", width = 4),
        valueBox(avg, "ИКВ среднее", icon = icon("chart-bar"), color = "yellow", width = 4),
        valueBox(lbl, "Категория", icon = icon("tag"), color = "blue", width = 4)
      )
    } else if ("ikv_max" %in% names(df)) {
      vals <- df$ikv_max[!is.na(df$ikv_max)]
      if (length(vals) == 0) return(NULL)
      mx <- max(vals)
      avg <- round(mean(vals), 1)
      lbl <- ikv_label(mx)
      fluidRow(
        valueBox(round(mx, 1), "ИКВ максимум", icon = icon("exclamation-triangle"), color = "red", width = 4),
        valueBox(avg, "ИКВ среднее", icon = icon("chart-bar"), color = "yellow", width = 4),
        valueBox(lbl, "Категория", icon = icon("tag"), color = "blue", width = 4)
      )
    }
  })

  output$conc_plot <- renderPlotly({
    d <- loaded()
    if (!is.null(d$message) && nzchar(d$message)) {
      return(plotly_message(d$message))
    }
    if (is.null(d) || is.null(d$df) || nrow(d$df) == 0) {
      return(plotly_message("Нет данных"))
    }
    df <- d$df

    metric <- value_or_default(input$plot_metric, "NO2")
    if (identical(d$type, "raw20")) {
      plot_raw20_timeseries(df, metric)
    } else {
      plot_metric_timeseries(df, d$type, metric)
    }
  })

  output$station_table <- renderDT({
    d <- loaded()
    if (!is.null(d$message) && nzchar(d$message)) {
      return(render_eco_table(data.frame(Сообщение = d$message), page_length = 10))
    }
    if (is.null(d) || is.null(d$df) || nrow(d$df) == 0) {
      return(render_eco_table(data.frame(Сообщение = "Нет данных"), page_length = 10))
    }
    df <- d$df

    if (d$type == "raw20") {
      metric <- value_or_default(input$plot_metric, "NO2")
      base_cols <- c("dt_20min", "StationId", "city", "PNZ", "adress")
      raw_cols <- if (identical(metric, "IKV")) {
        as.vector(unlist(lapply(poll_display_cols, function(pc) {
          c(paste0(pc, "_value"), paste0(pc, "_minimum"), paste0(pc, "_maximum"))
        })))
      } else {
        c(paste0(metric, "_value"), paste0(metric, "_minimum"), paste0(metric, "_maximum"))
      }
      show <- intersect(c(base_cols, raw_cols), names(df))
      sort_col <- if (all(c("StationId", "time_ts") %in% names(df))) {
        order(df$StationId, df$time_ts)
      } else if ("dt_20min" %in% names(df)) {
        order(df$dt_20min)
      } else {
        seq_len(nrow(df))
      }
    } else if (d$type == "hourly") {
      show <- intersect(c("dt_hour", "StationId", "city", "PNZ", "adress",
                          "ikv_total", "ikv_label", "ikv_dominant",
                          poll_display_cols), names(df))
      sort_col <- if (all(c("StationId", "hour_ts") %in% names(df))) {
        order(df$StationId, df$hour_ts)
      } else if ("hour_ts" %in% names(df)) {
        order(df$hour_ts)
      } else {
        seq_len(nrow(df))
      }
    } else {
      avg_cols <- grep("_avg$", names(df), value = TRUE)
      show <- intersect(c("date_str", "StationId", "city", "PNZ", "adress",
                          "hours_count", "ikv_total", "ikv_label",
                          "ikv_dominant", avg_cols), names(df))
      sort_col <- if (all(c("StationId", "date_str") %in% names(df))) {
        order(df$StationId, df$date_str)
      } else if ("date_str" %in% names(df)) {
        order(df$date_str)
      } else {
        seq_len(nrow(df))
      }
    }

    table_df <- format_table_df(df[sort_col, show, drop = FALSE], show)
    render_eco_table(table_df, page_length = 25)
  })

  ov_data <- eventReactive(input$btn_ov, {
    df <- read_hourly(input$ov_date)
    if (is.null(df) || nrow(df) == 0) return(NULL)

    hr_num <- as.integer(substr(input$ov_hour, 1, 2))
    if ("dt_hour" %in% names(df)) {
      df_hr <- suppressWarnings(as.integer(substr(df$dt_hour, 12, 13)))
      df <- df[!is.na(df_hr) & df_hr == hr_num, , drop = FALSE]
    }
    if (nrow(df) == 0) return(NULL)

    if (nrow(stations_df) > 0) {
      ref_cols <- intersect(c("StationId", "city", "PNZ", "adress"), names(stations_df))
      df <- merge(df, stations_df[, ref_cols, drop = FALSE], by = "StationId", all.x = TRUE)
    }

    city_value <- value_or_default(input$ov_city, default_city())
    if (!identical(city_value, "ALL") && "city" %in% names(df)) {
      df <- df[df$city == city_value, , drop = FALSE]
    }
    df
  }, ignoreNULL = FALSE)

  output$ov_table <- renderDT({
    df <- ov_data()
    if (is.null(df) || nrow(df) == 0) {
      return(render_eco_table(data.frame(Сообщение = "Нет данных за выбранный час"), page_length = 10))
    }

    show <- intersect(c("StationId", "city", "PNZ", "adress", poll_display_cols,
                        "ikv_total", "ikv_label", "ikv_dominant"), names(df))
    df_show <- df[, show, drop = FALSE]
    ord <- order(ifelse(is.na(df_show$ikv_total), -Inf, df_show$ikv_total), decreasing = TRUE)

    table_df <- format_table_df(df_show[ord, , drop = FALSE], show)
    render_eco_table(table_df, page_length = 25)
  })

  output$status_cards <- renderUI({
    status_refresh()

    raw <- latest_data_file_info("^raw_20min[.]xlsx$")
    hourly <- latest_data_file_info("^hourly[.]xlsx$")
    last_done <- last_fetch_done_time()
    done_time <- suppressWarnings(as.POSIXct(last_done, tz = "Asia/Qyzylorda"))
    done_age <- if (is.na(done_time)) Inf else as.numeric(difftime(Sys.time(), done_time, units = "mins"))
    done_color <- if (is.infinite(done_age)) "red" else if (done_age > 45) "yellow" else "green"

    jobs <- read_export_jobs(200)
    queued <- if (is.null(jobs) || nrow(jobs) == 0 || !"status" %in% names(jobs)) 0 else sum(as.character(jobs$status) %in% c("queued", "running"), na.rm = TRUE)
    failed <- if (is.null(jobs) || nrow(jobs) == 0 || !"status" %in% names(jobs)) 0 else sum(as.character(jobs$status) == "error", na.rm = TRUE)
    queue_color <- if (failed > 0) "red" else if (queued > 0) "yellow" else "green"
    disk <- disk_status()

    fluidRow(
      valueBox(
        value = if (nzchar(raw$date)) raw$date else "нет",
        subtitle = paste0("20-минутные данные", if (nzchar(raw$rows)) paste0(" · ", raw$rows, " строк") else ""),
        icon = icon("stream"), color = "aqua", width = 3
      ),
      valueBox(
        value = if (nzchar(hourly$date)) hourly$date else "нет",
        subtitle = paste0("Почасовые данные", if (nzchar(hourly$rows)) paste0(" · ", hourly$rows, " строк") else ""),
        icon = icon("clock"), color = "blue", width = 3
      ),
      valueBox(
        value = if (nzchar(last_done)) substr(last_done, 12, 16) else "нет",
        subtitle = if (nzchar(last_done)) paste0("Последняя обработка · ", substr(last_done, 1, 10)) else "Последняя обработка",
        icon = icon("sync"), color = done_color, width = 3
      ),
      valueBox(
        value = if (nzchar(disk$avail)) disk$avail else "нет",
        subtitle = paste0("Свободно на диске", if (nzchar(disk$pct)) paste0(" · занято ", disk$pct) else ""),
        icon = icon("hdd"), color = disk$color, width = 3
      ),
      valueBox(
        value = queued,
        subtitle = paste0("Задач в очереди/работе", if (failed > 0) paste0(" · ошибок ", failed) else ""),
        icon = icon("tasks"), color = queue_color, width = 3
      )
    )
  })

  output$status_data_table <- renderDT({
    status_refresh()
    df <- year_coverage_df()
    if (is.null(df) || nrow(df) == 0) {
      return(render_eco_table(data.frame(Сообщение = "Файлы данных пока не найдены."), page_length = 10))
    }
    datatable(
      df,
      class = "compact stripe hover row-border",
      rownames = FALSE,
      options = list(
        pageLength = 10,
        order = list(list(0, "desc")),
        scrollX = TRUE,
        dom = "tip",
        language = dt_language
      )
    )
  })

  output$status_queue_table <- renderDT({
    status_refresh()
    df <- queue_status_df()
    datatable(
      df,
      class = "compact stripe hover row-border",
      rownames = FALSE,
      options = list(
        pageLength = 8,
        order = if ("Создано" %in% names(df)) list(list(0, "desc")) else list(),
        scrollX = TRUE,
        dom = "tip",
        language = dt_language
      )
    )
  })

  output$status_fetch_log <- renderText({
    status_refresh()
    fetch_log_tail(90)
  })

  build_dl_df <- function(type) {
    req(input$dl_range)
    dates <- seq(as.Date(input$dl_range[1]), as.Date(input$dl_range[2]), by = "day")
    station_ids <- station_ids_from_input(input$dl_station, input$dl_city)

    if (type == "hourly") {
      parts <- list(read_hourly_range(input$dl_range, station_ids))
    } else if (type == "daily") {
      parts <- list(read_daily_range(input$dl_range, station_ids))
    } else if (type == "monthly") {
      months <- unique(format(dates, "%Y-%m"))
      parts <- lapply(months, function(ym) {
        read_monthly_summary(substr(ym, 1, 4), substr(ym, 6, 7))
      })
    } else {
      years <- unique(format(dates, "%Y"))
      parts <- lapply(years, read_yearly_summary)
    }

    df <- bind_rows_fill(parts)
    if (nrow(df) == 0) return(df)

    if (type == "daily" && "date_str" %in% names(df)) {
      df <- filter_date_str_range(df, dates)
    }

    df <- filter_download_df(df, input$dl_station, input$dl_city)
    if (type == "daily") df <- simplify_daily_summary(df)
    df
  }

  build_hourly_zip <- function(file) {
    req(input$dl_range)
    dates <- seq(as.Date(input$dl_range[1]), as.Date(input$dl_range[2]), by = "day")
    months <- unique(format(dates, "%Y-%m"))
    cache_key <- download_export_cache_key(input$dl_station, input$dl_city)
    tmp_dir <- tempfile("eco_hourly_")
    dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)
    on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE), add = TRUE)

    out_files <- character(0)
    for (ym in months) {
      year_val <- substr(ym, 1, 4)
      month_val <- substr(ym, 6, 7)
      month_dates <- dates[format(dates, "%Y-%m") == ym]
      out_path <- file.path(tmp_dir, paste0("eco_hourly_", ym, ".xlsx"))
      cache_path <- month_export_cache_path("hourly_ru", ym, cache_key)

      if (is_full_month_dates(month_dates, ym) && !is.na(cache_path) && file.exists(cache_path)) {
        file.copy(cache_path, out_path, overwrite = TRUE)
        out_files <- c(out_files, out_path)
        next
      }

      df <- read_hourly_month(year_val, month_val)
      if (is.null(df) || nrow(df) == 0) next

      df <- filter_date_str_range(df, month_dates)
      df <- filter_download_df(df, input$dl_station, input$dl_city)
      if (nrow(df) == 0) next

      if (is_full_month_dates(month_dates, ym) && !is.na(cache_path)) {
        dir.create(dirname(cache_path), recursive = TRUE, showWarnings = FALSE)
        write_export_xlsx(df, cache_path, "hourly", paste0("Почасовые данные за ", ym))
        file.copy(cache_path, out_path, overwrite = TRUE)
      } else {
        write_export_xlsx(df, out_path, "hourly", paste0("Почасовые данные за ", ym))
      }
      out_files <- c(out_files, out_path)
      rm(df)
      gc(FALSE)
    }

    if (length(out_files) == 0) {
      out_path <- file.path(tmp_dir, "eco_hourly_no_data.xlsx")
      write_export_xlsx(data.frame(), out_path, "hourly")
      out_files <- out_path
    }

    zip_output_files(file, out_files)
  }

  build_raw20_zip <- function(file) {
    req(input$dl_range)
    dates <- seq(as.Date(input$dl_range[1]), as.Date(input$dl_range[2]), by = "day")
    months <- unique(format(dates, "%Y-%m"))
    cache_key <- download_export_cache_key(input$dl_station, input$dl_city)
    tmp_dir <- tempfile("eco_20min_")
    dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)
    on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE), add = TRUE)

    out_files <- character(0)
    for (ym in months) {
      year_val <- substr(ym, 1, 4)
      month_val <- substr(ym, 6, 7)
      month_dates <- dates[format(dates, "%Y-%m") == ym]
      out_path <- file.path(tmp_dir, paste0("eco_20min_", ym, ".xlsx"))
      cache_path <- month_export_cache_path("raw20_ru", ym, cache_key)

      if (is_full_month_dates(month_dates, ym) && !is.na(cache_path) && file.exists(cache_path)) {
        file.copy(cache_path, out_path, overwrite = TRUE)
        out_files <- c(out_files, out_path)
        next
      }

      df <- read_raw20_month(year_val, month_val)
      if (is.null(df) || nrow(df) == 0) {
        df <- bind_rows_fill(lapply(month_dates, read_raw20))
      }
      if (is.null(df) || nrow(df) == 0) next

      df <- filter_date_str_range(df, month_dates)
      df <- filter_download_df(df, input$dl_station, input$dl_city)
      if (nrow(df) == 0) next

      if (is_full_month_dates(month_dates, ym) && !is.na(cache_path)) {
        dir.create(dirname(cache_path), recursive = TRUE, showWarnings = FALSE)
        write_export_xlsx(df, cache_path, "raw20", paste0("20-минутные данные за ", ym))
        file.copy(cache_path, out_path, overwrite = TRUE)
      } else {
        write_export_xlsx(df, out_path, "raw20", paste0("20-минутные данные за ", ym))
      }
      out_files <- c(out_files, out_path)
      rm(df)
      gc(FALSE)
    }

    if (length(out_files) == 0) {
      out_path <- file.path(tmp_dir, "eco_20min_no_data.xlsx")
      write_export_xlsx(data.frame(), out_path, "raw20")
      out_files <- out_path
    }

    zip_output_files(file, out_files)
  }

  build_period_report_file <- function(file) {
    req(input$dl_range)
    start_date <- as.character(as.Date(input$dl_range[1]))
    end_date <- as.character(as.Date(input$dl_range[2]))
    station_ids <- station_ids_from_input(input$dl_station, input$dl_city)

    args <- c(
      file.path(BASE_DIR, "processing", "fetch.R"),
      "--period-report",
      "--from", start_date,
      "--to", end_date,
      "--out", file
    )
    if (length(station_ids) > 0) {
      args <- c(args, "--station-ids", paste(station_ids, collapse = ","))
    }

    result <- system2("Rscript", args = args, stdout = TRUE, stderr = TRUE)
    status <- attr(result, "status")
    if (is.null(status)) status <- 0L
    if (!identical(as.integer(status), 0L) || !file.exists(file)) {
      msg <- paste(c("Не удалось сформировать отчет за период.", result), collapse = "\n")
      write.xlsx(data.frame(Сообщение = msg), file, overwrite = TRUE)
    }
  }

  build_annual_report_file <- function(file) {
    req(input$dl_year)
    year_val <- as.character(input$dl_year)
    start_date <- paste0(year_val, "-01-01")
    end_date <- paste0(year_val, "-12-31")
    if (as.integer(year_val) == as.integer(format(Sys.Date(), "%Y"))) {
      end_date <- as.character(Sys.Date())
    }

    station_ids <- station_ids_from_input(input$dl_station, input$dl_city)
    cache_key <- download_export_cache_key(input$dl_station, input$dl_city)
    cache_period <- if (as.integer(year_val) == as.integer(format(Sys.Date(), "%Y"))) {
      paste0(year_val, "_to_", end_date)
    } else {
      year_val
    }
    cache_path <- if (is.na(cache_key) || !nzchar(cache_key)) {
      NA_character_
    } else {
      file.path(DATA_DIR, year_val, "exports", paste0("annual_report_", cache_period, "_", cache_key, ".xlsx"))
    }
    if (!is.na(cache_path) && file.exists(cache_path)) {
      file.copy(cache_path, file, overwrite = TRUE)
      return(invisible(TRUE))
    }

    args <- c(
      file.path(BASE_DIR, "processing", "fetch.R"),
      "--period-report",
      "--from", start_date,
      "--to", end_date,
      "--out", file
    )
    if (length(station_ids) > 0) {
      args <- c(args, "--station-ids", paste(station_ids, collapse = ","))
    }

    if (!is.na(cache_path)) dir.create(dirname(cache_path), recursive = TRUE, showWarnings = FALSE)
    result <- system2("Rscript", args = args, stdout = TRUE, stderr = TRUE)
    status <- attr(result, "status")
    if (is.null(status)) status <- 0L
    if (identical(as.integer(status), 0L) && file.exists(file)) {
      if (!is.na(cache_path)) file.copy(file, cache_path, overwrite = TRUE)
    } else {
      msg <- paste(c("Не удалось сформировать годовой отчет.", result), collapse = "\n")
      write.xlsx(data.frame(Сообщение = msg), file, overwrite = TRUE)
    }
  }

  output$export_jobs_table <- renderDT({
    jobs_refresh()

    jobs <- read_export_jobs(100)
    if (is.null(jobs) || nrow(jobs) == 0) {
      return(datatable(
        data.frame(Сообщение = "Пока нет фоновых выгрузок."),
        class = "compact stripe hover row-border",
        rownames = FALSE,
        options = list(dom = "t", language = dt_language)
      ))
    }

    required <- c("job_id", "type", "label", "status", "progress", "created_at", "message", "file", "filename", "params")
    for (cc in setdiff(required, names(jobs))) jobs[[cc]] <- ""
    for (cc in required) jobs[[cc]] <- as.character(jobs[[cc]])
    jobs$params <- format_job_params(jobs$params)

    status_label <- c(
      queued = "В очереди",
      running = "В работе",
      done = "Готово",
      error = "Ошибка"
    )
    status_class <- c(
      queued = "job-queued",
      running = "job-running",
      done = "job-done",
      error = "job-error"
    )
    raw_status <- as.character(jobs$status)
    shown_status <- ifelse(raw_status %in% names(status_label), status_label[raw_status], raw_status)
    shown_class <- ifelse(raw_status %in% names(status_class), status_class[raw_status], "job-queued")

    progress <- suppressWarnings(as.numeric(jobs$progress))
    progress[!is.finite(progress)] <- 0
    progress <- pmax(0, pmin(100, round(progress)))

    job_files <- jobs$file
    job_files[is.na(job_files)] <- ""
    job_names <- jobs$filename
    job_names[is.na(job_names)] <- ""
    file_exists <- nzchar(job_files) & file.exists(job_files)
    public_files <- mapply(export_job_public_path, jobs$job_id, job_names, USE.NAMES = FALSE)
    public_exists <- nzchar(job_names) & file.exists(public_files)
    needs_publish <- raw_status == "done" & file_exists & !public_exists
    if (any(needs_publish)) {
      public_exists[needs_publish] <- mapply(
        publish_export_job_file,
        jobs$job_id[needs_publish],
        job_files[needs_publish],
        job_names[needs_publish],
        USE.NAMES = FALSE
      )
    }
    download_html <- ifelse(
      raw_status == "done" & file_exists & public_exists & nzchar(job_names),
      sprintf(
        "<a class='btn btn-xs btn-primary' href='%s' target='_blank'><i class='fa fa-download'></i> Скачать</a>",
        export_job_download_url(jobs$job_id, job_names)
      ),
      ""
    )

    df <- data.frame(
      `Создано` = jobs$created_at,
      `Тип` = htmltools::htmlEscape(jobs$label),
      `Статус` = sprintf("<span class='job-status %s'>%s</span>", shown_class, shown_status),
      `Готово` = paste0(progress, "%"),
      `Параметры` = htmltools::htmlEscape(jobs$params),
      `Сообщение` = htmltools::htmlEscape(short_text(jobs$message, 110)),
      `Файл` = download_html,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )

    datatable(
      df,
      escape = FALSE,
      class = "compact stripe hover row-border",
      rownames = FALSE,
      options = list(
        pageLength = 10,
        order = list(list(0, "desc")),
        scrollX = TRUE,
        dom = "<'row'<'col-sm-6'l><'col-sm-6'f>>tip",
        language = dt_language,
        columnDefs = list(
          list(width = "150px", targets = 0),
          list(width = "190px", targets = 1),
          list(width = "110px", targets = 2),
          list(width = "75px", targets = 3),
          list(width = "240px", targets = 4),
          list(width = "320px", targets = 5),
          list(width = "120px", targets = 6)
        )
      )
    )
  })

  output$dl_hourly <- downloadHandler(
    filename = function() paste0("eco_hourly_", input$dl_range[1], "_", input$dl_range[2], ".zip"),
    content = function(file) build_hourly_zip(file)
  )

  output$dl_daily <- downloadHandler(
    filename = function() paste0("eco_daily_", Sys.Date(), ".xlsx"),
    content = function(file) write_export_xlsx(build_dl_df("daily"), file, "daily", paste0("Дневная сводка ", input$dl_range[1], " - ", input$dl_range[2]))
  )

  output$dl_raw20 <- downloadHandler(
    filename = function() paste0("eco_20min_", input$dl_range[1], "_", input$dl_range[2], ".zip"),
    content = function(file) build_raw20_zip(file)
  )

  output$dl_yearly <- downloadHandler(
    filename = function() paste0("eco_period_report_", input$dl_range[1], "_", input$dl_range[2], ".xlsx"),
    content = function(file) build_period_report_file(file)
  )

  output$dl_annual <- downloadHandler(
    filename = function() paste0("eco_year_report_", input$dl_year, ".xlsx"),
    content = function(file) build_annual_report_file(file)
  )
}
