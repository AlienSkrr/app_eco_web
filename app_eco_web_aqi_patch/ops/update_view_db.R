#!/usr/bin/env Rscript

source(file.path(Sys.getenv("APP_ECO_WEB_DIR", unset = "/home/vc/app_eco_web"), "ops", "view_db_common.R"))

args <- commandArgs(trailingOnly = TRUE)

arg_value <- function(flag, default = NA_character_) {
  prefixed <- paste0(flag, "=")
  idx <- grep(paste0("^", prefixed), args)
  if (length(idx) > 0) return(sub(paste0("^", prefixed), "", args[idx[1]]))

  idx <- which(args == flag)
  if (length(idx) > 0 && idx[1] < length(args)) return(args[idx[1] + 1])
  default
}

from_arg <- arg_value("--from")
to_arg <- arg_value("--to", from_arg)

if (is.na(from_arg) || !nzchar(from_arg) || is.na(to_arg) || !nzchar(to_arg)) {
  cat("update_view_db requires --from and --to\n")
  quit(status = 1)
}

from_date <- as.Date(from_arg)
to_date <- as.Date(to_arg)
if (is.na(from_date) || is.na(to_date) || from_date > to_date) {
  cat("Invalid date range:", from_arg, to_arg, "\n")
  quit(status = 1)
}

if (!file.exists(VIEW_DB)) {
  cat("View DB does not exist, skip update:", VIEW_DB, "\n")
  quit(status = 0)
}

months <- unique(format(seq(from_date, to_date, by = "day"), "%Y-%m"))
dates <- seq(from_date, to_date, by = "day")

cat(format(Sys.time(), "[%Y-%m-%d %H:%M:%S]"), "update_view_db start ", from_date, " ", to_date, "\n", sep = "")

con <- connect_view_db(VIEW_DB, read_only = FALSE)

replace_table <- function(table) {
  sql <- paste0(
    "DELETE FROM ", table,
    " WHERE date_str >= '", format(from_date, "%Y-%m-%d"),
    "' AND date_str <= '", format(to_date, "%Y-%m-%d"), "'"
  )
  deleted <- DBI::dbExecute(con, sql)
  inserted <- 0L

  df <- read_table_dates(table, dates)
  if (nrow(df) > 0) {
    DBI::dbWriteTable(con, table, df, append = TRUE)
    inserted <- nrow(df)
  }
  rm(df)
  gc(FALSE)

  cat(table, "deleted", deleted, "inserted", inserted, "\n")
}

table_stats <- lapply(c("raw20", "hourly", "daily"), function(table) {
  replace_table(table)
})

meta <- tryCatch(DBI::dbReadTable(con, "meta"), error = function(e) data.frame(key = character(), value = character()))
new_meta <- data.frame(
  key = c("last_update_at", "last_update_from", "last_update_to"),
  value = c(
    format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    format(from_date, "%Y-%m-%d"),
    format(to_date, "%Y-%m-%d")
  ),
  stringsAsFactors = FALSE
)
meta <- meta[!meta$key %in% new_meta$key, , drop = FALSE]
meta <- rbind(meta, new_meta)
DBI::dbWriteTable(con, "meta", meta, overwrite = TRUE)
print(new_meta)

disconnect_view_db(con)

cat(format(Sys.time(), "[%Y-%m-%d %H:%M:%S]"), "update_view_db done\n", sep = "")
