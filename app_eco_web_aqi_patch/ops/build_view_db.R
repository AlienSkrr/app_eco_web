#!/usr/bin/env Rscript

source(file.path(Sys.getenv("APP_ECO_WEB_DIR", unset = "/home/vc/app_eco_web"), "ops", "view_db_common.R"))

dir.create(CACHE_DIR, recursive = TRUE, showWarnings = FALSE)

tmp_db <- file.path(CACHE_DIR, "view_build.duckdb")
tmp_wal <- paste0(tmp_db, ".wal")
final_wal <- paste0(VIEW_DB, ".wal")
backup_db <- file.path(CACHE_DIR, paste0("view_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".bak.duckdb"))

unlink(c(tmp_db, tmp_wal), force = TRUE)

cat(format(Sys.time(), "[%Y-%m-%d %H:%M:%S]"), "build_view_db start\n", sep = "")

con <- connect_view_db(tmp_db, read_only = FALSE)
on.exit(disconnect_view_db(con), add = TRUE)

for (table in c("raw20", "hourly", "daily")) {
  DBI::dbWriteTable(con, table, table_schema(table), overwrite = TRUE)
}

months <- available_months()
if (length(months) == 0) {
  cat("No months found in", DATA_DIR, "\n")
  quit(status = 1)
}

load_table <- function(table) {
  cat("Loading", table, "months:", length(months), "\n")
  total <- 0L
  for (ym in months) {
    df <- read_table_month(table, ym)
    if (nrow(df) == 0) next
    DBI::dbWriteTable(con, table, df, append = TRUE)
    total <- total + nrow(df)
    cat(table, ym, "rows", nrow(df), "total", total, "\n")
    rm(df)
    gc(FALSE)
  }
  invisible(total)
}

load_table("raw20")
load_table("hourly")
load_table("daily")

create_view_indexes(con)
meta <- refresh_meta(con)
print(meta)

disconnect_view_db(con)

if (file.exists(VIEW_DB)) {
  file.copy(VIEW_DB, backup_db, overwrite = TRUE)
}
if (file.exists(final_wal)) unlink(final_wal, force = TRUE)
if (!file.rename(tmp_db, VIEW_DB)) {
  stop("Could not move built DB to ", VIEW_DB)
}

cat(format(Sys.time(), "[%Y-%m-%d %H:%M:%S]"), "build_view_db done:", VIEW_DB, "\n", sep = "")

