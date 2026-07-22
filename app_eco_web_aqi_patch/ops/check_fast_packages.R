pkgs <- c("duckdb", "DBI", "RSQLite", "arrow", "data.table", "fst", "openxlsx", "plotly")
cat(paste(pkgs, vapply(pkgs, requireNamespace, logical(1), quietly = TRUE), sep = ":"), sep = "\n")
