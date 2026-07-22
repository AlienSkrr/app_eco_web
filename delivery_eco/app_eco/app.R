max_mb <- suppressWarnings(as.numeric(Sys.getenv("ECO_MAX_UPLOAD_MB", "200")))
if (!is.na(max_mb) && max_mb > 0) {
  options(shiny.maxRequestSize = max_mb * 1024^2)
}

source("ui.R")
source("server.R")

app_ui_obj <- if (exists("app_ui", inherits = FALSE)) app_ui else ui
app_server_fn <- if (exists("app_server", inherits = FALSE)) app_server else server

shinyApp(ui = app_ui_obj, server = app_server_fn)