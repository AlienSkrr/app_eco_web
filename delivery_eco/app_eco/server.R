library(shiny)
library(DBI)

app_dir <- Sys.getenv("ECO_APP_DIR", "/srv/shiny-server/app_eco")
if (dir.exists(app_dir)) {
  setwd(app_dir)
}

source("eco_tab.R", local = TRUE)

app_server <- function(input, output, session, ...) {
  refresh_signal <- reactiveVal(0L)
  ecoTabServer("eco", refresh_signal = refresh_signal)

  admin_user <- Sys.getenv("ECO_ADMIN_USER", "")
  admin_pass <- Sys.getenv("ECO_ADMIN_PASS", "")
  admin_debug <- tolower(Sys.getenv("ECO_ADMIN_DEBUG", "")) %in% c("1", "true", "yes")

  default_script <- "/opt/eco_import/db_eco.py"
  import_script <- Sys.getenv("ECO_IMPORT_SCRIPT", default_script)
  default_python <- if (file.exists("/opt/eco_import/.venv/bin/python")) {
    "/opt/eco_import/.venv/bin/python"
  } else {
    "python3"
  }
  import_python <- Sys.getenv("ECO_IMPORT_PYTHON", default_python)
  import_dir <- Sys.getenv("ECO_IMPORT_DIR", file.path(getwd(), "imports"))

  rv <- reactiveValues(
    admin = FALSE,
    status = "",
    import_log = "",
    import_log_path = "",
    import_running = FALSE,
    import_pid = "",
    db_status = ""
  )

  output$admin_status <- renderText({
    rv$status
  })

  output$import_log <- renderText({
    rv$import_log
  })

  output$import_status <- renderText({
    if (!nzchar(rv$import_log_path)) {
      return("Импорт еще не запускался.")
    }
    paste("Лог:", rv$import_log_path)
  })

  output$db_status <- renderText({
    rv$db_status
  })

  output$admin_ui <- renderUI({
    if (!nzchar(admin_user) || !nzchar(admin_pass)) {
      return(tagList(
        p("Доступ администратора отключен. Задайте ECO_ADMIN_USER и ECO_ADMIN_PASS."),
        tags$hr(),
        p("Загрузка недоступна.")
      ))
    }

    if (!isTRUE(rv$admin)) {
      return(tagList(
        textInput("admin_user", "Логин"),
        passwordInput("admin_pass", "Пароль"),
        actionButton("admin_login", "Войти"),
        verbatimTextOutput("admin_status"),
        if (isTRUE(admin_debug)) verbatimTextOutput("admin_debug")
      ))
    }

    tagList(
      p("Загрузите Excel-файлы для импорта в базу."),
      fileInput("xls_files", "Файлы Excel", multiple = TRUE, accept = c(".xlsx", ".xls")),
      checkboxInput("import_force", "Перезаписать существующие (force)", FALSE),
      actionButton("run_import", "Импортировать"),
      actionButton("refresh_import", "Обновить лог"),
      actionButton("check_db", "Проверить БД"),
      actionButton("admin_logout", "Выйти"),
      verbatimTextOutput("import_status"),
      verbatimTextOutput("import_log"),
      tags$hr(),
      verbatimTextOutput("db_status")
    )
  })

  normalize_cred <- function(x) {
    x <- if (is.null(x)) "" else trimws(as.character(x))
    x <- tolower(x)
    # normalize look-alike Cyrillic -> Latin
    map_from <- c("а","е","о","р","с","х","у","к","м","т","в","н")
    map_to   <- c("a","e","o","p","c","x","y","k","m","t","b","h")
    for (i in seq_along(map_from)) {
      x <- gsub(map_from[i], map_to[i], x, fixed = TRUE)
    }
    x
  }

  output$admin_debug <- renderText({
    if (!isTRUE(admin_debug)) {
      return("")
    }
    user_in <- if (is.null(input$admin_user)) "" else trimws(input$admin_user)
    pass_in <- if (is.null(input$admin_pass)) "" else trimws(input$admin_pass)
    user_ok <- identical(user_in, admin_user) || identical(normalize_cred(user_in), normalize_cred(admin_user))
    pass_ok <- identical(pass_in, admin_pass) || identical(normalize_cred(pass_in), normalize_cred(admin_pass))
    paste0(
      "ENV_USER=[", admin_user, "] ENV_PASS_LEN=", nchar(admin_pass),
      "\nIN_USER=[", user_in, "] IN_PASS_LEN=", nchar(pass_in),
      "\nUSER_OK=", user_ok, " PASS_OK=", pass_ok
    )
  })

  observeEvent(input$admin_login, {
    user_in <- if (is.null(input$admin_user)) "" else trimws(input$admin_user)
    pass_in <- if (is.null(input$admin_pass)) "" else trimws(input$admin_pass)
    user_ok <- identical(user_in, admin_user) || identical(normalize_cred(user_in), normalize_cred(admin_user))
    pass_ok <- identical(pass_in, admin_pass) || identical(normalize_cred(pass_in), normalize_cred(admin_pass))
    if (isTRUE(user_ok) && isTRUE(pass_ok)) {
      rv$admin <- TRUE
      rv$status <- "Успешный вход."
    } else {
      rv$admin <- FALSE
      rv$status <- "Неверный логин или пароль."
    }
  })

  observeEvent(input$admin_logout, {
    rv$admin <- FALSE
    rv$status <- "Вы вышли."
  })

  build_db_url <- function() {
    env_url <- Sys.getenv("ECO_DB_URL", "")
    if (nzchar(env_url)) {
      return(env_url)
    }

    host <- Sys.getenv("ECO_DB_HOST", "localhost")
    port <- Sys.getenv("ECO_DB_PORT", "5432")
    name <- Sys.getenv("ECO_DB_NAME", "eco")
    user <- Sys.getenv("ECO_DB_USER", "postgres")
    pass <- Sys.getenv("ECO_DB_PASS", "")

    if (!nzchar(pass)) {
      return("")
    }

    pass_enc <- utils::URLencode(pass, reserved = TRUE)
    sprintf(
      "postgresql+psycopg2://%s:%s@%s:%s/%s",
      user,
      pass_enc,
      host,
      port,
      name
    )
  }

  get_db_summary <- function() {
    if (!requireNamespace("RPostgres", quietly = TRUE)) {
      return("Пакет RPostgres не установлен на сервере.")
    }

    con <- tryCatch(
      dbConnect(
        RPostgres::Postgres(),
        host = Sys.getenv("ECO_DB_HOST", "localhost"),
        port = as.integer(Sys.getenv("ECO_DB_PORT", "5432")),
        dbname = Sys.getenv("ECO_DB_NAME", "eco"),
        user = Sys.getenv("ECO_DB_USER", "postgres"),
        password = Sys.getenv("ECO_DB_PASS", ""),
        sslmode = Sys.getenv("ECO_DB_SSLMODE", "prefer")
      ),
      error = function(e) NULL
    )

    if (is.null(con)) {
      return("Ошибка подключения к БД.")
    }

    on.exit(try(dbDisconnect(con), silent = TRUE))

    res <- tryCatch(
      dbGetQuery(con, "select count(*) as rows, min(ts) as min_ts, max(ts) as max_ts from measurements"),
      error = function(e) NULL
    )

    if (is.null(res) || nrow(res) == 0) {
      return("Не удалось получить статистику БД.")
    }

    paste0(
      "Строк: ", res$rows[1], "\n",
      "Мин. дата: ", res$min_ts[1], "\n",
      "Макс. дата: ", res$max_ts[1]
    )
  }

  read_log_tail <- function(path, n = 200) {
    if (!nzchar(path) || !file.exists(path)) {
      return("Лог пока пуст.")
    }
    lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
    if (length(lines) > n) {
      lines <- tail(lines, n)
    }
    paste(lines, collapse = "\n")
  }

  observeEvent(input$run_import, {
    req(rv$admin)

    files <- input$xls_files
    if (is.null(files) || nrow(files) == 0) {
      rv$import_log <- "Файлы не выбраны."
      return()
    }

    script_path <- normalizePath(import_script, mustWork = FALSE)
    if (!nzchar(script_path) || !file.exists(script_path)) {
      rv$import_log <- paste0("Скрипт импорта не найден: ", script_path)
      return()
    }

    if (!dir.exists(import_dir)) {
      dir.create(import_dir, recursive = TRUE, showWarnings = FALSE)
    }

    saved <- character(0)
    for (i in seq_len(nrow(files))) {
      name <- basename(files$name[i])
      dest <- file.path(import_dir, name)
      ok <- file.copy(files$datapath[i], dest, overwrite = TRUE)
      if (ok) {
        saved <- c(saved, dest)
      } else {
        saved <- c(saved, paste0("ОШИБКА: ", name))
      }
    }

    db_url <- build_db_url()
    args <- c(script_path)
    if (nzchar(db_url)) {
      args <- c(args, "--db", db_url)
    }
    args <- c(args, "import", "--root", normalizePath(import_dir, mustWork = FALSE))
    if (isTRUE(input$import_force)) {
      args <- c(args, "--force")
    }

    log_name <- paste0("import_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".log")
    log_path <- file.path(import_dir, log_name)
    rv$import_log_path <- log_path

    res <- tryCatch(
      system2(import_python, args = args, stdout = log_path, stderr = log_path, wait = FALSE),
      error = function(e) e
    )

    if (inherits(res, "error")) {
      rv$import_log <- paste("ОШИБКА запуска:", res$message)
      rv$import_running <- FALSE
      rv$import_pid <- ""
    } else {
      rv$import_running <- TRUE
      rv$import_pid <- as.character(res)
      rv$status <- paste("Импорт запущен. PID:", res)
      rv$import_log <- paste(c("Сохраненные файлы:", saved), collapse = "\n")
    }

    refresh_signal(refresh_signal() + 1L)
  })

  observeEvent(input$refresh_import, {
    rv$import_log <- read_log_tail(rv$import_log_path, 200)
  })

  observeEvent(input$check_db, {
    rv$db_status <- get_db_summary()
  })

  observe({
    if (!isTRUE(rv$import_running)) return()
    invalidateLater(3000, session)
    rv$import_log <- read_log_tail(rv$import_log_path, 200)
    if (nzchar(rv$import_pid)) {
      ps_out <- tryCatch(
        system2("ps", args = c("-p", rv$import_pid, "-o", "pid="), stdout = TRUE, stderr = TRUE),
        error = function(e) ""
      )
      if (length(ps_out) == 0 || !nzchar(trimws(paste(ps_out, collapse = "")))) {
        rv$import_running <- FALSE
        rv$status <- "Импорт завершен."
      }
    }
  })
}

server <- app_server
