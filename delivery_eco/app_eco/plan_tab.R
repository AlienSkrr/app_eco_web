library(shiny)
library(DBI)
library(DT)

plan_css <- "
.plan-shell {
  font-family: 'Manrope', sans-serif;
  color: #1f2a33;
}

.plan-card {
  background: #ffffff;
  border-radius: 16px;
  padding: 16px 16px 12px 16px;
  box-shadow: 0 8px 24px rgba(20, 40, 60, 0.08);
  border: 1px solid #dbe3ea;
}

.plan-card h4 {
  margin-top: 0;
  font-weight: 700;
}

.plan-text {
  white-space: pre-wrap;
  font-size: 13px;
  line-height: 1.4;
  max-height: 680px;
  overflow: auto;
}

.plan-note {
  font-size: 12px;
  color: #6b7c8a;
  margin-top: 6px;
}

.plan-inline {
  font-size: 12px;
  color: #6b7c8a;
  margin-top: 6px;
}
"

plan_get_con <- function() {
  if (!requireNamespace("RPostgres", quietly = TRUE)) {
    stop("Пакет RPostgres не установлен.", call. = FALSE)
  }
  dbConnect(
    RPostgres::Postgres(),
    host     = Sys.getenv("ECO_DB_HOST", "localhost"),
    port     = as.integer(Sys.getenv("ECO_DB_PORT", "5432")),
    dbname   = Sys.getenv("ECO_DB_NAME", "eco"),
    user     = Sys.getenv("ECO_DB_USER", "postgres"),
    password = Sys.getenv("ECO_DB_PASS", ""),
    sslmode  = Sys.getenv("ECO_DB_SSLMODE", "prefer")
  )
}

planTabContents <- function(id) {
  ns <- NS(id)
  tagList(
    tags$head(
      tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
      tags$link(rel = "preconnect", href = "https://fonts.gstatic.com", crossorigin = "anonymous"),
      tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/css2?family=Manrope:wght@400;600;700&display=swap"),
      tags$style(HTML(plan_css))
    ),
    fluidRow(
      column(
        4,
        div(
          class = "plan-card plan-shell",
          h4("Планы"),
          selectInput(ns("year"), "Год", choices = character(0)),
          uiOutput(ns("region_ui")),
          selectInput(ns("section"), "Раздел", choices = c("1.1", "1.2", "1.3"), selected = "1.1"),
          uiOutput(ns("param_ui")),
          uiOutput(ns("pnz_ui")),
          div(class = "plan-note", "Показываются только разделы 1.1–1.3")
        )
      ),
      column(
        8,
        div(
          class = "plan-card plan-shell",
          tabsetPanel(
            id = ns("plan_tabs"),
            tabPanel("Текст плана", uiOutput(ns("plan_text"))),
            tabPanel("Таблица плана", DTOutput(ns("plan_table"))),
            tabPanel(
              "План vs факт",
              uiOutput(ns("compare_info")),
              DTOutput(ns("compare_table"))
            )
          )
        )
      )
    )
  )
}

planTabUI <- function(id, title = "Планы наблюдений") {
  tabPanel(
    title,
    planTabContents(id)
  )
}

planTabItemUI <- function(id, tab_name = "plans", title = "Планы наблюдений") {
  tabItem(
    tabName = tab_name,
    h2(title),
    planTabContents(id)
  )
}

planTabServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    plans_dir    <- Sys.getenv("ECO_PLANS_DIR", file.path(getwd(), "plans"))
    index_path   <- file.path(plans_dir, "index.csv")
    monthly_path <- file.path(plans_dir, "plan_monthly.csv")

    con <- tryCatch(plan_get_con(), error = function(e) NULL)
    onStop(function() try(dbDisconnect(con), silent = TRUE))

    plans_index   <- reactiveVal(NULL)
    plans_monthly <- reactiveVal(NULL)

    observe({
      if (file.exists(index_path)) {
        df <- tryCatch(
          read.csv(index_path, stringsAsFactors = FALSE, check.names = FALSE),
          error = function(e) NULL
        )
        plans_index(df)
      } else {
        plans_index(NULL)
      }

      if (file.exists(monthly_path)) {
        dfm <- tryCatch(
          read.csv(monthly_path, stringsAsFactors = FALSE, check.names = FALSE),
          error = function(e) NULL
        )
        plans_monthly(dfm)
      } else {
        plans_monthly(NULL)
      }
    })

    observe({
      df <- plans_index()
      if (is.null(df) || nrow(df) == 0) {
        updateSelectInput(session, "year", choices = character(0))
        return()
      }
      yrs <- sort(unique(df$year))
      updateSelectInput(session, "year", choices = yrs, selected = yrs[1])
    })

    output$region_ui <- renderUI({
      df <- plans_index()
      if (is.null(df) || nrow(df) == 0) {
        return(div("Планы не найдены. Проверьте папку plans."))
      }
      req(input$year)
      regions <- sort(unique(df$region[df$year == input$year]))
      selectInput(ns("region"), "Регион", choices = regions, selected = regions[1])
    })

    output$param_ui <- renderUI({
      df <- plans_monthly()
      if (is.null(df) || nrow(df) == 0) {
        return(div(class = "plan-note", "Таблицы плана не найдены."))
      }
      req(input$year, input$region, input$section)
      sub <- df[
        df$year == input$year &
          df$region == input$region &
          df$section == input$section,
        , drop = FALSE
      ]
      params <- sort(unique(sub$parameter))
      selectInput(ns("param"), "Параметр (опц.)", choices = c("(все)", params), selected = "(все)")
    })

    output$pnz_ui <- renderUI({
      df <- plans_monthly()
      if (is.null(df) || nrow(df) == 0) return(NULL)
      req(input$year, input$region, input$section)
      sub <- df[
        df$year == input$year &
          df$region == input$region &
          df$section == input$section,
        , drop = FALSE
      ]
      pnz_vals <- sort(unique(sub$pnz_list[!is.na(sub$pnz_list) & sub$pnz_list != ""]))
      if (length(pnz_vals) == 0) return(NULL)
      selectInput(ns("pnz"), "ПНЗ (опц.)", choices = c("(все)", pnz_vals), selected = "(все)")
    })

    output$plan_text <- renderUI({
      df <- plans_index()
      if (is.null(df) || nrow(df) == 0) return(div("Нет данных."))
      req(input$year, input$region, input$section)
      row <- df[
        df$year == input$year &
          df$region == input$region &
          df$section == input$section,
        , drop = FALSE
      ]
      if (nrow(row) == 0) return(div("Нет данных для выбранного раздела."))
      file_rel  <- row$file[1]
      file_path <- file.path(plans_dir, file_rel)
      if (!file.exists(file_path)) return(div(paste("Файл не найден:", file_rel)))
      txt <- tryCatch(
        readLines(file_path, warn = FALSE, encoding = "UTF-8"),
        error = function(e) character(0)
      )
      tags$pre(class = "plan-text", paste(txt, collapse = "\n"))
    })

    output$plan_table <- renderDT({
      df <- plans_monthly()
      req(df)
      req(input$year, input$region, input$section)
      sub <- df[
        df$year == input$year &
          df$region == input$region &
          df$section == input$section,
        , drop = FALSE
      ]
      if (!is.null(input$param) && input$param != "(все)") {
        sub <- sub[sub$parameter == input$param, , drop = FALSE]
      }
      if (!is.null(input$pnz) && input$pnz != "(все)") {
        sub <- sub[!is.na(sub$pnz_list) & sub$pnz_list == input$pnz, , drop = FALSE]
      }
      if (nrow(sub) == 0) return(datatable(data.frame()))
      datatable(sub, options = list(pageLength = 20, scrollX = TRUE))
    })

    output$compare_info <- renderUI({
      div(
        class = "plan-inline",
        "Сравнение строится по выбранному параметру и ПНЗ. Факт берется из БД по станциям с кодом ПНЗ и городом из плана."
      )
    })

    output$compare_table <- renderDT({
      df <- plans_monthly()
      req(df)
      req(input$year, input$region, input$section)

      sub <- df[
        df$year == input$year &
          df$region == input$region &
          df$section == input$section,
        , drop = FALSE
      ]
      if (!is.null(input$param) && input$param != "(все)") {
        sub <- sub[sub$parameter == input$param, , drop = FALSE]
      }
      if (!is.null(input$pnz) && input$pnz != "(все)") {
        sub <- sub[!is.na(sub$pnz_list) & sub$pnz_list == input$pnz, , drop = FALSE]
      }
      if (nrow(sub) == 0) return(datatable(data.frame()))

      month_cols   <- sprintf("m%02d", 1:12)
      plan_long    <- sub[rep(seq_len(nrow(sub)), each = 12), ]
      plan_long$month      <- rep(1:12, times = nrow(sub))
      plan_long$plan_count <- as.numeric(unlist(sub[month_cols]))
      plan_summary <- aggregate(plan_count ~ month, data = plan_long, sum)

      result <- data.frame(month = 1:12, plan = 0, fact = 0, stringsAsFactors = FALSE)
      result$plan <- plan_summary$plan_count[match(result$month, plan_summary$month)]
      result$plan[is.na(result$plan)] <- 0

      if (is.null(con)) {
        result$fact    <- NA_integer_
        result$percent <- NA_real_
        result$month   <- sprintf("%02d", result$month)
        return(datatable(result, options = list(pageLength = 12), rownames = FALSE))
      }

      year_num <- suppressWarnings(as.integer(input$year))
      if (is.na(year_num)) return(datatable(data.frame()))

      year_start <- DBI::dbQuoteLiteral(con, paste0(year_num, "-01-01"))
      year_end   <- DBI::dbQuoteLiteral(con, paste0(year_num + 1L, "-01-01"))

      sql <- paste0(
        "SELECT date_trunc('month', ts) AS month, count(*) AS fact_count ",
        "FROM measurements WHERE ts >= ", year_start, " AND ts < ", year_end
      )

      city_candidates <- unique(sub$city[!is.na(sub$city) & sub$city != ""])
      if (length(city_candidates) == 1) {
        city_like <- DBI::dbQuoteString(con, paste0("%", city_candidates[1], "%"))
        sql <- paste0(sql, " AND (city ILIKE ", city_like, " OR station ILIKE ", city_like, ")")
      }

      if (!is.null(input$pnz) && input$pnz != "(все)") {
        pnz_numbers <- unlist(strsplit(input$pnz, "[ ,]+"))
        pnz_numbers <- pnz_numbers[grepl("^\\d+$", trimws(pnz_numbers))]
        if (length(pnz_numbers) > 0) {
          pnz_codes <- paste(
            vapply(
              paste0("ПНЗ-", pnz_numbers),
              function(x) DBI::dbQuoteString(con, x),
              character(1)
            ),
            collapse = ", "
          )
          sql <- paste0(sql, " AND station_code IN (", pnz_codes, ")")
        }
      }

      if (!is.null(input$param) && input$param != "(все)") {
        param_text <- input$param
        m <- regexpr("\\(([A-Za-z0-9-]+)\\)", param_text)
        if (m > 0) {
          param_code <- gsub("[()]", "", regmatches(param_text, m))
          sql <- paste0(sql, " AND parameter ILIKE ", DBI::dbQuoteString(con, param_code))
        } else if (grepl("РМ-?2,5", param_text)) {
          sql <- paste0(sql, " AND parameter ILIKE ", DBI::dbQuoteString(con, "РМ-2,5"))
        } else if (grepl("РМ-?10", param_text)) {
          sql <- paste0(sql, " AND parameter ILIKE ", DBI::dbQuoteString(con, "РМ-10"))
        } else {
          sql <- paste0(
            sql, " AND parameter ILIKE ",
            DBI::dbQuoteString(con, paste0("%", param_text, "%"))
          )
        }
      }

      sql <- paste0(sql, " GROUP BY 1 ORDER BY 1")
      fact <- tryCatch(dbGetQuery(con, sql), error = function(e) data.frame())

      if (nrow(fact) > 0) {
        fact$month_num <- as.integer(format(as.Date(fact$month), "%m"))
        fact_summary   <- aggregate(fact_count ~ month_num, data = fact, sum)
      } else {
        fact_summary <- data.frame(month_num = integer(0), fact_count = integer(0))
      }

      result$fact <- fact_summary$fact_count[match(result$month, fact_summary$month_num)]
      result$fact[is.na(result$fact)] <- 0
      result$percent <- ifelse(result$plan > 0, round(result$fact / result$plan * 100, 1), NA)
      result$month   <- sprintf("%02d", result$month)

      datatable(result, options = list(pageLength = 12), rownames = FALSE)
    })
  })
}
