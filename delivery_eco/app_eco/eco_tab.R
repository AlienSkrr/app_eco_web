# Shiny module: Eco data tab for an existing app.
# Reads DB credentials from environment variables:
#   ECO_DB_HOST, ECO_DB_PORT, ECO_DB_NAME, ECO_DB_USER, ECO_DB_PASS
# Optional:
#   ECO_DB_SSLMODE (default: prefer)

library(shiny)
library(DBI)

eco_get_con <- function() {
  if (!requireNamespace("RPostgres", quietly = TRUE)) {
    stop("Пакет RPostgres не установлен.", call. = FALSE)
  }
  dbConnect(
    RPostgres::Postgres(),
    host = Sys.getenv("ECO_DB_HOST", "localhost"),
    port = as.integer(Sys.getenv("ECO_DB_PORT", "5432")),
    dbname = Sys.getenv("ECO_DB_NAME", "eco"),
    user = Sys.getenv("ECO_DB_USER", "postgres"),
    password = Sys.getenv("ECO_DB_PASS", ""),
    sslmode = Sys.getenv("ECO_DB_SSLMODE", "prefer")
  )
}

eco_css <- "
:root {
  --eco-bg: #eef4f7;
  --eco-card: #ffffff;
  --eco-card-soft: #f5faf9;
  --eco-text: #183042;
  --eco-muted: #6a7d8d;
  --eco-accent: #1f8a62;
  --eco-accent-dark: #166646;
  --eco-secondary: #1b6781;
  --eco-outline: #d7e3ea;
  --eco-outline-strong: #c7d6df;
  --eco-chip: #f3f7fa;
  --eco-shadow: 0 18px 42px rgba(19, 40, 59, 0.08);
}

.eco-page {
  color: var(--eco-text);
}

.eco-page-hero {
  margin-bottom: 20px;
  padding: 22px 24px;
  border-radius: 22px;
  border: 1px solid rgba(215, 227, 234, 0.95);
  background:
    radial-gradient(circle at top right, rgba(31, 138, 98, 0.16), transparent 24%),
    linear-gradient(135deg, #ffffff 0%, #f4fbf9 46%, #f4f9fc 100%);
  box-shadow: var(--eco-shadow);
}

.eco-page-kicker {
  display: inline-flex;
  align-items: center;
  gap: 8px;
  padding: 6px 12px;
  border-radius: 999px;
  background: #eff7f3;
  color: #1f6f52;
  font-size: 12px;
  font-weight: 700;
  letter-spacing: 0.04em;
  text-transform: uppercase;
}

.eco-page-hero h2 {
  margin: 14px 0 8px 0;
  font-size: 38px;
  font-weight: 800;
  line-height: 1.08;
}

.eco-page-hero p {
  max-width: 820px;
  margin: 0;
  color: var(--eco-muted);
  font-size: 15px;
  line-height: 1.6;
}

.eco-shell {
  color: var(--eco-text);
}

.eco-card {
  background: var(--eco-card);
  border-radius: 22px;
  padding: 22px;
  box-shadow: var(--eco-shadow);
  border: 1px solid var(--eco-outline);
}

.eco-card-head {
  margin-bottom: 18px;
}

.eco-card-head h4 {
  margin: 0 0 6px 0;
  font-size: 28px;
  font-weight: 800;
}

.eco-card-head p {
  margin: 0;
  color: var(--eco-muted);
  line-height: 1.55;
}

.eco-field-group {
  margin-bottom: 16px;
}

.eco-field-group:last-of-type {
  margin-bottom: 0;
}

.eco-year-grid {
  display: grid;
  grid-template-columns: 1fr;
  gap: 12px;
}

.eco-subtitle {
  margin-bottom: 8px;
  font-size: 12px;
  font-weight: 700;
  letter-spacing: 0.05em;
  text-transform: uppercase;
  color: var(--eco-secondary);
}

.eco-quick {
  display: flex;
  gap: 8px;
  flex-wrap: wrap;
}

.eco-chip {
  background: var(--eco-chip) !important;
  border: 1px solid var(--eco-outline) !important;
  color: var(--eco-text) !important;
  border-radius: 999px !important;
  padding: 9px 14px !important;
  font-size: 12px !important;
  font-weight: 700 !important;
  transition: all 0.18s ease;
}

.eco-chip:hover {
  border-color: #b8cad6 !important;
  background: #ffffff !important;
  transform: translateY(-1px);
}

.eco-note {
  font-size: 13px;
  color: var(--eco-muted);
  line-height: 1.55;
}

.eco-support {
  margin-top: 18px;
  padding: 14px 16px;
  border-radius: 16px;
  background: linear-gradient(135deg, #f5faf9 0%, #f7fbfd 100%);
  border: 1px solid var(--eco-outline);
}

.eco-clear {
  width: 100%;
  margin-top: 16px;
  border-radius: 14px !important;
  padding: 11px 14px !important;
  border: 1px solid var(--eco-outline-strong) !important;
  background: #f9fbfc !important;
  color: var(--eco-text) !important;
  font-weight: 700 !important;
}

.eco-clear:hover {
  background: #ffffff !important;
  border-color: #b8cad6 !important;
}

.eco-results {
  min-height: 620px;
  background:
    radial-gradient(circle at top right, rgba(27, 127, 90, 0.08), transparent 28%),
    linear-gradient(180deg, #ffffff 0%, #fbfdff 100%);
}

.eco-inline {
  display: block;
  margin: 0 0 14px 0;
  padding: 12px 14px;
  border-radius: 14px;
  background: #f7fafc;
  border: 1px solid var(--eco-outline);
  color: var(--eco-muted);
  font-size: 13px;
  line-height: 1.5;
}

.eco-filters .form-group,
.eco-results-toolbar .form-group {
  margin-bottom: 0;
}

.eco-filters .control-label,
.eco-results-toolbar .control-label {
  display: block;
  margin-bottom: 8px;
  font-weight: 700;
  color: var(--eco-text);
}

.eco-filters .date-input,
.eco-filters .form-control,
.eco-filters .selectize-input,
.eco-filters .selectize-input.input-active,
.eco-filters .selectize-dropdown,
.eco-results-toolbar .selectize-input,
.eco-results-toolbar .selectize-input.input-active,
.eco-results-toolbar .selectize-dropdown {
  border-radius: 14px;
  border: 1px solid var(--eco-outline);
  box-shadow: none;
}

.eco-filters .input-daterange input,
.eco-filters .input-daterange .input-group-addon,
.eco-filters .form-control,
.eco-filters .selectize-input,
.eco-results-toolbar .selectize-input {
  min-height: 48px;
  padding: 11px 14px;
  font-size: 14px;
}

.eco-filters .input-daterange .input-group-addon {
  display: inline-flex;
  align-items: center;
  justify-content: center;
  color: var(--eco-muted);
  background: #f7fafc;
}

.eco-filters .selectize-control,
.eco-results-toolbar .selectize-control {
  margin-bottom: 0;
}

.eco-filters .selectize-input > div,
.eco-results-toolbar .selectize-input > div {
  background: var(--eco-chip);
  border: 1px solid var(--eco-outline);
  border-radius: 999px;
  color: var(--eco-text);
  padding: 4px 10px;
}

.eco-unit {
  display: block;
  margin-top: 2px;
  font-size: 11px;
  font-weight: 600;
  color: var(--eco-muted);
}

.eco-section-title {
  margin: 18px 0 10px 0;
  font-size: 18px;
  font-weight: 700;
}

.eco-meta-table {
  width: 100%;
  border-collapse: collapse;
  margin-bottom: 18px;
  font-size: 13px;
}

.eco-meta-table th,
.eco-meta-table td {
  border: 1px solid var(--eco-outline);
  padding: 10px 12px;
  vertical-align: top;
}

.eco-meta-table th {
  background: #f5faf9;
  font-weight: 700;
}

.eco-report-wrap {
  width: 100%;
  overflow: auto;
  max-height: 70vh;
  border-radius: 18px;
  border: 1px solid var(--eco-outline);
  background: #ffffff;
}

.eco-report-table {
  width: max-content;
  min-width: 100%;
  border-collapse: collapse;
  table-layout: auto;
  font-size: 13px;
}

.eco-report-table th,
.eco-report-table td {
  border: 1px solid var(--eco-outline);
  padding: 10px 12px;
  white-space: nowrap;
  vertical-align: top;
}

.eco-report-table thead th {
  background: #f5faf9;
  font-weight: 700;
  position: sticky;
  top: 0;
  z-index: 2;
}

.eco-report-table tbody tr:hover td {
  background: #fbfefc;
}

.eco-report-table tr.eco-summary-row td {
  font-weight: 700;
  background: #f3f8f5;
}

.eco-results-head {
  margin-bottom: 18px;
}

.eco-results-head h4 {
  margin: 0 0 6px 0;
  font-size: 30px;
  font-weight: 800;
}

.eco-results-head p {
  margin: 0;
  color: var(--eco-muted);
  line-height: 1.55;
}

.eco-results-toolbar {
  display: grid;
  grid-template-columns: minmax(280px, 420px) minmax(320px, 420px);
  gap: 16px;
  align-items: end;
  margin-bottom: 16px;
  padding: 16px;
  background: linear-gradient(135deg, #eef7f4 0%, #f7fbff 100%);
  border: 1px solid var(--eco-outline);
  border-radius: 18px;
}

.eco-mode-group .control-label,
.eco-period-picker .control-label {
  font-weight: 700;
  margin-bottom: 8px;
}

.eco-mode-group .shiny-options-group {
  display: flex;
  flex-wrap: wrap;
  gap: 8px;
}

.eco-mode-group .radio-inline {
  margin-left: 0 !important;
  padding: 0 !important;
}

.eco-mode-group .radio-inline input[type='radio'] {
  display: none;
}

.eco-mode-group .radio-inline span {
  display: inline-flex;
  align-items: center;
  justify-content: center;
  min-width: 112px;
  padding: 11px 14px;
  border-radius: 999px;
  border: 1px solid var(--eco-outline);
  background: #fff;
  color: var(--eco-text);
  font-weight: 600;
  transition: all 0.18s ease;
}

.eco-mode-group .radio-inline input[type='radio']:checked + span {
  background: var(--eco-accent);
  border-color: var(--eco-accent);
  color: #fff;
  box-shadow: 0 8px 18px rgba(27, 127, 90, 0.18);
}

.eco-filters .checkbox {
  margin: 0 0 10px 0;
}

.eco-filters .checkbox label {
  display: flex;
  align-items: flex-start;
  gap: 10px;
  padding: 11px 12px;
  border-radius: 14px;
  background: #f8fbfc;
  border: 1px solid var(--eco-outline);
  font-weight: 600;
  line-height: 1.45;
}

.eco-filters .checkbox input[type='checkbox'] {
  margin-top: 3px;
}

.eco-period-badge {
  display: inline-flex;
  align-items: center;
  gap: 8px;
  margin: 0 0 16px 0;
  padding: 8px 12px;
  border-radius: 999px;
  background: #f2f8f5;
  border: 1px solid #d8e8de;
  color: #1f5d47;
  font-size: 12px;
  font-weight: 600;
}

@media (max-width: 1100px) {
  .eco-page-hero {
    padding: 18px;
  }

  .eco-page-hero h2 {
    font-size: 32px;
  }

  .eco-results-toolbar {
    grid-template-columns: 1fr;
  }
}

@media (max-width: 991px) {
  .eco-card {
    padding: 18px;
  }
}
"

ecoTabContents <- function(id, title = "Экологические данные") {
  ns <- NS(id)
  tagList(
    tags$head(
      tags$style(HTML(eco_css))
    ),
    div(
      class = "eco-page eco-shell",
      div(
        class = "eco-page-hero",
        div(class = "eco-page-kicker", "Мониторинг воздуха"),
        h2(title),
        p("Выберите станцию, диапазон лет и нужные параметры. Справа приложение автоматически подберет доступные месяцы, кварталы и годы и построит отчет в формате аннотации.")
      ),
      fluidRow(
        column(
          3,
          div(
            class = "eco-card eco-filters eco-shell",
            div(
              class = "eco-card-head",
              h4("Фильтры"),
              p("Левая панель задает диапазон лет, станцию и состав отчета. Месяц, квартал и год выбираются уже в самом отчете справа.")
            ),
            div(
              class = "eco-field-group",
              div(
                class = "eco-subtitle",
                "Годы данных"
              ),
              div(
                class = "eco-year-grid",
                selectizeInput(
                  ns("year_from"),
                  "С года",
                  choices = NULL,
                  multiple = FALSE,
                  options = list(
                    create = FALSE,
                    selectOnTab = TRUE,
                    openOnFocus = TRUE,
                    placeholder = "Начальный год..."
                  )
                ),
                selectizeInput(
                  ns("year_to"),
                  "По год",
                  choices = NULL,
                  multiple = FALSE,
                  options = list(
                    create = FALSE,
                    selectOnTab = TRUE,
                    openOnFocus = TRUE,
                    placeholder = "Конечный год..."
                  )
                )
              )
            ),
            div(
              class = "eco-field-group",
              selectizeInput(
                ns("station"),
                "Станция наблюдения",
                choices = NULL,
                multiple = FALSE,
                options = list(
                  placeholder = "Начните вводить станцию...",
                  create = FALSE,
                  selectOnTab = TRUE,
                  openOnFocus = TRUE,
                  maxOptions = 1000
                )
              )
            ),
            div(
              class = "eco-field-group",
              selectizeInput(
                ns("parameter"),
                "Параметры",
                choices = NULL,
                multiple = TRUE,
                options = list(
                  placeholder = "Оставьте пустым для всех параметров или выберите нужные...",
                  create = FALSE,
                  plugins = list("remove_button"),
                  closeAfterSelect = FALSE,
                  hideSelected = TRUE,
                  selectOnTab = TRUE,
                  openOnFocus = TRUE,
                  maxOptions = 500
                )
              )
            ),
            div(
              class = "eco-field-group",
              checkboxInput(ns("only_numeric"), "Показывать только числовые значения", TRUE)
            ),
            div(
              class = "eco-support eco-note",
              "Отчет строится для одной станции. Диапазон лет слева определяет, какие месяцы, кварталы и годы будут доступны справа. Шаг измерений: 20 минут."
            ),
            actionButton(ns("clear"), "Сбросить фильтры", class = "eco-clear")
          )
        ),
        column(
          9,
          div(
            class = "eco-card eco-results eco-shell",
            div(
              class = "eco-results-head",
              h4("Отчет по станции"),
              p("Выберите тип периода и затем конкретный месяц, квартал или год из реально доступных данных выбранной станции.")
            ),
            div(
              class = "eco-results-toolbar",
              div(
                class = "eco-mode-group",
                radioButtons(
                  ns("report_mode"),
                  "Тип периода",
                  choiceNames = list(
                    span("Месяц"),
                    span("Квартал"),
                    span("Год")
                  ),
                  choiceValues = c("month", "quarter", "year"),
                  selected = "month",
                  inline = TRUE
                )
              ),
              div(
                class = "eco-period-picker",
                selectizeInput(
                  ns("report_period_value"),
                  "Период отчета",
                  choices = character(0),
                  selected = character(0),
                  multiple = FALSE,
                  options = list(
                    create = FALSE,
                    selectOnTab = TRUE,
                    openOnFocus = TRUE,
                    maxOptions = 200,
                    placeholder = "Выберите период..."
                  )
                )
              )
            ),
            uiOutput(ns("report_info")),
            uiOutput(ns("posts_table")),
            uiOutput(ns("report_title")),
            uiOutput(ns("report_period_range")),
            uiOutput(ns("report_table"))
          )
        )
      )
    )
  )
}

ecoTabUI <- function(id, title = "Экологические данные") {
  tabPanel(
    title,
    ecoTabContents(id, title = title)
  )
}

ecoTabItemUI <- function(id, tab_name = "eco_data", title = "Экологические данные") {
  tabItem(
    tabName = tab_name,
    ecoTabContents(id, title = title)
  )
}

ecoTabServer <- function(id, refresh_signal = NULL) {
  moduleServer(id, function(input, output, session) {
    con_error_message <- ""
    con <- tryCatch(
      eco_get_con(),
      error = function(e) {
        con_error_message <<- conditionMessage(e)
        NULL
      }
    )
    onStop(function() {
      try(dbDisconnect(con), silent = TRUE)
    })

    if (is.null(con)) {
      short_message <- "Не удалось подключиться к базе данных приложения."
      if (nzchar(con_error_message)) {
        short_message <- paste0(short_message, " ", con_error_message)
      }

      output$report_info <- renderUI({
        div(class = "eco-inline", short_message)
      })
      output$posts_table <- renderUI(NULL)
      output$report_title <- renderUI(NULL)
      output$report_period_range <- renderUI(NULL)
      output$report_table <- renderUI({
        div(
          class = "eco-inline",
          "Проверьте настройки ECO_DB_HOST, ECO_DB_PORT, ECO_DB_NAME, ECO_DB_USER, ECO_DB_PASS и перезапустите shiny-server."
        )
      })
      return(invisible(NULL))
    }

    station_choice_map <- reactiveVal(setNames(character(0), character(0)))
    station_variant_map <- reactiveVal(list())
    station_meta_map <- reactiveVal(list())
    available_tables <- tryCatch(DBI::dbListTables(con), error = function(e) character(0))
    measurements_fields <- if ("measurements" %in% available_tables) {
      tryCatch(DBI::dbListFields(con, "measurements"), error = function(e) character(0))
    } else {
      character(0)
    }
    source_files_fields <- if ("source_files" %in% available_tables) {
      tryCatch(DBI::dbListFields(con, "source_files"), error = function(e) character(0))
    } else {
      character(0)
    }

    has_measurements_col <- function(name) {
      name %in% measurements_fields
    }

    has_source_files_col <- function(name) {
      name %in% source_files_fields
    }

    safe_db_query <- function(sql, empty = data.frame()) {
      tryCatch(dbGetQuery(con, sql), error = function(e) empty)
    }

    normalize_station <- function(x) {
      x <- tolower(trimws(as.character(x)))
      x <- gsub("^г\\.?\\s+", "", x)
      x <- gsub("пнз", "", x)
      x <- gsub("[^0-9a-zа-я]+", "", x)
      x
    }

    normalize_lookup_text <- function(x) {
      x <- ifelse(is.na(x), "", as.character(x))
      x <- tolower(x)
      x <- chartr("ё", "е", x)
      x <- chartr("aepcyxktmobh", "аерсухктмовн", x)
      x <- gsub("\\\\", " ", x)
      x <- gsub("\\s+", " ", x)
      trimws(x)
    }

    city_hints <- list(
      "Аягоз" = c("аягоз", "бульвар абая, 14", "бульвар абая 14"),
      "Ауэзово" = c("ауэзово", "садуакасова, 90", "садуакасова 90", "мира, 90", "мира 90"),
      "Семей" = c("семей", "найманбаева", "рыскулова", "декоратив", "343 квартал"),
      "Риддер" = c("риддер", "островск", "семипалатин", "клинка, 7", "клинка 7", "пр. абая, 13", "пр абая 13", "9 мая, 7", "9 мая 7"),
      "Алтай" = c("алтай", "астана, 78", "астана 78"),
      "Глубокое" = c("глубокое", "поповича, 11", "поповича 11"),
      "Шемонаиха" = c("шемонаих", "анатолия иванова"),
      "Усть-Каменогорск" = c(
        "у-ка", "ука", "усть-каменогорск", "льва толстого", "серикбаева",
        "рабочая, 6", "широкая, 44", "кайсенова", "назарбаева, 83", "тынышпаев",
        "егорова, 6", "утепова", "сатпаева, 12"
      )
    )

    infer_city_hint <- function(...) {
      text <- paste(vapply(list(...), normalize_lookup_text, character(1)), collapse = " | ")
      if (!nzchar(text)) return("")
      for (city_name in names(city_hints)) {
        if (any(vapply(city_hints[[city_name]], function(token) grepl(token, text, fixed = TRUE), logical(1)))) {
          return(city_name)
        }
      }
      ""
    }

    looks_like_address <- function(x) {
      txt <- normalize_lookup_text(x)
      if (!nzchar(txt)) return(FALSE)
      if (startsWith(txt, "(")) return(TRUE)
      if (grepl("\\b(ул|улиц|пр\\.?|просп|бульвар|квартал|мкр)\\b", txt, perl = TRUE)) return(TRUE)
      if (grepl("\\d", txt) && grepl("[,.]", txt)) return(TRUE)
      FALSE
    }

    clean_city_value <- function(x) {
      x <- ifelse(is.na(x), "", as.character(x))
      x <- trimws(x)
      x <- sub("^\\(?\\s*", "", x)
      x <- sub("\\+\\s*$", "", x)
      x <- sub("[,;(].*$", "", x)
      x <- sub("\\b(ул|улиц|пр\\.?|просп|бульвар|квартал|мкр)\\b.*$", "", x, perl = TRUE, ignore.case = TRUE)
      x <- sub("\\b(ПНЗ|ТЗА|POST|пост|№)\\b.*$", "", x, perl = TRUE, ignore.case = TRUE)
      x <- sub("\\b(январь|февраль|март|апрель|май|июнь|июль|август|сентябрь|октябрь|ноябрь|декабрь)\\b.*$", "", x, perl = TRUE, ignore.case = TRUE)
      x <- sub("\\b(шаблон|координатный\\s+номер|данные\\s+за\\s+месяц|данные|исходники|воздух)\\b.*$", "", x, perl = TRUE, ignore.case = TRUE)
      x <- sub("\\b(пост|post|№)\\b.*$", "", x, perl = TRUE, ignore.case = TRUE)
      x <- gsub("\\s+\\d+$", "", x)
      x <- trimws(x)
      if (!nzchar(x)) return("")
      low <- gsub("[[:space:].-]+", "", tolower(x))
      if (low %in% c("ука", "укам", "устькаменогорск")) return("Усть-Каменогорск")
      if (low %in% c("ауэзов")) return("Ауэзово")
      if (low %in% c("ауэзова")) return("Ауэзово")
      if (low %in% c("лубокое")) return("Глубокое")
      x
    }

    is_generic_city_value <- function(x) {
      txt <- normalize_lookup_text(x)
      if (!nzchar(txt)) return(TRUE)
      txt <- gsub("[[:space:].-]+", "", txt)
      txt %in% c(
        "шаблон", "координатныйномер", "данныезамесяц", "данные", "исходники",
        "воздух", "сентябрь", "октябрь", "ноябрь", "декабрь", "август", "июль",
        "июнь", "май", "апрель", "март", "февраль", "январь", "ул", "пр", "г", "п"
      )
    }

    normalize_station_code_value <- function(x) {
      x <- ifelse(is.na(x), "", as.character(x))
      x <- trimws(x)
      if (!nzchar(x)) return("")

      m <- regexpr("ПНЗ\\s*[-№]?\\s*\\d+", x, ignore.case = TRUE, perl = TRUE)
      if (m[1] > 0) {
        digits <- regmatches(x, regexpr("\\d+", regmatches(x, m)))
        if (length(digits) > 0 && nzchar(digits[[1]])) return(paste0("ПНЗ-", digits[[1]]))
      }

      m <- regexpr("ТЗА\\s*[-№]?\\s*\\d+", x, ignore.case = TRUE, perl = TRUE)
      if (m[1] > 0) {
        digits <- regmatches(x, regexpr("\\d+", regmatches(x, m)))
        if (length(digits) > 0 && nzchar(digits[[1]])) return(paste0("ТЗА-", digits[[1]]))
      }

      m <- regexec("POST\\s*-?\\s*(\\d+)|Пост\\s*№?\\s*(\\d+)", x, ignore.case = TRUE, perl = TRUE)
      mm <- regmatches(x, m)[[1]]
      if (length(mm) >= 2) {
        digits <- mm[2:length(mm)]
        digits <- digits[nzchar(digits)]
        if (length(digits) > 0) return(paste0("POST-", digits[[1]]))
      }

      m <- regexpr("№\\s*\\d+", x, ignore.case = TRUE, perl = TRUE)
      if (m[1] > 0) {
        digits <- regmatches(x, regexpr("\\d+", regmatches(x, m)))
        if (length(digits) > 0 && nzchar(digits[[1]])) return(paste0("ПНЗ-", digits[[1]]))
      }

      if (grepl("^\\d+$", x)) return(paste0("ПНЗ-", x))
      ""
    }

    canonical_station_label <- function(station, station_code = "", city = "", sample_path = "") {
      station <- trimws(ifelse(is.na(station), "", as.character(station)))
      station_code <- normalize_station_code_value(station_code)
      if (!nzchar(station_code)) {
        station_code <- normalize_station_code_value(station)
      }

      inferred_city <- infer_city_hint(city, station, sample_path)
      city_value <- clean_city_value(city)
      if (!nzchar(city_value) || looks_like_address(city_value) || is_generic_city_value(city_value)) {
        city_value <- inferred_city
      } else if (nzchar(inferred_city) && !identical(normalize_lookup_text(city_value), normalize_lookup_text(inferred_city))) {
        city_value_norm <- normalize_lookup_text(city_value)
        if (
          grepl("пнз|шаблон|сентябр|координат", city_value_norm, perl = TRUE) ||
          nchar(city_value_norm) <= 3 ||
          grepl("\\d", city_value_norm) ||
          grepl("найманбаева|рыскулова|декоратив|343 квартал|семипалатин|клинка|островск|серикбаева|льва толстого|рабочая|широкая|кайсенова|назарбаева|тынышпаев|егорова|утепова|абая|поповича|астана|садуакасова|мира", city_value_norm, perl = TRUE)
        ) {
          city_value <- inferred_city
        }
      }

      if (!nzchar(city_value) && nzchar(station_code) && nzchar(station)) {
        station_wo_code <- station
        station_wo_code <- gsub("ПНЗ\\s*[-№]?\\s*\\d+", "", station_wo_code, ignore.case = TRUE, perl = TRUE)
        station_wo_code <- gsub("ТЗА\\s*[-№]?\\s*\\d+", "", station_wo_code, ignore.case = TRUE, perl = TRUE)
        station_wo_code <- gsub("POST\\s*-?\\s*\\d+", "", station_wo_code, ignore.case = TRUE, perl = TRUE)
        station_wo_code <- gsub("Пост\\s*№?\\s*\\d+", "", station_wo_code, ignore.case = TRUE, perl = TRUE)
        station_wo_code <- gsub("№\\s*\\d+", "", station_wo_code, ignore.case = TRUE, perl = TRUE)
        station_wo_code <- sub("^\\s*(г|п)\\.?\\s*", "", station_wo_code, ignore.case = TRUE, perl = TRUE)
        station_wo_code <- clean_city_value(station_wo_code)
        if (nzchar(station_wo_code) && !looks_like_address(station_wo_code) && !is_generic_city_value(station_wo_code)) {
          city_value <- station_wo_code
        }
      }

      if ((!nzchar(city_value) || is_generic_city_value(city_value)) && nzchar(inferred_city)) {
        city_value <- inferred_city
      }

      if (nzchar(city_value) && nzchar(station_code)) {
        return(paste(city_value, station_code))
      }
      if (nzchar(city_value)) return(city_value)
      if (nzchar(station_code)) return(station_code)
      if (nzchar(station)) return(station)
      ""
    }

    sanitize_station_list <- function(x) {
      x <- x[!is.na(x)]
      x <- trimws(as.character(x))
      x <- x[nzchar(x)]
      x <- x[!tolower(x) %in% c("na", "nan", "n/a")]
      x <- x[grepl("[[:alpha:]]", x)]
      x <- x[!grepl("^(\\s*\\d{1,2}\\s+)?(январ|феврал|март|апрел|май|июн|июл|август|сентябр|октябр|ноябр|декабр)", x, ignore.case = TRUE)]
      x <- x[!grepl("^\\s*\\d{1,2}[./-]\\d{1,2}[./-]\\d{2,4}\\s*$", x)]
      x <- x[!grepl("данные за месяц|исходник|датчик", x, ignore.case = TRUE)]
      sort(unique(x))
    }

    station_counts <- function(filter_range = NULL, only_numeric = FALSE) {
      join_source_files <- has_measurements_col("source_file_id") &&
        "source_files" %in% available_tables &&
        has_source_files_col("id") &&
        has_source_files_col("path")

      station_code_expr <- if (has_measurements_col("station_code")) {
        "m.station_code"
      } else {
        "CAST(NULL AS text) AS station_code"
      }

      city_expr <- if (has_measurements_col("city")) {
        "m.city"
      } else {
        "CAST(NULL AS text) AS city"
      }

      sample_path_expr <- if (join_source_files) {
        "MIN(COALESCE(sf.path, '')) AS sample_path"
      } else {
        "CAST('' AS text) AS sample_path"
      }

      sql <- paste(
        "SELECT m.station,",
        station_code_expr, ",",
        city_expr, ",",
        sample_path_expr, ",",
        "COUNT(*) AS cnt",
        "FROM measurements m"
      )
      if (join_source_files) {
        sql <- paste(sql, "LEFT JOIN source_files sf ON sf.id = m.source_file_id")
      }
      sql <- paste(sql, "WHERE m.station IS NOT NULL")
      if (!is.null(filter_range) && length(filter_range) == 2) {
        start_q <- DBI::dbQuoteLiteral(con, as.character(filter_range[1]))
        end_q <- DBI::dbQuoteLiteral(con, as.character(filter_range[2] + 1))
        sql <- paste0(sql, " AND m.ts >= ", start_q, " AND m.ts < ", end_q)
      }
      if (isTRUE(only_numeric) && has_measurements_col("value_num")) {
        sql <- paste0(sql, " AND m.value_num IS NOT NULL")
      }
      group_fields <- c("m.station")
      if (has_measurements_col("station_code")) {
        group_fields <- c(group_fields, "m.station_code")
      }
      if (has_measurements_col("city")) {
        group_fields <- c(group_fields, "m.city")
      }
      sql <- paste0(sql,
        " AND m.station ~ '[[:alpha:]]'",
        " AND m.station !~* '^\\s*\\d{1,2}[./-]\\d{1,2}[./-]\\d{2,4}\\s*$'",
        " GROUP BY ", paste(group_fields, collapse = ", "),
        " ORDER BY cnt DESC LIMIT 4000"
      )
      safe_db_query(
        sql,
        data.frame(
          station = character(0),
          station_code = character(0),
          city = character(0),
          sample_path = character(0),
          cnt = integer(0)
        )
      )
    }

    load_station_labels <- function() {
      stations_path <- Sys.getenv(
        "ECO_STATIONS_RDATA",
        "/srv/shiny-server/app_dem_visual/stations.RData"
      )
      if (!file.exists(stations_path)) return(character(0))

      env <- new.env(parent = emptyenv())
      objs <- load(stations_path, envir = env)
      for (name in objs) {
        val <- env[[name]]
        if (is.character(val)) return(sanitize_station_list(val))
        if (is.data.frame(val) && ncol(val) >= 1) {
          if (all(c("city", "PNZ") %in% names(val))) {
            return(sanitize_station_list(paste(val$city, val$PNZ)))
          }
          if (all(c("city", "adress") %in% names(val))) {
            return(sanitize_station_list(paste(val$city, val$adress)))
          }
          if ("station" %in% names(val)) return(sanitize_station_list(val$station))
          if ("name" %in% names(val)) return(sanitize_station_list(val$name))
          if ("title" %in% names(val)) return(sanitize_station_list(val$title))
          return(sanitize_station_list(val[[1]]))
        }
        if (is.list(val)) {
          flat <- unlist(val, use.names = FALSE)
          if (length(flat) > 0 && is.character(flat)) return(sanitize_station_list(flat))
        }
      }
      character(0)
    }

    build_station_choices <- function(filter_range = NULL, only_numeric = FALSE) {
      counts <- station_counts(filter_range, only_numeric)
      if (nrow(counts) == 0) return(setNames(character(0), character(0)))
      counts$station <- trimws(as.character(counts$station))
      counts$station_code <- if ("station_code" %in% names(counts)) as.character(counts$station_code) else ""
      counts$city <- if ("city" %in% names(counts)) as.character(counts$city) else ""
      counts$sample_path <- if ("sample_path" %in% names(counts)) as.character(counts$sample_path) else ""
      counts$canonical <- mapply(
        canonical_station_label,
        counts$station,
        counts$station_code,
        counts$city,
        counts$sample_path,
        USE.NAMES = FALSE
      )
      counts <- counts[nzchar(counts$canonical), , drop = FALSE]
      if (nrow(counts) == 0) return(setNames(character(0), character(0)))

      counts <- counts[order(-counts$cnt, counts$canonical, counts$station), , drop = FALSE]
      variant_split <- split(counts$station, counts$canonical)
      variant_split <- lapply(variant_split, function(x) unique(trimws(as.character(x))))
      station_variant_map(variant_split)

      meta_split <- split(counts, counts$canonical)
      station_meta_map(lapply(meta_split, function(df) df[1, , drop = FALSE]))

      totals <- stats::aggregate(cnt ~ canonical, counts, sum)
      totals <- totals[order(-totals$cnt, totals$canonical), , drop = FALSE]
      display <- paste0(totals$canonical, " (", totals$cnt, ")")
      setNames(totals$canonical, display)
    }

    parameter_counts <- function(filter_range = NULL, stations = NULL, only_numeric = FALSE) {
      sql <- "SELECT parameter, count(*) AS cnt FROM measurements WHERE parameter IS NOT NULL"
      if (!is.null(filter_range) && length(filter_range) == 2) {
        start_q <- DBI::dbQuoteLiteral(con, as.character(filter_range[1]))
        end_q <- DBI::dbQuoteLiteral(con, as.character(filter_range[2] + 1))
        sql <- paste0(sql, " AND ts >= ", start_q, " AND ts < ", end_q)
      }
      if (!is.null(stations) && length(stations) > 0) {
        stations_in <- paste(DBI::dbQuoteString(con, stations), collapse = ",")
        sql <- paste0(sql, " AND station IN (", stations_in, ")")
      }
      if (isTRUE(only_numeric) && has_measurements_col("value_num")) {
        sql <- paste0(sql, " AND value_num IS NOT NULL")
      }
      sql <- paste0(sql, " GROUP BY parameter ORDER BY cnt DESC, parameter LIMIT 500")
      safe_db_query(sql, data.frame(parameter = character(0), cnt = integer(0)))
    }

    build_parameter_choices <- function(filter_range = NULL, stations = NULL, only_numeric = FALSE) {
      counts <- parameter_counts(filter_range, stations, only_numeric)
      if (nrow(counts) == 0) return(setNames(character(0), character(0)))

      counts$parameter <- trimws(as.character(counts$parameter))
      counts <- counts[nzchar(counts$parameter), , drop = FALSE]
      counts <- counts[order(-counts$cnt, counts$parameter), , drop = FALSE]

      display <- paste0(counts$parameter, " (", counts$cnt, ")")
      setNames(counts$parameter, display)
    }

    refresh_station_choices <- function(filter_range = NULL, selected = NULL, only_numeric = FALSE) {
      station_choices <- build_station_choices(filter_range, only_numeric)
      station_choice_map(station_choices)
      if (is.null(selected) || length(selected) == 0) {
        selected <- character(0)
      }
      valid_selected <- intersect(as.character(selected), unname(station_choices))
      if (length(valid_selected) == 0 && length(station_choices) > 0) {
        valid_selected <- unname(station_choices)[1]
      }
      updateSelectizeInput(
        session,
        "station",
        choices = station_choices,
        selected = valid_selected,
        server = TRUE
      )
      valid_selected
    }

    refresh_parameter_choices <- function(filter_range = NULL, stations = NULL, selected = NULL, only_numeric = FALSE) {
      station_members <- character(0)
      if (!is.null(stations) && length(stations) > 0) {
        variant_map <- station_variant_map()
        station_members <- unique(unlist(lapply(as.character(stations), function(key) {
          vals <- variant_map[[key]]
          if (is.null(vals) || length(vals) == 0) key else vals
        }), use.names = FALSE))
      }

      parameter_choices <- build_parameter_choices(filter_range, station_members, only_numeric)
      if (is.null(selected)) {
        selected <- character(0)
      }
      updateSelectizeInput(
        session,
        "parameter",
        choices = parameter_choices,
        selected = intersect(selected, unname(parameter_choices)),
        server = TRUE
      )
    }

    refresh_filters <- function(filter_range = NULL, stations = NULL, parameters = NULL, only_numeric = FALSE) {
      valid_stations <- refresh_station_choices(filter_range, stations, only_numeric)
      refresh_parameter_choices(filter_range, valid_stations, parameters, only_numeric)
    }

    format_measure_value <- function(x, digits = 4) {
      if (length(x) == 0 || is.na(x)) {
        return("")
      }
      out <- formatC(x, format = "f", digits = digits, decimal.mark = ".")
      out <- sub("0+$", "", out)
      out <- sub("\\.$", "", out)
      out
    }

    month_names_ru <- c(
      "Январь", "Февраль", "Март", "Апрель", "Май", "Июнь",
      "Июль", "Август", "Сентябрь", "Октябрь", "Ноябрь", "Декабрь"
    )

    period_bounds <- function(start_date, period = c("month", "quarter", "year")) {
      period <- match.arg(period)
      start_date <- as.Date(start_date)
      year_num <- as.integer(format(start_date, "%Y"))
      month_num <- as.integer(format(start_date, "%m"))

      if (period == "month") {
        start_date <- as.Date(format(start_date, "%Y-%m-01"))
        end_date <- seq(start_date, by = "1 month", length.out = 2)[2]
        label <- "месяц"
      } else if (period == "quarter") {
        quarter_start_month <- ((month_num - 1) %/% 3) * 3 + 1
        start_date <- as.Date(sprintf("%04d-%02d-01", year_num, quarter_start_month))
        end_date <- seq(start_date, by = "3 months", length.out = 2)[2]
        label <- "квартал"
      } else {
        start_date <- as.Date(sprintf("%04d-01-01", year_num))
        end_date <- as.Date(sprintf("%04d-01-01", year_num + 1))
        label <- "год"
      }

      list(start = start_date, end = end_date, label = label)
    }

    format_period_label <- function(start_date, period = c("month", "quarter", "year")) {
      period <- match.arg(period)
      start_date <- as.Date(start_date)
      year_num <- format(start_date, "%Y")
      month_num <- as.integer(format(start_date, "%m"))

      switch(
        period,
        month = paste(month_names_ru[[month_num]], year_num),
        quarter = paste0(((month_num - 1) %/% 3) + 1, " квартал ", year_num),
        year = paste0(year_num, " год")
      )
    }

    get_measurements_bounds <- function() {
      sql <- "SELECT min(ts)::date AS min_date, max(ts)::date AS max_date FROM measurements"
      bounds <- safe_db_query(sql, data.frame())
      if (nrow(bounds) == 0 || is.na(bounds$max_date[[1]])) {
        return(NULL)
      }
      list(
        min = as.Date(bounds$min_date[[1]]),
        max = as.Date(bounds$max_date[[1]])
      )
    }

    get_year_choices <- function() {
      sql <- "SELECT DISTINCT EXTRACT(YEAR FROM ts)::int AS year_num FROM measurements WHERE ts IS NOT NULL ORDER BY year_num DESC"
      years_df <- safe_db_query(sql, data.frame())
      years <- sort(unique(as.integer(years_df$year_num)), decreasing = TRUE)
      years <- years[!is.na(years)]

      if (length(years) == 0 && !is.null(measurements_bounds)) {
        years <- seq(
          as.integer(format(measurements_bounds$max, "%Y")),
          as.integer(format(measurements_bounds$min, "%Y")),
          by = -1
        )
      }

      if (length(years) == 0) {
        years <- as.integer(format(Sys.Date(), "%Y"))
      }

      years_chr <- as.character(years)
      setNames(years_chr, years_chr)
    }

    years_to_filter_range <- function(year_from, year_to) {
      if (is.null(year_from) || length(year_from) == 0 || !nzchar(year_from[[1]])) {
        return(NULL)
      }
      if (is.null(year_to) || length(year_to) == 0 || !nzchar(year_to[[1]])) {
        return(NULL)
      }

      year_from_num <- suppressWarnings(as.integer(year_from[[1]]))
      year_to_num <- suppressWarnings(as.integer(year_to[[1]]))
      if (is.na(year_from_num) || is.na(year_to_num)) {
        return(NULL)
      }

      year_start <- min(year_from_num, year_to_num)
      year_end <- max(year_from_num, year_to_num)

      c(
        as.Date(sprintf("%04d-01-01", year_start)),
        as.Date(sprintf("%04d-12-31", year_end))
      )
    }

    measurements_bounds <- get_measurements_bounds()
    year_choices <- get_year_choices()
    available_years <- unname(year_choices)
    default_year_from <- if (length(available_years) > 0) available_years[[length(available_years)]] else format(Sys.Date(), "%Y")
    default_year_to <- if (length(available_years) > 0) available_years[[1]] else format(Sys.Date(), "%Y")
    default_filter_range <- years_to_filter_range(default_year_from, default_year_to)

    updateSelectizeInput(
      session,
      "year_from",
      choices = year_choices,
      selected = default_year_from,
      server = TRUE
    )
    updateSelectizeInput(
      session,
      "year_to",
      choices = year_choices,
      selected = default_year_to,
      server = TRUE
    )

    current_filter_range <- reactive({
      filter_range <- years_to_filter_range(input$year_from, input$year_to)
      if (is.null(filter_range)) {
        default_filter_range
      } else {
        filter_range
      }
    })

    selected_report_station <- reactive({
      if (is.null(input$station) || length(input$station) == 0 || !nzchar(input$station[[1]])) {
        NULL
      } else {
        input$station[[1]]
      }
    })

    selected_report_station_members <- reactive({
      station_key <- selected_report_station()
      if (is.null(station_key) || !nzchar(station_key)) return(character(0))
      variants <- station_variant_map()[[station_key]]
      if (is.null(variants) || length(variants) == 0) {
        variants <- station_key
      }
      variants <- trimws(as.character(variants))
      variants[nzchar(variants)]
    })

    escape_regex <- function(x) {
      gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", x)
    }

    clean_station_label <- function(x) {
      x <- sub("\\s*\\(\\d+\\)\\s*$", "", x)
      trimws(x)
    }

    selected_station_label <- reactive({
      station <- selected_report_station()
      if (is.null(station)) {
        return("")
      }
      choices <- station_choice_map()
      idx <- match(station, unname(choices))
      if (is.na(idx)) {
        return(station)
      }
      clean_station_label(names(choices)[idx])
    })

    extract_station_meta <- function() {
      station_key <- selected_report_station()
      station_members <- selected_report_station_members()
      if (is.null(station_key) || length(station_members) == 0) {
        return(NULL)
      }

      stations_in <- paste(DBI::dbQuoteString(con, station_members), collapse = ",")
      station_code_expr <- if (has_measurements_col("station_code")) {
        "station_code"
      } else {
        "CAST(NULL AS text) AS station_code"
      }
      city_expr <- if (has_measurements_col("city")) {
        "city"
      } else {
        "CAST(NULL AS text) AS city"
      }
      sql <- paste0(
        "SELECT station, ", station_code_expr, ", ", city_expr, " FROM measurements WHERE station IN (",
        stations_in, ") ORDER BY station_code DESC NULLS LAST, city DESC NULLS LAST LIMIT 1"
      )
      meta <- safe_db_query(sql, data.frame())

      label <- selected_station_label()
      city <- if (nrow(meta) > 0) as.character(meta$city[[1]]) else ""
      station_code <- if (nrow(meta) > 0) as.character(meta$station_code[[1]]) else ""

      if (is.na(city)) city <- ""
      if (is.na(station_code)) station_code <- ""

      if (!nzchar(station_code)) {
        code_source <- paste(c(station_key, label, station_members), collapse = " | ")
        m_code <- regmatches(code_source, regexpr("ПНЗ\\s*[-№]?\\s*\\d+|№\\s*\\d+|POST-\\d+|ТЗА\\s*[-№]?\\s*\\d+", code_source, ignore.case = TRUE))
        if (length(m_code) > 0) {
          station_code <- trimws(m_code[[1]])
        }
      }

      if (!nzchar(city) && nzchar(label) && nzchar(station_code)) {
        city <- trimws(sub(paste0("\\s*", escape_regex(station_code), ".*$"), "", label, perl = TRUE))
      }
      if (!nzchar(city) && nzchar(label)) {
        city <- trimws(sub("\\s*[,-].*$", "", label))
      }
      if (!nzchar(city)) {
        city <- infer_city_hint(label, paste(station_members, collapse = " | "))
      }
      if (!nzchar(city)) {
        city <- station_key
      }

      sample_station <- if (nrow(meta) > 0) as.character(meta$station[[1]]) else ""
      address <- sample_station
      if (!nzchar(address) || identical(address, station_key)) {
        address <- label
      }
      if (nzchar(address) && nzchar(city)) address <- trimws(sub(paste0("^", escape_regex(city), "\\s*"), "", address, perl = TRUE))
      if (nzchar(address) && nzchar(station_code)) address <- trimws(sub(paste0("^", escape_regex(station_code), "\\s*"), "", address, perl = TRUE))
      address <- trimws(gsub("^[,;:()\\-]+\\s*", "", address))
      if (!nzchar(address)) {
        address <- label
      }
      if (!nzchar(address)) address <- station_key

      data.frame(
        "Населенный пункт" = city,
        "Номер ПНЗ" = if (nzchar(station_code)) station_code else "н/д",
        "Адрес ПНЗ" = address,
        "Тип ПНЗ" = "автоматика",
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    }

    build_report_period_choices <- function(period = c("month", "quarter", "year")) {
      period <- match.arg(period)
      stations <- selected_report_station_members()
      if (length(stations) == 0) {
        return(setNames(character(0), character(0)))
      }
      stations_in <- paste(DBI::dbQuoteString(con, stations), collapse = ",")

      sql <- paste0(
        "SELECT DISTINCT date_trunc('", period, "', ts)::date AS period_start ",
        "FROM measurements WHERE station IN (", stations_in, ")"
      )

      filter_range <- current_filter_range()
      if (!is.null(filter_range) && length(filter_range) == 2 && !any(is.na(filter_range))) {
        start_q <- DBI::dbQuoteLiteral(con, as.character(filter_range[1]))
        end_q <- DBI::dbQuoteLiteral(con, as.character(filter_range[2] + 1))
        sql <- paste0(sql, " AND ts >= ", start_q, " AND ts < ", end_q)
      }

      if (length(input$parameter) > 0) {
        params_in <- paste(DBI::dbQuoteString(con, input$parameter), collapse = ",")
        sql <- paste0(sql, " AND parameter IN (", params_in, ")")
      }

      if (isTRUE(input$only_numeric) && has_measurements_col("value_num")) {
        sql <- paste0(sql, " AND value_num IS NOT NULL")
      }

      sql <- paste0(sql, " ORDER BY period_start DESC")
      periods <- safe_db_query(sql, data.frame())
      if (nrow(periods) == 0) {
        return(setNames(character(0), character(0)))
      }

      starts <- as.Date(periods$period_start)
      labels <- vapply(starts, format_period_label, character(1), period = period)
      values <- as.character(starts)
      setNames(values, labels)
    }

    selected_report_bounds <- reactive({
      mode <- if (is.null(input$report_mode) || !nzchar(input$report_mode)) "month" else input$report_mode
      period_value <- if (is.null(input$report_period_value) || !nzchar(input$report_period_value)) "" else input$report_period_value
      if (!nzchar(period_value)) {
        return(NULL)
      }
      period_bounds(as.Date(period_value), mode)
    })

    build_report_dataset <- function(period = NULL) {
      empty <- list(
        ok = FALSE,
        message = NULL,
        period = period,
        bounds = NULL,
        headers = character(0),
        units = character(0),
        rows = list(),
        summary_mean = character(0),
        summary_max = character(0)
      )

      if (is.null(period) || !nzchar(period)) {
        empty$message <- "Выберите период отчета: месяц, квартал или год."
        return(empty)
      }

      period <- match.arg(period, c("month", "quarter", "year"))
      empty$period <- period

      stations <- selected_report_station_members()
      if (length(stations) == 0) {
        empty$message <- "Для таблиц по аннотации выберите одну станцию."
        return(empty)
      }

      bounds <- selected_report_bounds()
      if (is.null(bounds)) {
        empty$message <- "Выберите конкретный период из списка справа."
        return(empty)
      }
      empty$bounds <- bounds

      value_num_expr <- if (has_measurements_col("value_num")) {
        "value_num"
      } else {
        "CAST(NULL AS double precision) AS value_num"
      }
      value_text_expr <- if (has_measurements_col("value_text")) {
        "value_text"
      } else {
        "CAST(NULL AS text) AS value_text"
      }
      unit_expr <- if (has_measurements_col("unit")) {
        "unit"
      } else {
        "CAST(NULL AS text) AS unit"
      }

      stations_in <- paste(DBI::dbQuoteString(con, stations), collapse = ",")
      sql <- paste0(
        "SELECT ts, parameter, ", value_num_expr, ", ", value_text_expr, ", ", unit_expr, " ",
        "FROM measurements WHERE station IN (", stations_in, ")",
        " AND ts >= ", DBI::dbQuoteLiteral(con, as.character(bounds$start)),
        " AND ts < ", DBI::dbQuoteLiteral(con, as.character(bounds$end))
      )

      if (length(input$parameter) > 0) {
        parameters_in <- paste(DBI::dbQuoteString(con, input$parameter), collapse = ",")
        sql <- paste0(sql, " AND parameter IN (", parameters_in, ")")
      }

      if (isTRUE(input$only_numeric) && has_measurements_col("value_num")) {
        sql <- paste0(sql, " AND value_num IS NOT NULL")
      }

      sql <- paste0(sql, " ORDER BY ts ASC, parameter ASC")
      data <- safe_db_query(sql, data.frame())

      if (nrow(data) == 0) {
        empty$message <- "Нет данных для выбранной станции и периода."
        return(empty)
      }

      available_params <- unique(as.character(data$parameter))
      params <- if (length(input$parameter) > 0) input$parameter else available_params
      params <- params[params %in% available_params]
      if (length(params) == 0) {
        params <- available_params
      }

      if (length(params) == 0) {
        empty$message <- "Нет данных для выбранных параметров."
        return(empty)
      }

      ts_values <- sort(unique(as.POSIXct(data$ts, tz = "UTC")))
      ts_keys <- format(ts_values, "%Y-%m-%d %H:%M:%S", tz = "UTC")
      headers <- c("Дата", params)
      units <- setNames(rep("", length(params)), params)
      body_rows <- vector("list", length(ts_values))

      value_maps <- list()
      for (param in params) {
        sub <- data[data$parameter == param, , drop = FALSE]
        if (nrow(sub) == 0) next

        unit_vals <- unique(trimws(as.character(sub$unit)))
        unit_vals <- unit_vals[!is.na(unit_vals) & nzchar(unit_vals)]
        units[[param]] <- if (length(unit_vals) > 0) unit_vals[[1]] else ""

        value_display <- rep("", nrow(sub))
        has_numeric <- !is.na(sub$value_num)
        if (any(has_numeric)) {
          value_display[has_numeric] <- vapply(sub$value_num[has_numeric], format_measure_value, character(1))
        }
        text_values <- trimws(as.character(sub$value_text))
        text_values[is.na(sub$value_text)] <- ""
        value_display[!has_numeric] <- text_values[!has_numeric]

        sub_keys <- format(as.POSIXct(sub$ts, tz = "UTC"), "%Y-%m-%d %H:%M:%S", tz = "UTC")
        keep <- !duplicated(sub_keys)
        value_maps[[param]] <- setNames(value_display[keep], sub_keys[keep])
      }

      for (i in seq_along(ts_values)) {
        row_vals <- c(format(ts_values[i], "%d.%m.%Y %H:%M", tz = "UTC"))
        for (param in params) {
          param_map <- value_maps[[param]]
          if (is.null(param_map) || length(param_map) == 0) {
            val <- ""
          } else {
            val <- unname(param_map[ts_keys[[i]]])
            if (length(val) == 0 || is.na(val)) val <- ""
          }
          row_vals <- c(row_vals, val)
        }
        body_rows[[i]] <- row_vals
      }

      period_tail <- switch(
        period,
        month = "за месяц",
        quarter = "за квартал",
        year = "за год"
      )

      summary_mean <- c(paste("Среднее значение", period_tail))
      summary_max <- c(paste("Максимальное значение", period_tail))
      for (param in params) {
        values_num <- data$value_num[data$parameter == param]
        values_num <- values_num[!is.na(values_num)]
        summary_mean <- c(summary_mean, if (length(values_num) > 0) format_measure_value(mean(values_num)) else "")
        summary_max <- c(summary_max, if (length(values_num) > 0) format_measure_value(max(values_num)) else "")
      }

      list(
        ok = TRUE,
        message = NULL,
        period = period,
        bounds = bounds,
        headers = headers,
        units = stats::setNames(c("", unname(units)), headers),
        rows = body_rows,
        summary_mean = summary_mean,
        summary_max = summary_max
      )
    }

    report_dataset <- reactive({
      mode <- if (is.null(input$report_mode) || !nzchar(input$report_mode)) NULL else input$report_mode
      tryCatch(
        build_report_dataset(mode),
        error = function(e) {
          list(
            ok = FALSE,
            message = paste0("Не удалось сформировать отчет: ", conditionMessage(e)),
            period = mode,
            bounds = NULL,
            headers = character(0),
            units = character(0),
            rows = list(),
            summary_mean = character(0),
            summary_max = character(0)
          )
        }
      )
    })

    update_report_period_choices <- function() {
      mode <- if (is.null(input$report_mode) || !nzchar(input$report_mode)) "month" else input$report_mode
      label <- switch(
        mode,
        month = "Месяц отчета",
        quarter = "Квартал отчета",
        year = "Год отчета",
        "Период отчета"
      )

      station <- selected_report_station()
      if (is.null(station)) {
        updateSelectizeInput(
          session,
          "report_period_value",
          label = label,
          choices = character(0),
          selected = character(0),
          server = TRUE
        )
        return(invisible(NULL))
      }

      choices <- build_report_period_choices(mode)
      current_value <- isolate(if (is.null(input$report_period_value)) "" else input$report_period_value)
      selected_value <- if (length(choices) == 0) {
        character(0)
      } else if (current_value %in% unname(choices)) {
        current_value
      } else {
        unname(choices)[1]
      }

      updateSelectizeInput(
        session,
        "report_period_value",
        label = label,
        choices = choices,
        selected = selected_value,
        server = TRUE
      )
    }

    try(refresh_filters(default_filter_range, NULL, NULL, TRUE), silent = TRUE)

    if (!is.null(refresh_signal)) {
      observeEvent(refresh_signal(), {
        try(refresh_filters(current_filter_range(), input$station, input$parameter, isTRUE(input$only_numeric)), silent = TRUE)
      }, ignoreInit = TRUE)
    }

    observeEvent(input$year_from, {
      from_num <- suppressWarnings(as.integer(input$year_from))
      to_num <- suppressWarnings(as.integer(input$year_to))
      if (!is.na(from_num) && !is.na(to_num) && from_num > to_num) {
        updateSelectizeInput(session, "year_to", selected = input$year_from, server = TRUE)
      }
      try(refresh_filters(current_filter_range(), input$station, input$parameter, isTRUE(input$only_numeric)), silent = TRUE)
    }, ignoreInit = TRUE)

    observeEvent(input$year_to, {
      from_num <- suppressWarnings(as.integer(input$year_from))
      to_num <- suppressWarnings(as.integer(input$year_to))
      if (!is.na(from_num) && !is.na(to_num) && to_num < from_num) {
        updateSelectizeInput(session, "year_from", selected = input$year_to, server = TRUE)
      }
      try(refresh_filters(current_filter_range(), input$station, input$parameter, isTRUE(input$only_numeric)), silent = TRUE)
    }, ignoreInit = TRUE)

    observeEvent(input$station, {
      try(refresh_parameter_choices(current_filter_range(), input$station, input$parameter, isTRUE(input$only_numeric)), silent = TRUE)
    }, ignoreInit = TRUE)

    observeEvent(input$only_numeric, {
      try(refresh_filters(current_filter_range(), input$station, input$parameter, isTRUE(input$only_numeric)), silent = TRUE)
    }, ignoreInit = TRUE)

    observeEvent(
      list(input$report_mode, input$station, input$year_from, input$year_to, input$parameter, input$only_numeric),
      {
        try(update_report_period_choices(), silent = TRUE)
      },
      ignoreInit = FALSE
    )

    observeEvent(input$clear, {
      updateSelectizeInput(session, "year_from", selected = default_year_from, server = TRUE)
      updateSelectizeInput(session, "year_to", selected = default_year_to, server = TRUE)
      updateSelectizeInput(session, "parameter", selected = character(0))
      updateCheckboxInput(session, "only_numeric", value = TRUE)
      updateRadioButtons(session, "report_mode", selected = "month")
      try(refresh_filters(default_filter_range, NULL, NULL, TRUE), silent = TRUE)
    })

    output$report_info <- renderUI({
      ds <- report_dataset()
      if (!is.null(ds$message) && nzchar(ds$message)) {
        return(div(class = "eco-inline", ds$message))
      }
      period_end <- ds$bounds$end - 1
      div(
        class = "eco-inline",
        paste0(
          "Станция: «", selected_station_label(),
          "». Период: ", format(ds$bounds$start, "%d.%m.%Y"),
          " - ", format(period_end, "%d.%m.%Y"), "."
        )
      )
    })

    output$posts_table <- renderUI({
      ds <- report_dataset()
      if (!isTRUE(ds$ok)) return(NULL)
      meta <- extract_station_meta()
      if (is.null(meta) || nrow(meta) == 0) {
        return(NULL)
      }

      header_cells <- lapply(names(meta), tags$th)
      value_cells <- lapply(as.list(meta[1, , drop = TRUE]), tags$td)

      tagList(
        div(class = "eco-section-title", "Список постов"),
        tags$table(
          class = "eco-meta-table",
          tags$thead(tags$tr(header_cells)),
          tags$tbody(tags$tr(value_cells))
        )
      )
    })

    output$report_title <- renderUI({
      ds <- report_dataset()
      if (!isTRUE(ds$ok)) return(NULL)
      period_title <- switch(
        ds$period,
        month = "Фактические данные за месяц",
        quarter = "Фактические данные за квартал",
        year = "Фактические данные за год",
        "Фактические данные"
      )
      div(class = "eco-section-title", period_title)
    })

    output$report_period_range <- renderUI({
      ds <- report_dataset()
      if (!isTRUE(ds$ok) || is.null(ds$bounds)) return(NULL)
      period_end <- ds$bounds$end - 1
      div(
        class = "eco-period-badge",
        paste0(
          "Период: ",
          format(ds$bounds$start, "%d.%m.%Y"),
          " - ",
          format(period_end, "%d.%m.%Y")
        )
      )
    })

    output$report_table <- renderUI({
      ds <- report_dataset()
      if (!isTRUE(ds$ok)) return(NULL)

      header_cells <- lapply(ds$headers, tags$th)
      unit_cells <- lapply(ds$headers, function(h) {
        unit_val <- if (h %in% names(ds$units)) ds$units[h] else ""
        unit_val <- unname(unit_val)
        if (is.null(unit_val) || is.na(unit_val)) unit_val <- ""
        tags$th(unit_val)
      })

      body_rows <- lapply(ds$rows, function(row_vals) {
        tags$tr(lapply(row_vals, tags$td))
      })

      summary_rows <- list(
        tags$tr(class = "eco-summary-row", lapply(ds$summary_mean, tags$td)),
        tags$tr(class = "eco-summary-row", lapply(ds$summary_max, tags$td))
      )

      tags$div(
        class = "eco-report-wrap",
        tags$table(
          class = "eco-report-table",
          tags$thead(
            tags$tr(header_cells),
            tags$tr(unit_cells)
          ),
          do.call(tags$tbody, c(body_rows, summary_rows))
        )
      )
    })
  })
}
