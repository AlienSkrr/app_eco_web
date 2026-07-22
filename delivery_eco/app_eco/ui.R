library(shiny)
library(shinydashboard)

source("eco_tab.R", local = TRUE)

app_css <- "
body,
.wrapper,
.content-wrapper,
.right-side {
  font-family: 'Manrope', sans-serif;
  background:
    radial-gradient(circle at top left, rgba(37, 117, 252, 0.06), transparent 18%),
    linear-gradient(180deg, #edf4f7 0%, #f7fafc 100%);
}

.skin-blue .main-header .logo {
  background: linear-gradient(135deg, #16526b 0%, #1f8a62 100%);
  color: #ffffff;
  font-weight: 700;
  letter-spacing: 0.02em;
  border-bottom: 0;
  height: 56px;
  line-height: 56px;
  position: relative;
  z-index: 1001;
}

.skin-blue .main-header .navbar {
  background: linear-gradient(135deg, #2f7faa 0%, #35a272 100%);
  box-shadow: 0 12px 28px rgba(17, 42, 60, 0.12);
  min-height: 56px;
}

.skin-blue .main-sidebar {
  background: linear-gradient(180deg, #162b38 0%, #1b3645 100%);
  padding-top: 56px;
}

.skin-blue .main-header .navbar .sidebar-toggle {
  height: 56px;
  padding: 18px 18px;
}

.skin-blue .sidebar-menu > li > a {
  color: #deebf1;
  font-weight: 600;
  border-left: 3px solid transparent;
  padding: 13px 18px;
}

.skin-blue .sidebar-menu > li.active > a,
.skin-blue .sidebar-menu > li:hover > a {
  background: rgba(255, 255, 255, 0.08);
  color: #ffffff;
  border-left-color: #62c798;
}

.skin-blue .sidebar-menu > li > .treeview-menu {
  background: transparent;
}

.content-wrapper,
.right-side {
  min-height: 100vh;
}

.content {
  padding: 24px;
}

.tab-pane > h2,
.tab-item > h2,
.content h2 {
  color: #173042;
  font-weight: 700;
}

.box,
.small-box {
  border-radius: 18px;
  border: 1px solid rgba(215, 227, 234, 0.9);
  box-shadow: 0 16px 36px rgba(19, 40, 59, 0.08);
}
"

app_ui <- dashboardPage(
  dashboardHeader(
    title = "Эко",
    titleWidth = 240
  ),
  dashboardSidebar(
    width = 240,
    sidebarMenu(
      menuItem("Данные", tabName = "eco_data", icon = icon("leaf")),
      menuItem("Админ", tabName = "admin", icon = icon("lock"))
    )
  ),
  dashboardBody(
    tags$head(
      tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
      tags$link(rel = "preconnect", href = "https://fonts.gstatic.com", crossorigin = "anonymous"),
      tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/css2?family=Manrope:wght@400;500;600;700;800&display=swap"),
      tags$style(HTML(app_css))
    ),
    tabItems(
      ecoTabItemUI("eco", tab_name = "eco_data", title = "Экологические данные"),
      tabItem(
        tabName = "admin",
        h2("Админ"),
        uiOutput("admin_ui")
      )
    )
  )
)

ui <- app_ui
