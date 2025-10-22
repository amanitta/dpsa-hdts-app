addResourcePath(prefix = 'www', directoryPath = './www')

# Define UI for the Shiny app
ui <- dashboardPage(
  dashboardHeader(title = "HDTS Dashboard"),
  dashboardSidebar(
    sidebarMenu(
      menuItem("Home", tabName = "home", icon = icon("home")),
      menuItem("Series", tabName = "series", icon = icon("chart-line")),
      menuItem("Stocks", tabName = "stocks", icon = icon("dollar-sign")),
      menuItem("Unemployment", tabName = "unemployment", icon = icon("users"))
    )
  ),
  dashboardBody(
    # Load CSS and favicon from www folder
    tags$head(
      tags$link(rel = "stylesheet", type = "text/css", href = "www/app_styles.css"),
      tags$link(rel = "shortcut icon", type = "image/x-icon", href = "www/bi_favicon.ico"),
      tags$link(rel = "icon", type = "image/x-icon", href = "www/bi_favicon.ico")
    ),
    tabItems(
      tabItem(tabName = "home", h2("Home"), defineHomeUI("home")),
      tabItem(tabName = "series", defineSeriesUI("series")),
      tabItem(tabName = "stocks", defineStocksUI("stocks")),
      tabItem(tabName = "unemployment", defineUnemploymentUI("unemployment"))
    )
  )
)