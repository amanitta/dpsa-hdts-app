addResourcePath(prefix = 'www', directoryPath = './www')

# Define UI for the Shiny app
ui <- dashboardPage(
  dashboardHeader(title = "HDTS Dashboard"),
  dashboardSidebar(
    sidebarMenu(
      menuItem("Home", tabName = "home", icon = icon("home")),
      menuItem("FRED-QD Series", tabName = "series", icon = icon("chart-line")),
      menuItem("VAR Analysis", tabName = "var_analysis", icon = icon("project-diagram")),
      menuItem("Unemployment", tabName = "unemployment", icon = icon("users")),
      menuItem("Market Prices", tabName = "stocks", icon = icon("dollar-sign"))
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
      tabItem(tabName = "var_analysis", defineVARAnalysisUI("var_analysis")),
      tabItem(tabName = "unemployment", defineUnemploymentUI("unemployment")),
      tabItem(tabName = "stocks", defineStocksUI("stocks"))
    )
  )
)