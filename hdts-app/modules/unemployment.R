# Module for Unemployment Analysis using Stock and Watson Diffusion Index
source('modules/submodules/unemployment_plots.R')
source('modules/submodules/unemployment_forecast.R')

# Unemployment Module UI
defineUnemploymentUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidPage(
      h2("Unemployment Analysis with Stock and Watson Diffusion Index"),
      p("This tool analyzes unemployment data using the Stock and Watson diffusion index methodology. 
        It provides unemployment rate visualization and forecasting capabilities with configurable 
        diffusion indices."),
      br(),
      
      tabsetPanel(
        id = ns("main_tabs"),
        
        # Unemployment Rates Tab
        tabPanel("Unemployment Rates", 
          value = "plots",
          defineUnemploymentPlotsUI(ns("unemployment_plots"))
        ),
        
        # Forecasting Tab
        tabPanel("Diffusion Index Forecasting", 
          value = "forecast",
          br(),
          div(
            style = "background-color: #f8f9fa; padding: 10px; border-radius: 5px; margin-bottom: 15px;",
            p(strong("Note:"), " First differences are recommended for diffusion index analysis as they are typically stationary and better suited for forecasting unemployment rate changes.", 
              style = "margin: 0; color: #495057;")
          ),
          defineUnemploymentForecastUI(ns("unemployment_forecast"))
        )
      )
    )
  )
}

# Unemployment Module Server  
defineUnemploymentServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    # Path to the unemployment data file
    unemployment_file_path <- "./data/m-unempstatesAdj.txt"
    
    defineUnemploymentPlotsServer("unemployment_plots", input_file = unemployment_file_path)
    defineUnemploymentForecastServer("unemployment_forecast", input_file = unemployment_file_path)
  })
}
