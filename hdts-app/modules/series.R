# Module for Economic Series Analysis
source('modules/submodules/series_select.R')

# Series Module UI
defineSeriesUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidPage(
      h2("Economic Data Series Analysis"),
      p("This tool allows you to explore economic time series data from FRED-QD. 
        You can select multiple series to plot, choose date ranges, and view both 
        original and transformed data."),
      br(),
      defineSeriesSelectSubmoduleUI(ns("series_select"))
    )
  )
}

# Series Module Server  
defineSeriesServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    # Path to the FRED-QD CSV file
    csv_file_path <- "./data/2025-08-QD.csv"

    # Call the series select submodule and return its filtered data
    series_data <- defineSeriesSelectSubmoduleServer("series_select", input_file = csv_file_path, default_series = c("PCESVx", "DPIC96", "USEPUINDXM"))
    
    # Return the filtered data for use by other modules
    return(series_data)
  })
}