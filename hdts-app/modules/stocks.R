# Module for Stock Analysis (Exercise 04)
source('modules/submodules/stocks_analysis.R')

# Stocks Module UI
defineStocksUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidPage(
      h2("Price Analysis"),
      p("Here we analyze the historical series of 4 assets: Apple (AAPL), Microsoft (MSFT), Tesla (TSLA), and Crude Oil (CL_SPOT).
        This module includes the analysis of the characteristics of the series, volatility over time, and the estimation of a DCC model."),
      br(),
      defineStocksAnalysisSubmoduleUI(ns("stocks_analysis"))
    )
  )
}

# Stocks Module Server  
defineStocksServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    # Path to the exercise 04 CSV file
    csv_file_path <- "./data/exercise_04.csv"
    
    defineStocksAnalysisSubmoduleServer("stocks_analysis", input_file = csv_file_path)
  })
}