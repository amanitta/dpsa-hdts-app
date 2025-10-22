# Module for Stock Analysis (Exercise 04)
source('modules/submodules/stocks_analysis.R')

# Stocks Module UI
defineStocksUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidPage(
      h2("Stock Analysis - Exercise 04"),
      p("Analisi delle serie storiche di 4 titoli azionari: Apple (AAPL), Microsoft (MSFT), Tesla (TSLA) e Crude Oil (CL_SPOT).
        Questo modulo include l'analisi delle caratteristiche delle serie, la volatilità nel tempo e la stima di un modello DCC."),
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