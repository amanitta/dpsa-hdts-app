# VAR Analysis Module
# Module for Vector Autoregression analysis using FRED series

# Source submodules
source('modules/submodules/var_order_selection.R')
source('modules/submodules/var_classical_estimation.R')
source('modules/submodules/var_bayesian_estimation.R')
source('modules/submodules/var_impulse_response.R')

# VAR Analysis Module UI
defineVARAnalysisUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidPage(
      h2("Vector Autoregression (VAR) Analysis"),
      p("This module performs comprehensive VAR analysis using the data selected and processed in the FRED-QD Series tab. 
        Make sure to select your desired series and date range in the Series tab first."),
      
      br(),
      
      # Data Status and Preview
      fluidRow(
        column(6,
          h4("Data Status"),
          verbatimTextOutput(ns("data_status_text")),
          br(),
          h4("Selected Data Preview"),
          DT::dataTableOutput(ns("data_preview_table"))
        )
      ),
      
      hr(),
      
      # Analysis Tabs
      tabsetPanel(
        id = ns("var_tabs"),
        
        # Order Selection Tab
        tabPanel("Order Selection",
          br(),
          defineVAROrderSelectionUI(ns("order_selection"))
        ),
        
        # Classical Estimation Tab  
        tabPanel("Classical VAR (MLE/OLS)",
          br(),
          defineVARClassicalEstimationUI(ns("classical_estimation"))
        ),
        
        # Bayesian Estimation Tab
        tabPanel("Bayesian VAR (Minnesota Priors)",
          br(),
          defineVARBayesianEstimationUI(ns("bayesian_estimation"))
        ),
        
        # Impulse Response Functions Tab
        tabPanel("Impulse Response Functions",
          br(),
          defineVARImpulseResponseUI(ns("impulse_response"))
        )
      )
    )
  )
}

# VAR Analysis Module Server
defineVARAnalysisServer <- function(id, series_filtered_data) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Reactive values to store VAR results
    values <- reactiveValues(
      var_data = NULL,
      optimal_order = NULL
    )
    
    # Use filtered data from series module
    var_ready_data <- reactive({
      req(series_filtered_data())
      
      tryCatch({
        series_result <- series_filtered_data()
        
        # Extract filtered data and selected series info
        if (is.list(series_result)) {
          data <- series_result$filtered_data()
          selected_series <- series_result$selected_series()
        } else {
          data <- series_result
          selected_series <- NULL
        }
        
        # Ensure we have a proper data frame
        if (is.null(data) || nrow(data) < 10) {
          return(NULL)
        }
        
        # If no selected series info available, use all numeric columns except date
        if (is.null(selected_series) || length(selected_series) == 0) {
          var_cols <- names(data)[names(data) != "date"]
        } else {
          # Use only the selected series from the series tab
          var_cols <- selected_series[selected_series %in% names(data)]
          if (length(var_cols) == 0) {
            showNotification("Selected series not found in data", type = "warning")
            return(NULL)
          }
        }
        
        # Extract only selected series data
        var_data <- data[, var_cols, drop = FALSE]
        
        # Remove rows with any NA values
        var_data <- var_data[complete.cases(var_data), ]
        
        if (nrow(var_data) < 10) {
          showNotification("Insufficient data points for VAR analysis", type = "warning")
          return(NULL)
        }
        
        if (ncol(var_data) < 2) {
          showNotification("VAR analysis requires at least 2 variables. Please select more series in the FRED-QD Series tab.", type = "warning")
          return(NULL)
        }
        
        # Store dates and selected series info for plotting
        complete_rows <- complete.cases(data[, var_cols, drop = FALSE])
        values$dates <- data$date[complete_rows]
        values$var_data <- var_data
        values$selected_series <- var_cols
        
        return(var_data)
        
      }, error = function(e) {
        showNotification(paste("Error preparing VAR data:", e$message), type = "error")
        return(NULL)
      })
    })
    
    # Data Status Text
    output$data_status_text <- renderText({
      data <- var_ready_data()
      
      if (is.null(data)) {
        "No data available. Please:\n1. Go to FRED-QD Series tab\n2. Select 2+ series to plot\n3. Choose date range\n4. Return to this tab for VAR analysis"
      } else {
        paste0(
          "Data Status: Ready for VAR Analysis\n",
          "Selected Variables: ", ncol(data), "\n",
          "Observations: ", nrow(data), "\n",
          "Series: ", paste(names(data), collapse = ", "), "\n\n",
          "Note: Using only the series selected in 'Select series to plot' from Series tab."
        )
      }
    })
    
    # Data Preview Table
    output$data_preview_table <- DT::renderDataTable({
      req(var_ready_data())
      
      data <- var_ready_data()
      # Show last 10 observations
      preview_data <- tail(data, 10)
      
      DT::datatable(preview_data,
                    options = list(
                      pageLength = 10,
                      scrollX = TRUE,
                      dom = 't'
                    ),
                    rownames = FALSE) %>%
        DT::formatRound(columns = names(preview_data), digits = 4) # %>%
        # DT::formatStyle(columns = names(preview_data), 
        #                backgroundColor = "#2c3e50", 
        #                color = "white")
    })
    
    # Call submodules with shared data
    defineVAROrderSelectionServer("order_selection", var_ready_data, values)
    defineVARClassicalEstimationServer("classical_estimation", var_ready_data, values)  
    defineVARBayesianEstimationServer("bayesian_estimation", var_ready_data, values)
    defineVARImpulseResponseServer("impulse_response", var_ready_data, values)
  })
}