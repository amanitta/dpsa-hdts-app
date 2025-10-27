# VAR Impulse Response Functions Submodule
# Implements IRF analysis for VAR models

# VAR Impulse Response UI (Simplified)
defineVARImpulseResponseUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(4,
        h4("IRF Parameters"),
        uiOutput(ns("impulse_variable_select")),
        uiOutput(ns("response_variable_select")),
        numericInput(ns("n_ahead"), "Forecast Horizon:", 
                    value = 8, min = 1, max = 20, step = 1),
        
        br(),
        actionButton(ns("compute_irf"), "Compute IRF", 
                    class = "btn-info", style = "width: 100%;")
      ),
      column(8,
        h4("Impulse Response Functions - Classical vs Bayesian"),
        plotlyOutput(ns("irf_comparison_plot"))
      )
    )
  )
}

# VAR Impulse Response Server (Simplified)
defineVARImpulseResponseServer <- function(id, var_data_reactive, values) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Simple reactive values
    irf_results <- reactiveValues(
      classical_irf = NULL,
      bayesian_irf = NULL
    )
    
    # Variable selection UIs
    output$impulse_variable_select <- renderUI({
      req(var_data_reactive())
      
      # Get variable names from pre-processed data
      var_cols <- names(var_data_reactive())
      
      selectInput(ns("impulse_var"), "Impulse Variable:",
                 choices = var_cols,
                 selected = var_cols[length(var_cols)])  # Default to last variable
    })
    
    output$response_variable_select <- renderUI({
      req(var_data_reactive())
      
      # Get variable names from pre-processed data
      var_cols <- names(var_data_reactive())
      
      selectInput(ns("response_var"), "Response Variable:",
                 choices = var_cols,
                 selected = var_cols[1])  # Default to first variable
    })
    
    # Compute Impulse Response Functions (Both Classical and Bayesian)
    observeEvent(input$compute_irf, {
      req(input$impulse_var, input$response_var, input$n_ahead)
      
      showNotification("Computing Impulse Response Functions...", type = "message")
      
      tryCatch({
        # Classical IRF (if classical model exists)
        if (!is.null(values$classical_var_model)) {
          classical_irf <- vars::irf(values$classical_var_model, 
                                   impulse = input$impulse_var,
                                   response = input$response_var,
                                   n.ahead = input$n_ahead)
          irf_results$classical_irf <- classical_irf
        }
        
        # Bayesian IRF (if Bayesian model exists)
        if (!is.null(values$bayesian_var_model)) {
          bayesian_irf <- bvartools::irf(values$bayesian_var_model, 
                                       impulse = input$impulse_var,
                                       response = input$response_var,
                                       n.ahead = input$n_ahead)
          irf_results$bayesian_irf <- bayesian_irf
        }
        
        showNotification("IRF computation completed!", type = "message")
        
      }, error = function(e) {
        showNotification(paste("Error computing IRF:", e$message), type = "error")
        cat("IRF Error:", e$message, "\n")
      })
    })
    
    # IRF Comparison Plot (Classical vs Bayesian)
    output$irf_comparison_plot <- renderPlotly({
      req(input$impulse_var, input$response_var)
      
      tryCatch({
        p <- plot_ly()
        
        # Add Classical IRF if available
        if (!is.null(irf_results$classical_irf)) {
          irf_key <- paste(input$impulse_var, input$response_var, sep = ".")
          classical_values <- irf_results$classical_irf$irf[[irf_key]]
          periods <- 0:(length(classical_values) - 1)
          
          p <- p %>% add_lines(
            x = periods, 
            y = classical_values,
            name = "Classical VAR",
            line = list(color = "#e74c3c", width = 3)
          )
        }
        
        # Add Bayesian IRF if available
        if (!is.null(irf_results$bayesian_irf)) {
          bayesian_values <- as.numeric(irf_results$bayesian_irf)
          periods <- 0:(length(bayesian_values) - 1)
          
          p <- p %>% add_lines(
            x = periods, 
            y = bayesian_values,
            name = "Bayesian VAR",
            line = list(color = "#3498db", width = 3)
          )
        }
        
        # Add zero line
        if (!is.null(irf_results$classical_irf) || !is.null(irf_results$bayesian_irf)) {
          max_periods <- 0
          if (!is.null(irf_results$classical_irf)) {
            irf_key <- paste(input$impulse_var, input$response_var, sep = ".")
            max_periods <- max(max_periods, length(irf_results$classical_irf$irf[[irf_key]]) - 1)
          }
          if (!is.null(irf_results$bayesian_irf)) {
            max_periods <- max(max_periods, length(irf_results$bayesian_irf) - 1)
          }
          
          p <- p %>% add_lines(
            x = c(0, max_periods), 
            y = c(0, 0),
            line = list(color = "gray", dash = "dash", width = 1),
            showlegend = FALSE,
            hoverinfo = "skip"
          )
        }
        
        # Layout
        p <- p %>% layout(
          title = list(
            text = paste("IRF Comparison:", input$impulse_var, "→", input$response_var), 
            font = list(color = "white", size = 16)
          ),
          xaxis = list(title = "Periods", color = "white", gridcolor = "gray"),
          yaxis = list(title = "Response", color = "white", gridcolor = "gray"),
          plot_bgcolor = "#1e1e1e",
          paper_bgcolor = "#1e1e1e",
          font = list(color = "white"),
          legend = list(
            x = 0.7, y = 0.95,
            bgcolor = "rgba(0,0,0,0.3)",
            font = list(color = "white")
          )
        )
        
        p
        
      }, error = function(e) {
        plot_ly() %>% 
          layout(
            title = paste("Error creating IRF plot:", e$message),
            plot_bgcolor = "#1e1e1e", 
            paper_bgcolor = "#1e1e1e"
          )
      })
    })
  })
}