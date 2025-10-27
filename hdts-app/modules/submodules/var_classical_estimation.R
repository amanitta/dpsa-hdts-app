# VAR Classical Estimation Submodule  
# Implements Maximum Likelihood/OLS estimation for VAR models

# VAR Classical Estimation UI
defineVARClassicalEstimationUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(4,
        h4("Estimation Parameters"),
        numericInput(ns("var_order"), "VAR Order:", 
                    value = 3, min = 1, max = 10, step = 1),
        radioButtons(ns("var_type"), "VAR Type:",
                    choices = c("None" = "none",
                               "Constant" = "const", 
                               "Trend" = "trend",
                               "Both" = "both"),
                    selected = "const"),
        br(),
        actionButton(ns("run_classical_var"), "Estimate Classical VAR", 
                    class = "btn-primary", style = "width: 100%;"),
        br(), br(),
        h4("Model Information"),
        verbatimTextOutput(ns("model_summary"))
      ),
      column(8,
        h4("Coefficient Estimates"),
        DT::dataTableOutput(ns("coefficients_table"))
      )
    ),
    
    br(),
    
    fluidRow(
      column(12,
        h4("Residual Analysis"),
        plotlyOutput(ns("residuals_plot")),
        br(),
        h4("Residual ACF Analysis"),
        plotlyOutput(ns("residual_acf_plot"))
      )
    )
  )
}

# VAR Classical Estimation Server
defineVARClassicalEstimationServer <- function(id, var_data_reactive, values) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Reactive values for classical VAR results
    classical_results <- reactiveValues(
      var_model = NULL,
      mts_model = NULL,
      coefficients = NULL,
      residuals = NULL,
      fitted_values = NULL,
      diagnostics = NULL
    )
    
    # Update VAR order when optimal order is determined
    observe({
      req(values$optimal_order)
      updateNumericInput(session, "var_order", value = values$optimal_order)
    })
    
    # Run Classical VAR Estimation
    observeEvent(input$run_classical_var, {
      req(var_data_reactive(), input$var_order)
      
      showNotification("Running Classical VAR estimation...", type = "message")
      
      tryCatch({
        # Get pre-processed data (already cleaned and ready for VAR analysis)
        z <- var_data_reactive()
        
        if (is.null(z) || nrow(z) < input$var_order * ncol(z) + 10) {
          showNotification("Insufficient data for VAR estimation with this order", type = "error")
          return()
        }
        
        # Estimate VAR using vars package (MLE/OLS)
        var_model <- vars::VAR(z, p = input$var_order, type = input$var_type)
        
        # Also estimate using MTS package for comparison
        z_matrix <- as.matrix(z)
        mts_model <- MTS::VAR(z_matrix, p = input$var_order)
        
        # Store results
        classical_results$var_model <- var_model
        classical_results$mts_model <- mts_model
        classical_results$residuals <- residuals(var_model)
        classical_results$fitted_values <- fitted(var_model)
        
        # Extract coefficients 
        coef_summary <- summary(var_model)
        
        # Create coefficient table
        coef_list <- list()
        for (eq_name in names(coef_summary$varresult)) {
          eq_coef <- coef_summary$varresult[[eq_name]]$coefficients
          coef_df <- data.frame(
            Equation = eq_name,
            Variable = rownames(eq_coef),
            Estimate = eq_coef[, "Estimate"],
            Std_Error = eq_coef[, "Std. Error"],
            t_value = eq_coef[, "t value"],
            p_value = eq_coef[, "Pr(>|t|)"],
            Significant = ifelse(eq_coef[, "Pr(>|t|)"] < 0.05, "Yes", "No")
          )
          coef_list[[eq_name]] <- coef_df
        }
        classical_results$coefficients <- do.call(rbind, coef_list)
        
        # Model diagnostics
        diagnostics <- list()
        for (eq_name in names(coef_summary$varresult)) {
          eq_summary <- coef_summary$varresult[[eq_name]]
          diagnostics[[eq_name]] <- data.frame(
            Equation = eq_name,
            R_squared = eq_summary$r.squared,
            Adj_R_squared = eq_summary$adj.r.squared,
            F_statistic = eq_summary$fstatistic[1],
            F_p_value = pf(eq_summary$fstatistic[1], 
                          eq_summary$fstatistic[2], 
                          eq_summary$fstatistic[3], 
                          lower.tail = FALSE)
          )
        }
        classical_results$diagnostics <- do.call(rbind, diagnostics)
        
        # Store in global values for other modules
        values$classical_var_model <- var_model
        
        showNotification("Classical VAR estimation completed successfully!", type = "message")
        
      }, error = function(e) {
        showNotification(paste("Error in VAR estimation:", e$message), type = "error")
      })
    })
    
    # Model Summary Text
    output$model_summary <- renderText({
      req(classical_results$var_model)
      
      model <- classical_results$var_model
      
      paste0(
        "VAR Model Summary\n",
        "=================\n",
        "Order: ", model$p, "\n",
        "Variables: ", paste(model$varnames, collapse = ", "), "\n",
        "Observations: ", model$obs, "\n", 
        "Type: ", model$type, "\n",
        "Total Parameters: ", model$totobs, "\n\n",
        "Log Likelihood: ", round(logLik(model), 4), "\n",
        "AIC: ", round(AIC(model), 4), "\n",
        "BIC: ", round(BIC(model), 4)
      )
    })
    
    # Coefficients Table
    output$coefficients_table <- DT::renderDataTable({
      req(classical_results$coefficients)
      
      coef_data <- classical_results$coefficients
      
      DT::datatable(coef_data,
                    options = list(
                      pageLength = 15,
                      scrollX = TRUE,
                      scrollY = "400px"
                    ),
                    rownames = FALSE) %>%
        DT::formatRound(columns = c("Estimate", "Std_Error", "t_value", "p_value"), digits = 4) %>%
        DT::formatStyle(columns = names(coef_data), 
                       backgroundColor = "#2c3e50", 
                       color = "white") %>%
        DT::formatStyle("Significant",
                       backgroundColor = DT::styleEqual("Yes", "#27ae60"),
                       color = "white") %>%
        DT::formatStyle("p_value",
                       backgroundColor = DT::styleInterval(0.05, c("#e74c3c", "#95a5a6")),
                       color = "white")
    })
    
    # Residuals Plot
    output$residuals_plot <- renderPlotly({
      req(classical_results$residuals, values$dates)
      
      residuals_data <- classical_results$residuals
      
      # Get corresponding dates for residuals (VAR estimation uses lagged data)
      # Residuals start from (p+1)th observation where p is VAR order
      var_order <- input$var_order
      residual_dates <- values$dates[(var_order + 1):length(values$dates)]
      
      # Ensure we have the right number of dates
      if (length(residual_dates) != nrow(residuals_data)) {
        residual_dates <- values$dates[1:nrow(residuals_data)]
      }
      
      # Create a data frame for plotting with proper dates
      residuals_df <- data.frame(
        date = residual_dates,
        residuals_data
      )
      
      # Create time series plot using utils function
      var_names <- colnames(residuals_data)

      p <- create_time_series_plot(
        data = residuals_df,
        x_col = "date",
        y_cols = var_names,
        title = "VAR Model Residuals",
        subtitle = paste("Order:", input$var_order),
        yaxis_title = "Residuals",
        xaxis_title = "Date"
      )
      
      # Add horizontal line at zero using add_lines instead of add_hline
      p <- p %>% add_lines(
        x = c(min(residual_dates), max(residual_dates)),
        y = c(0, 0),
        line = list(color = "gray", dash = "dash", width = 1),
        showlegend = FALSE,
        hoverinfo = "skip"
      )
      
      p
    })
    
    # Residual ACF Plot
    output$residual_acf_plot <- renderPlotly({
      req(classical_results$residuals)
      
      residuals_data <- classical_results$residuals
      var_names <- colnames(residuals_data)
      n_vars <- ncol(residuals_data)
      
      if (n_vars == 1) {
        # Single series - use utils function directly
        series <- residuals_data[, 1]
        p <- create_acf_pacf_plot(
          series = series,
          lags = 20,
          ci = 0.95,
          plot_type = "ACF",
          title = paste("Residual ACF:", var_names[1]),
          subtitle = paste("VAR Order:", input$var_order),
          yaxis_title = "Autocorrelation",
          xaxis_title = "Lag"
        )
        
      } else {
        # Multiple series - create separate subplots using utils function
        subplot_list <- list()
        
        for (i in 1:n_vars) {
          var_name <- var_names[i]
          series <- residuals_data[, i]
          
          # Create individual ACF plot using utils function
          subplot_list[[i]] <- create_acf_pacf_plot(
            series = series,
            lags = 20,
            ci = 0.95,
            plot_type = "ACF",
            title = paste("Residual ACF:", var_name),
            subtitle = "",
            yaxis_title = if (i == 1) "Autocorrelation" else "",
            xaxis_title = "Lag"
          )
        }
        
        # Create subplot with shared y-axis and proper spacing
        p <- subplot(
          subplot_list,
          nrows = 1,
          shareY = TRUE,
          titleX = TRUE,
          titleY = TRUE,
          margin = 0.05
        ) %>%
        layout(
          title = list(
            text = paste("Residual Autocorrelation Functions - VAR Order:", input$var_order),
            font = list(color = "white", size = 16),
            x = 0.5,
            xanchor = "center"
          ),
          plot_bgcolor = "#1e1e1e",
          paper_bgcolor = "#1e1e1e",
          font = list(color = "white"),
          showlegend = FALSE,
          margin = list(t = 80, b = 60, l = 60, r = 40)
        )
      }
      
      p
    })

  })
}