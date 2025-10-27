# Unemployment Forecasting Submodule using Stock and Watson Diffusion Index
library(DT)

# Unemployment Forecast Submodule UI
defineUnemploymentForecastUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(3,
        h4("State Selection"),
        uiOutput(ns("target_state_select"))
      ),
      column(3,
        h4("Forecast Parameters"),
        radioButtons(ns("analysis_data_type"), 
                    "Data for Analysis:",
                    choices = c("Levels" = "levels",
                               "First Differences" = "first_diff"),
                    selected = "first_diff"),
        numericInput(ns("max_indices"), "Maximum Number of Indices:", 
                    value = 250, min = 1, max = 500, step = 1),
        numericInput(ns("n_lag"), "Number of Lags:", 
                    value = 2, min = 1, max = 10, step = 1)
      ),
      column(3,
        h4("Simulation Settings"),
        numericInput(ns("train_ratio"), "Training Data Ratio:", 
                    value = 0.8, min = 0.6, max = 0.9, step = 0.05)
      ),
      column(3,
        h4("Actions"),
        br(),
        actionButton(ns("run_forecast"), "Run Forecasting Analysis", 
                    class = "btn-primary", style = "width: 100%;")
      )
    ),
        
    br(),
    
    tabsetPanel(
      id = ns("forecast_tabs"),
      
      # Forecast Error Analysis Tab
      tabPanel("Forecast Error Analysis",
        br(),
        fluidRow(
          column(12,
            h4("Forecast Error vs Number of Indices"),
            plotlyOutput(ns("error_plot"))
          )),
        fluidRow(
          column(6,
            h4("Optimal Number of Indices"),
            verbatimTextOutput(ns("optimal_indices_text"))
          ),
          column(6,
            h4("Best Model Performance"),
            DT::dataTableOutput(ns("best_model_table"))
          )
        )
      ),
      
      # Diffusion Indices Tab
      tabPanel("Diffusion Indices Visualization",
        br(),
        fluidRow(
          column(4,
            h4("Index Selection"),
            uiOutput(ns("index_select"))
          ),
          column(8,
            h4("Selected Diffusion Indices"),
            plotlyOutput(ns("indices_plot"))
          )
        )
      )
      
      # # Forecast Results Tab
      # tabPanel("Forecast Results",
      #   br(),
      #   fluidRow(
      #     column(6,
      #       h4("Out-of-Sample Forecast"),
      #       plotlyOutput(ns("forecast_plot"))
      #     ),
      #     column(6,
      #       h4("Forecast Accuracy Metrics"),
      #       DT::dataTableOutput(ns("accuracy_table"))
      #     )
      #   ),
      #   br(),
      #   fluidRow(
      #     column(12,
      #       h4("Residual Analysis"),
      #       plotlyOutput(ns("residual_plot"))
      #     )
      #   )
      # )
    )
  )
}

# Unemployment Forecast Submodule Server
defineUnemploymentForecastServer <- function(id, input_file) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Reactive values to store results
    values <- reactiveValues(
      forecast_results = NULL,
      diffusion_indices = NULL,
      optimal_num_indices = NULL,
      lags = NULL,
      error_by_indices = NULL
    )
    
    # Load unemployment data
    unemployment_data <- reactive({
      req(input_file)

      if (!file.exists(input_file)) {
        return(NULL)
      }
      
      # Read the data
      tryCatch({
        data <- read.table(input_file, header = TRUE)
        
        # Create date sequence (assuming monthly data starting from 1976)
        start_date <- as.Date("1976-01-01")
        date_series <- seq(start_date, by = "month", length.out = nrow(data))
        data_lev <- cbind(data.frame(date = date_series), data)
     
        # Calculate first differences
        first_diff <- diffM(data)
        data_diff <- cbind(data.frame(date = date_series[-1]), first_diff)

        if (input$analysis_data_type == "first_diff") {
          return(data_diff)
        } else if (input$analysis_data_type == "levels") {
          return(data_lev)
        }
      }, error = function(e) {
        showNotification(paste("Error reading unemployment data:", e$message), type = "error")
        return(NULL)
      })
    })
    
    # Create target state selection UI
    output$target_state_select <- renderUI({
      req(unemployment_data())
      
      states <- colnames(unemployment_data())[-1]
      
      shinyWidgets::pickerInput(
        ns("selected_states"),
        "Select States for Forecasting:",
        choices = setNames(states, states),
        selected = if (!is.null(input$selected_states)) input$selected_states else "CA",
        multiple = FALSE,
        options = list(
          `actions-box` = FALSE,  # Add "Select All" and "Deselect All" buttons
          `live-search` = TRUE   # Enable search functionality
        )
      )
    })
    
    # Main forecasting analysis
    sw_result <- observeEvent(input$run_forecast, {
      cat("Button clicked! Event triggered.\n")      
      req(unemployment_data(), input$selected_states, input$max_indices, 
          input$n_lag, input$train_ratio)

      cat("All requirements met. Running forecasting analysis...\n")
      showNotification("Starting forecasting analysis...", type = "message")
      
      # Run forecasting analysis in background
      data <- unemployment_data()[, -1]  # Remove date column
      target_col <- input$selected_states

      y <- data[[target_col]][(input$n_lag + 1):(nrow(data))]
      x <- data[input$n_lag:(nrow(data) - 1),]
      if (input$n_lag > 1) {
        for (i in 1:(input$n_lag - 1)) {
          x <- cbind(x, data[(input$n_lag - i):(nrow(data) - i - 1), ])
        }
      }

      tryCatch({
        # Split into training and testing sets
        n_obs <- length(y)
        train_size <- floor(n_obs * input$train_ratio)
        
        # Store results for different numbers of indices
        runs <- list()
        mse_results <- numeric()
        
        # Test different numbers of diffusion indices
        index_range <- seq(1, min(input$max_indices, ncol(x)), by = 1)
        
        showNotification("Running forecasts for different numbers of indices...", type = "message")
        
        for (i in seq_along(index_range)) {
          n_indices <- index_range[i]
          
          cat("Running forecast with", n_indices, "indices...\n")
          result <- SWfore(y, x, train_size, n_indices)
          runs[[i]] <- result
          mse_results[i] <- result$MSE
          
          print(paste("Completed run", i, "with", n_indices, "indices, MSE =", result$MSE))
        }
        
        # Store results in reactive values
        values$forecast_results <- runs
        values$error_by_indices <- data.frame(
          n_indices = index_range,
          MSE = mse_results
        )
        
        # Find optimal number of indices
        optimal_idx <- which.min(mse_results)
        values$lags <- input$n_lag
        values$optimal_num_indices <- index_range[optimal_idx]
        values$best_model <- runs[[optimal_idx]]
        values$diffusion_indices <- runs[[optimal_idx]]$DFindex
        
        # Store data for plotting
        values$y_data <- y
        values$x_data <- x
        values$train_size <- train_size
        values$target_col <- target_col
        values$date_data <- unemployment_data()$date
        
        showNotification(paste("Analysis completed! Optimal number of indices:", values$optimal_num_indices), 
                        type = "message")
        
      }, error = function(e) {
        showNotification(paste("Error during forecasting:", e$message), type = "error")
      })
    })
    
    # Forecast Error Plot
    output$error_plot <- renderPlotly({
      req(values$error_by_indices)
      
      df <- values$error_by_indices
      
      p <- plot_ly(data = df, x = ~n_indices, y = ~MSE, type = 'scatter', mode = 'lines+markers',
                   line = list(color = '#3498db', width = 1), name='MSE',
                   marker = list(color = '#3498db', size = 4)) %>%
        add_markers(x = values$optimal_num_indices, 
                   y = df$MSE[df$n_indices == values$optimal_num_indices],
                   marker = list(color = 'red', size = 8, symbol = 'diamond'),
                   name = paste('Optimal:', values$optimal_num_indices, 'indices'))
        
      get_plotly_theme(p, title = "Forecast Error vs Number of Indices",
                xaxis_title = "Number of Indices", yaxis_title = "Mean Squared Error"
      )
    })
    
    # Optimal Indices Text
    output$optimal_indices_text <- renderText({
      req(values$optimal_num_indices, values$best_model)
      
      paste0(
        "Lags: ", paste(values$lags), "\n",
        "Optimal Number of Indices: ", values$optimal_num_indices, "\n",
        "Minimum MSE: ", round(values$best_model$MSE, 4), "\n",
        "Target Variable: ", values$target_col
      )
    })
    
    # Best Model Table
    output$best_model_table <- DT::renderDataTable({
      req(values$best_model, values$optimal_num_indices)
      
      model <- values$best_model
      
      # Create performance metrics table
      metrics_df <- data.frame(
        Metric = c("Number of Indices", "Mean Squared Error", "Root MSE", 
                   "Training Size", "Test Size"),
        Value = c(values$optimal_num_indices,
                  round(model$MSE, 4),
                  round(sqrt(model$MSE), 4),
                  values$train_size,
                  length(values$y_data) - values$train_size)
      )
      
      DT::datatable(metrics_df, 
                    options = list(dom = 't', pageLength = 10),
                    rownames = FALSE) #%>%
        # DT::formatStyle(columns = c(1, 2), backgroundColor = "#2c3e50", color = "white")
    })
    
    # Index Selection UI for visualization
    output$index_select <- renderUI({
      req(values$diffusion_indices)
      
      n_indices <- ncol(values$diffusion_indices)
      choices <- paste("Index", 1:n_indices)
      
      shinyWidgets::pickerInput(
        ns("selected_indices"),
        "Select Indices to Display:",
        choices = setNames(1:n_indices, choices),
        selected = 1:min(5, n_indices),
        multiple = TRUE,
        options = list(
          `actions-box` = TRUE,
          `live-search` = TRUE,
          `max-options` = 10
        )
      )
    })
    
    # Diffusion Indices Plot
    output$indices_plot <- renderPlotly({
      req(values$diffusion_indices, input$selected_indices)

      indices_data <- values$diffusion_indices
      dates <- values$date_data[(values$lags + 1):length(values$date_data)]
           
      if (length(dates) != nrow(indices_data)) {
        dates <- seq_len(nrow(indices_data))
      }
      
      selected_idx <- as.numeric(input$selected_indices)
      
      p <- plot_ly()
      
      colors <- rainbow(length(selected_idx))
      
      for (i in seq_along(selected_idx)) {
        idx <- selected_idx[i]
        if (idx <= ncol(indices_data)) {
          p <- p %>% add_lines(
            x = dates,
            y = indices_data[, idx],
            name = paste("Index", idx),
            line = list(color = colors[i], width = 2)
          )
        }
      }
      
      get_plotly_theme(p, title = "Diffusion Indices Time Series", xaxis_title = "Date", yaxis_title = "Index Value")
    })
    
    # # Forecast Plot
    # output$forecast_plot <- renderPlotly({
    #   req(values$best_model, values$y_data, values$train_size)
      
    #   y_actual <- values$y_data
    #   y_forecast <- values$best_model$yhat
    #   train_size <- values$train_size
      
    #   # Create dates
    #   dates <- values$date_data[(values$lags + 1):length(values$date_data)]
    #   if (length(dates) != length(y_actual)) {
    #     dates <- seq_len(length(y_actual))
    #   }
      
    #   # Split into training and testing
    #   train_dates <- dates[1:train_size]
    #   test_dates <- dates[(train_size + 1):length(dates)]
      
    #   train_actual <- y_actual[1:train_size]
    #   test_actual <- y_actual[(train_size + 1):length(y_actual)]
    #   test_forecast <- y_forecast[(train_size + 1):length(y_forecast)]
      
    #   p <- plot_ly() %>%
    #     add_lines(x = train_dates, y = train_actual, 
    #              name = "Training Data", line = list(color = "blue", width = 2)) %>%
    #     add_lines(x = test_dates, y = test_actual, 
    #              name = "Actual (Test)", line = list(color = "green", width = 2)) %>%
    #     add_lines(x = test_dates, y = test_forecast, 
    #              name = "Forecast", line = list(color = "red", width = 2, dash = "dash")) %>%
    #     layout(
    #       title = list(text = "Out-of-Sample Forecast Results", 
    #                   font = list(color = "white", size = 16)),
    #       xaxis = list(title = "Date", color = "white", gridcolor = "gray"),
    #       yaxis = list(title = values$target_col, color = "white", gridcolor = "gray"),
    #       plot_bgcolor = "#1e1e1e",
    #       paper_bgcolor = "#1e1e1e",
    #       font = list(color = "white")
    #     )
      
    #   p
    # })
    
    # # Accuracy Table
    # output$accuracy_table <- DT::renderDataTable({
    #   req(values$best_model, values$y_data, values$train_size)
      
    #   y_actual <- values$y_data[(values$train_size + 1):length(values$y_data)]
    #   y_forecast <- values$best_model$yhat[(values$train_size + 1):length(values$best_model$yhat)]
      
    #   # Calculate accuracy metrics
    #   mae <- mean(abs(y_actual - y_forecast))
    #   rmse <- sqrt(mean((y_actual - y_forecast)^2))
    #   mape <- mean(abs((y_actual - y_forecast) / y_actual)) * 100
      
    #   accuracy_df <- data.frame(
    #     Metric = c("Mean Absolute Error", "Root Mean Squared Error", 
    #                "Mean Absolute Percentage Error (%)", "Test Sample Size"),
    #     Value = c(round(mae, 4), round(rmse, 4), round(mape, 2), length(y_actual))
    #   )
      
    #   DT::datatable(accuracy_df, 
    #                 options = list(dom = 't', pageLength = 10),
    #                 rownames = FALSE) %>%
    #     DT::formatStyle(columns = c(1, 2), backgroundColor = "#2c3e50", color = "white")
    # })
    
    # # Residual Plot
    # output$residual_plot <- renderPlotly({
    #   req(values$best_model, values$y_data, values$train_size)
      
    #   y_actual <- values$y_data[(values$train_size + 1):length(values$y_data)]
    #   y_forecast <- values$best_model$yhat[(values$train_size + 1):length(values$best_model$yhat)]
    #   residuals <- y_actual - y_forecast
      
    #   dates <- values$date_data[(values$lags + values$train_size + 1):length(values$date_data)]
    #   if (length(dates) != length(residuals)) {
    #     dates <- seq_len(length(residuals))
    #   }
      
    #   p <- plot_ly() %>%
    #     add_lines(x = dates, y = residuals, 
    #              name = "Residuals", line = list(color = "purple", width = 2)) %>%
    #     add_hline(y = 0, line = list(color = "gray", dash = "dash")) %>%
    #     layout(
    #       title = list(text = "Forecast Residuals", 
    #                   font = list(color = "white", size = 16)),
    #       xaxis = list(title = "Date", color = "white", gridcolor = "gray"),
    #       yaxis = list(title = "Residuals", color = "white", gridcolor = "gray"),
    #       plot_bgcolor = "#1e1e1e",
    #       paper_bgcolor = "#1e1e1e",
    #       font = list(color = "white")
    #     )
      
    #   p
    # })
    
  })
}
