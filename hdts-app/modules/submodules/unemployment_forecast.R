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
                    value = 20, min = 1, max = 40, step = 1),
        numericInput(ns("forecast_horizon"), "Forecast Horizon (months):", 
                    value = 12, min = 1, max = 24, step = 1)
      ),
      column(3,
        h4("Simulation Settings"),
        numericInput(ns("num_trials"), "Number of Trials:", 
                    value = 10, min = 5, max = 50, step = 1),
        numericInput(ns("train_ratio"), "Training Data Ratio:", 
                    value = 0.8, min = 0.6, max = 0.9, step = 0.05)
      ),
      column(3,
        h4("Actions"),
        br(),
        actionButton(ns("run_forecast"), "Run Forecasting Analysis", 
                    class = "btn-primary", style = "width: 100%;"),
        br(), br(),
        downloadButton(ns("download_results"), "Download Results", 
                      class = "btn-secondary", style = "width: 100%;")
      )
    ),
    
    br(),
    
    # Progress indicator
    conditionalPanel(
      condition = "input.run_forecast > 0",
      ns = ns,
      fluidRow(
        column(12,
          div(id = ns("progress_div"),
            h4("Analysis Progress"),
            div(id = ns("progress_bar"), style = "margin-top: 10px;")
          )
        )
      )
    ),
    
    br(),
    
    tabsetPanel(
      id = ns("forecast_tabs"),
      
      # Forecast Error Analysis Tab
      tabPanel("Forecast Error Analysis",
        br(),
        fluidRow(
          column(6,
            h4("Forecast Error vs Number of Indices"),
            plotlyOutput(ns("error_plot"))
          ),
          column(6,
            h4("Optimal Number of Indices"),
            verbatimTextOutput(ns("optimal_indices_text")),
            br(),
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
        ),
        br(),
        fluidRow(
          column(12,
            h4("Indices Correlation Matrix"),
            plotlyOutput(ns("correlation_plot"))
          )
        )
      ),
      
      # Forecast Results Tab
      tabPanel("Forecast Results",
        br(),
        fluidRow(
          column(6,
            h4("Out-of-Sample Forecast"),
            plotlyOutput(ns("forecast_plot"))
          ),
          column(6,
            h4("Forecast Accuracy Metrics"),
            DT::dataTableOutput(ns("accuracy_table"))
          )
        ),
        br(),
        fluidRow(
          column(12,
            h4("Residual Analysis"),
            plotlyOutput(ns("residual_plot"))
          )
        )
      )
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
      error_by_indices = NULL
    )
    
    # Load unemployment data
    unemployment_data <- reactive({
      req(input_file)
      
      if (!file.exists(input_file)) {
        return(NULL)
      }
      
      tryCatch({
        # Read the file - it appears to be space-separated with state abbreviations as header
        lines <- readLines(input_file)
        
        # First line contains state abbreviations
        states_line <- lines[1]
        states <- trimws(strsplit(states_line, "\\s+")[[1]])
        
        # Remove empty strings
        states <- states[states != ""]
        
        # Read numeric data (skip first line)
        data_lines <- lines[-1]
        
        # Parse each line
        data_matrix <- matrix(nrow = length(data_lines), ncol = length(states))
        
        for (i in seq_along(data_lines)) {
          values <- as.numeric(strsplit(trimws(data_lines[i]), "\\s+")[[1]])
          # Pad with NA if not enough values
          if (length(values) < length(states)) {
            values <- c(values, rep(NA, length(states) - length(values)))
          }
          # Truncate if too many values
          if (length(values) > length(states)) {
            values <- values[1:length(states)]
          }
          data_matrix[i, ] <- values
        }
        
        # Create data frame
        data <- as.data.frame(data_matrix)
        names(data) <- states
        
        # Create date sequence (assuming monthly data starting from 1976)
        start_date <- as.Date("1976-01-01")
        data$date <- seq(start_date, by = "month", length.out = nrow(data))
        
        # Calculate first differences for each state (for diffusion index analysis)
        data_first_diff <- data
        for (state_name in states) {
          # Calculate first differences
          data_first_diff[[state_name]] <- c(NA, diff(data[[state_name]]))
        }
        
        # Store both levels and first differences
        attr(data, "first_differences") <- data_first_diff
        
        return(data)
      }, error = function(e) {
        showNotification(paste("Error reading unemployment data:", e$message), type = "error")
        return(NULL)
      })
    })
    
    # Create target state selection UI
    output$target_state_select <- renderUI({
      req(unemployment_data())
      
      state_names <- names(unemployment_data())[-1]  # Exclude date column
      
      selectizeInput(
        ns("target_state"),
        "Target State to Forecast:",
        choices = setNames(state_names, state_names),
        selected = state_names[1],
        options = list(
          placeholder = "Choose target state...",
          searchField = c('text', 'value')
        )
      )
    })
    
    # Main forecasting analysis
    observeEvent(input$run_forecast, {
      req(unemployment_data(), input$target_state, input$max_indices, 
          input$forecast_horizon, input$num_trials, input$train_ratio)
      
      # Show progress indicator
      shinyjs::show("progress_div")
      shinyjs::html("progress_bar", "Starting analysis...")
      
      # Run forecasting analysis in background
      tryCatch({
        data <- unemployment_data()
        target_col <- input$target_state
        
        # Choose between levels and first differences
        if (input$analysis_data_type == "first_diff") {
          # Use first differences for analysis
          data_for_analysis <- attr(data, "first_differences")
          analysis_label <- "First Differences"
          
          # Check if first differences data exists
          if (is.null(data_for_analysis)) {
            showNotification("First differences data not available. Please try refreshing the data.", type = "error")
            return()
          }
        } else {
          # Use levels
          data_for_analysis <- data
          analysis_label <- "Levels"
        }
        
        # Prepare data for analysis
        numeric_data <- data_for_analysis[, -1]  # Remove date column
        
        # Convert all columns to numeric and check for issues
        for (col_name in names(numeric_data)) {
          numeric_data[[col_name]] <- as.numeric(numeric_data[[col_name]])
        }
        
        # Check if target state exists
        if (!target_col %in% names(numeric_data)) {
          showNotification(paste("Target state", target_col, "not found in data"), type = "error")
          return()
        }
        
        target_series <- numeric_data[[target_col]]
        predictor_series <- numeric_data[, !names(numeric_data) %in% target_col]
        
        # Check for sufficient data
        if (ncol(predictor_series) < 2) {
          showNotification("Insufficient predictor variables for analysis", type = "error")
          return()
        }
        
        # Remove rows with missing values (especially important for first differences)
        complete_rows <- complete.cases(cbind(target_series, predictor_series))
        
        if (sum(complete_rows) < 50) {  # Need at least 50 observations
          showNotification(paste("Insufficient complete observations for analysis. Found:", sum(complete_rows), "observations. Need at least 50."), type = "error")
          return()
        }
        
        target_series <- target_series[complete_rows]
        predictor_series <- predictor_series[complete_rows, ]
        dates <- data$date[complete_rows]
        
        shinyjs::html("progress_bar", "Preparing data (20%)")
        
        # Split into training and testing sets
        n_obs <- length(target_series)
        train_size <- floor(n_obs * input$train_ratio)
        
        # Store results for different numbers of indices
        error_results <- data.frame()
        all_forecasts <- list()
        
        # Test different numbers of diffusion indices
        index_range <- seq(1, min(input$max_indices, ncol(predictor_series)), by = 1)
        
        for (i in seq_along(index_range)) {
          n_indices <- index_range[i]
          trial_errors <- numeric(input$num_trials)
          
          shinyjs::html("progress_bar", paste0("Testing ", n_indices, " indices (", 
                          round(20 + (i / length(index_range)) * 60), "%)"))
          
          # Run multiple trials with different random splits
          for (trial in 1:input$num_trials) {
            # Create slightly different train/test splits for robustness
            offset <- sample(-5:5, 1)  # Random offset for training set
            train_end <- max(1, min(n_obs - input$forecast_horizon, train_size + offset))
            
            train_target <- target_series[1:train_end]
            train_predictors <- predictor_series[1:train_end, ]
            test_target <- target_series[(train_end + 1):(train_end + input$forecast_horizon)]
            test_predictors <- predictor_series[(train_end + 1):(train_end + input$forecast_horizon), ]
            
            # Create diffusion indices using PCA
            pca_result <- prcomp(train_predictors, scale. = TRUE, center = TRUE)
            diffusion_indices <- pca_result$x[, 1:n_indices, drop = FALSE]
            
            # Fit SW forecasting model
            tryCatch({
              # Ensure all data is numeric and finite
              train_predictors_clean <- as.matrix(train_predictors)
              train_target_clean <- as.numeric(train_target)
              
              # Remove any infinite or NaN values
              finite_rows <- apply(train_predictors_clean, 1, function(x) all(is.finite(x))) & is.finite(train_target_clean)
              
              if (sum(finite_rows) < 20) {
                trial_errors[trial] <- NA
              } else if (ncol(train_predictors_finite) < n_indices) {
                trial_errors[trial] <- NA
              } else if (sum(test_finite_rows) == 0) {
                trial_errors[trial] <- NA
              } else {
                train_predictors_finite <- train_predictors_clean[finite_rows, , drop = FALSE]
                train_target_finite <- train_target_clean[finite_rows]
                
                # Check if we have enough variation in the data
                if (any(apply(train_predictors_finite, 2, var, na.rm = TRUE) == 0)) {
                  # Remove constant columns
                  non_constant_cols <- apply(train_predictors_finite, 2, var, na.rm = TRUE) > 0
                  train_predictors_finite <- train_predictors_finite[, non_constant_cols, drop = FALSE]
                } else {
                  non_constant_cols <- rep(TRUE, ncol(train_predictors_finite))
                }
                
                # Create diffusion indices using PCA on predictors
                pca_result <- prcomp(train_predictors_finite, scale. = TRUE, center = TRUE)
                train_indices <- pca_result$x[, 1:n_indices, drop = FALSE]
                
                # Prepare test data in the same way
                test_predictors_clean <- as.matrix(test_predictors)
                test_finite_rows <- apply(test_predictors_clean, 1, function(x) all(is.finite(x)))
                
                test_predictors_finite <- test_predictors_clean[test_finite_rows, , drop = FALSE]
                test_predictors_finite <- test_predictors_finite[, non_constant_cols, drop = FALSE]
                
                # Apply same transformation to test predictors
                test_indices <- predict(pca_result, test_predictors_finite)[, 1:n_indices, drop = FALSE]
                
                # Fit AR model with diffusion indices as predictors
                # Combine target and indices
                combined_data <- data.frame(
                  target = train_target_finite,
                  train_indices,
                  stringsAsFactors = FALSE
                )
                
                # Simple AR model with diffusion indices
                # Use lm for simplicity
                formula_str <- paste("target ~", paste(paste0("PC", 1:n_indices), collapse = " + "))
                model <- lm(as.formula(formula_str), data = combined_data)
                
                # Generate forecasts
                test_data_for_forecast <- data.frame(test_indices, stringsAsFactors = FALSE)
                names(test_data_for_forecast) <- paste0("PC", 1:n_indices)
                
                forecast_values <- predict(model, newdata = test_data_for_forecast)
                
                # Get corresponding test target values
                test_target_finite <- test_target[test_finite_rows]
                
                # Calculate error (RMSE) - handle different lengths
                min_length <- min(length(forecast_values), length(test_target_finite))
                if (min_length > 0) {
                  forecast_trim <- forecast_values[1:min_length]
                  test_trim <- test_target_finite[1:min_length]
                  trial_errors[trial] <- sqrt(mean((forecast_trim - test_trim)^2, na.rm = TRUE))
                } else {
                  trial_errors[trial] <- NA
                }
              }
              
            }, error = function(e) {
              trial_errors[trial] <- NA
            })
          }
          
          # Store average error for this number of indices
          avg_error <- mean(trial_errors, na.rm = TRUE)
          error_results <- rbind(error_results, data.frame(
            num_indices = n_indices,
            avg_rmse = avg_error,
            std_rmse = sd(trial_errors, na.rm = TRUE)
          ))
        }
        
        shinyjs::html("progress_bar", "Finalizing analysis (85%)")
        
        # Find optimal number of indices
        optimal_idx <- which.min(error_results$avg_rmse)
        optimal_num_indices <- error_results$num_indices[optimal_idx]
        
        # Fit final model with optimal number of indices
        train_target <- target_series[1:train_size]
        train_predictors <- predictor_series[1:train_size, ]
        test_target <- target_series[(train_size + 1):min(n_obs, train_size + input$forecast_horizon)]
        test_predictors <- predictor_series[(train_size + 1):min(n_obs, train_size + input$forecast_horizon), ]
        
        # Final PCA with optimal number of indices
        # Ensure clean data for final model
        final_train_predictors <- as.matrix(train_predictors)
        final_train_target <- as.numeric(train_target)
        
        # Remove any infinite or NaN values
        final_finite_rows <- apply(final_train_predictors, 1, function(x) all(is.finite(x))) & is.finite(final_train_target)
        final_train_predictors_clean <- final_train_predictors[final_finite_rows, , drop = FALSE]
        final_train_target_clean <- final_train_target[final_finite_rows]
        
        # Remove constant columns
        final_non_constant_cols <- apply(final_train_predictors_clean, 2, var, na.rm = TRUE) > 0
        final_train_predictors_clean <- final_train_predictors_clean[, final_non_constant_cols, drop = FALSE]
        
        # Final PCA
        final_pca <- prcomp(final_train_predictors_clean, scale. = TRUE, center = TRUE)
        final_train_indices <- final_pca$x[, 1:optimal_num_indices, drop = FALSE]
        
        # Prepare test data
        final_test_predictors <- as.matrix(test_predictors)
        final_test_finite_rows <- apply(final_test_predictors, 1, function(x) all(is.finite(x)))
        final_test_predictors_clean <- final_test_predictors[final_test_finite_rows, , drop = FALSE]
        final_test_predictors_clean <- final_test_predictors_clean[, final_non_constant_cols, drop = FALSE]
        
        final_test_indices <- predict(final_pca, final_test_predictors_clean)[, 1:optimal_num_indices, drop = FALSE]
        
        # Final forecast model
        final_combined_data <- data.frame(
          target = final_train_target_clean,
          final_train_indices,
          stringsAsFactors = FALSE
        )
        
        formula_str <- paste("target ~", paste(paste0("PC", 1:optimal_num_indices), collapse = " + "))
        final_model <- lm(as.formula(formula_str), data = final_combined_data)
        
        # Generate final forecast
        final_test_data_for_forecast <- data.frame(final_test_indices, stringsAsFactors = FALSE)
        names(final_test_data_for_forecast) <- paste0("PC", 1:optimal_num_indices)
        
        final_forecast_values <- predict(final_model, newdata = final_test_data_for_forecast)
        
        # Calculate residuals from training data
        train_fitted <- predict(final_model)
        train_residuals <- final_train_target_clean - train_fitted
        
        # Adjust test target to match final test data length
        final_test_target <- test_target[final_test_finite_rows]
        
        shinyjs::html("progress_bar", "Analysis complete (100%)")
        
        # Store results
        values$error_by_indices <- error_results
        values$optimal_num_indices <- optimal_num_indices
        values$analysis_type <- input$analysis_data_type
        values$analysis_label <- analysis_label
        values$forecast_results <- list(
          train_dates = dates[final_finite_rows],
          test_dates = dates[(train_size + 1):min(n_obs, train_size + input$forecast_horizon)][final_test_finite_rows],
          train_actual = final_train_target_clean,
          test_actual = final_test_target,
          forecast = final_forecast_values,
          residuals = train_residuals,
          model = final_model,
          analysis_type = input$analysis_data_type
        )
        values$diffusion_indices <- final_train_indices
        
        # Hide progress bar
        shinyjs::hide("progress_div")
        
        showNotification("Forecasting analysis completed successfully!", type = "success")
        
      }, error = function(e) {
        shinyjs::hide("progress_div")
        showNotification(paste("Error in forecasting analysis:", e$message), type = "error")
      })
    })
    
    # Render forecast error plot
    output$error_plot <- renderPlotly({
      req(values$error_by_indices)
      
      analysis_type_label <- if(!is.null(values$analysis_label)) values$analysis_label else "Levels"
      
      p <- ggplot(values$error_by_indices, aes(x = num_indices, y = avg_rmse)) +
        geom_line(color = "blue", size = 1) +
        geom_point(color = "red", size = 2) +
        geom_errorbar(aes(ymin = avg_rmse - std_rmse, ymax = avg_rmse + std_rmse), 
                     width = 0.2, alpha = 0.7) +
        labs(
          title = paste("Forecast Error vs Number of Diffusion Indices (", analysis_type_label, ")"),
          x = "Number of Diffusion Indices",
          y = "Average RMSE"
        ) +
        theme_minimal()
      
      # Highlight optimal point
      if (!is.null(values$optimal_num_indices)) {
        optimal_row <- values$error_by_indices[values$error_by_indices$num_indices == values$optimal_num_indices, ]
        p <- p + geom_point(data = optimal_row, aes(x = num_indices, y = avg_rmse), 
                           color = "green", size = 4, shape = 17)
      }
      
      ggplotly(p)
    })
    
    # Render optimal indices text
    output$optimal_indices_text <- renderText({
      req(values$optimal_num_indices, values$error_by_indices)
      
      optimal_row <- values$error_by_indices[values$error_by_indices$num_indices == values$optimal_num_indices, ]
      
      paste0(
        "Optimal Number of Indices: ", values$optimal_num_indices, "\n",
        "Best RMSE: ", round(optimal_row$avg_rmse, 4), "\n",
        "Standard Deviation: ", round(optimal_row$std_rmse, 4)
      )
    })
    
    # Render best model performance table
    output$best_model_table <- DT::renderDataTable({
      req(values$error_by_indices)
      
      # Show top 5 best performing models
      best_models <- values$error_by_indices %>%
        arrange(avg_rmse) %>%
        head(5) %>%
        mutate(
          rank = 1:n(),
          avg_rmse = round(avg_rmse, 4),
          std_rmse = round(std_rmse, 4)
        ) %>%
        select(rank, num_indices, avg_rmse, std_rmse)
      
      names(best_models) <- c("Rank", "Num Indices", "Avg RMSE", "Std RMSE")
      
      DT::datatable(
        best_models,
        options = list(dom = 't', pageLength = 5),
        rownames = FALSE
      )
    })
    
    # Create index selection UI
    output$index_select <- renderUI({
      req(values$diffusion_indices)
      
      max_indices <- ncol(values$diffusion_indices)
      
      checkboxGroupInput(
        ns("selected_indices"),
        "Select Indices to Plot:",
        choices = paste("Index", 1:max_indices),
        selected = paste("Index", 1:min(5, max_indices))
      )
    })
    
    # Render diffusion indices plot
    output$indices_plot <- renderPlotly({
      req(values$diffusion_indices, values$forecast_results, input$selected_indices)
      
      # Create data frame with indices and dates
      indices_df <- data.frame(
        date = values$forecast_results$train_dates,
        values$diffusion_indices
      )
      
      # Convert to long format for plotting
      selected_cols <- paste0("PC", 1:ncol(values$diffusion_indices))[
        paste("Index", 1:ncol(values$diffusion_indices)) %in% input$selected_indices
      ]
      
      indices_long <- indices_df %>%
        select(date, all_of(selected_cols)) %>%
        pivot_longer(cols = -date, names_to = "index", values_to = "value")
      
      p <- ggplot(indices_long, aes(x = date, y = value, color = index)) +
        geom_line(alpha = 0.8) +
        labs(
          title = "Diffusion Indices Over Time",
          x = "Date",
          y = "Index Value",
          color = "Diffusion Index"
        ) +
        theme_minimal()
      
      ggplotly(p)
    })
    
    # Render forecast plot
    output$forecast_plot <- renderPlotly({
      req(values$forecast_results)
      
      results <- values$forecast_results
      analysis_type <- results$analysis_type
      
      # Determine labels based on analysis type
      if (analysis_type == "first_diff") {
        y_label <- "First Difference (Monthly Change %)"
        plot_title <- "Unemployment Rate First Differences Forecast"
      } else {
        y_label <- "Unemployment Rate (%)"
        plot_title <- "Unemployment Rate Forecast"
      }
      
      # Combine actual and forecast data
      plot_data <- data.frame(
        date = c(tail(results$train_dates, 12), results$test_dates),
        actual = c(tail(results$train_actual, 12), results$test_actual),
        type = c(rep("Historical", 12), rep("Actual", length(results$test_actual)))
      )
      
      forecast_data <- data.frame(
        date = results$test_dates,
        forecast = results$forecast,
        type = "Forecast"
      )
      
      p <- ggplot() +
        geom_line(data = plot_data, aes(x = date, y = actual, color = type), size = 1) +
        geom_line(data = forecast_data, aes(x = date, y = forecast, color = type), 
                 size = 1, linetype = "dashed") +
        geom_point(data = forecast_data, aes(x = date, y = forecast), 
                  color = "red", size = 2) +
        labs(
          title = plot_title,
          x = "Date",
          y = y_label,
          color = "Series"
        ) +
        theme_minimal() +
        scale_color_manual(values = c("Historical" = "blue", "Actual" = "black", "Forecast" = "red"))
      
      # Add horizontal line at zero for first differences
      if (analysis_type == "first_diff") {
        p <- p + geom_hline(yintercept = 0, linetype = "dotted", color = "gray", alpha = 0.7)
      }
      
      ggplotly(p)
    })
    
    # Render accuracy table
    output$accuracy_table <- DT::renderDataTable({
      req(values$forecast_results)
      
      results <- values$forecast_results
      actual <- results$test_actual
      forecast <- results$forecast
      
      # Calculate accuracy metrics
      rmse <- sqrt(mean((actual - forecast)^2, na.rm = TRUE))
      mae <- mean(abs(actual - forecast), na.rm = TRUE)
      mape <- mean(abs((actual - forecast) / actual) * 100, na.rm = TRUE)
      
      accuracy_df <- data.frame(
        Metric = c("RMSE", "MAE", "MAPE (%)"),
        Value = round(c(rmse, mae, mape), 4)
      )
      
      DT::datatable(
        accuracy_df,
        options = list(dom = 't'),
        rownames = FALSE
      )
    })
    
    # Render residual plot
    output$residual_plot <- renderPlotly({
      req(values$forecast_results)
      
      results <- values$forecast_results
      
      # Use training residuals for residual analysis
      residual_df <- data.frame(
        date = results$train_dates,
        residuals = results$residuals
      )
      
      p <- ggplot(residual_df, aes(x = date, y = residuals)) +
        geom_line(color = "blue", alpha = 0.7) +
        geom_point(color = "red", size = 1, alpha = 0.6) +
        geom_hline(yintercept = 0, linetype = "dashed", color = "black") +
        labs(
          title = "Model Residuals (Training Data)",
          x = "Date",
          y = "Residuals"
        ) +
        theme_minimal()
      
      ggplotly(p)
    })
    
    # Download results handler
    output$download_results <- downloadHandler(
      filename = function() {
        paste0("unemployment_forecast_results_", Sys.Date(), ".csv")
      },
      content = function(file) {
        req(values$forecast_results, values$error_by_indices)
        
        # Combine all results into a single data frame
        results <- values$forecast_results
        
        forecast_df <- data.frame(
          date = results$test_dates,
          actual = results$test_actual,
          forecast = results$forecast,
          residuals = results$test_actual - results$forecast
        )
        
        write.csv(forecast_df, file, row.names = FALSE)
      }
    )
  })
}
