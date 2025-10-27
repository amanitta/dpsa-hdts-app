# Stocks Analysis Submodule UI
defineStocksAnalysisSubmoduleUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(6, uiOutput(ns("date_range_select"))),
      column(6, uiOutput(ns("stocks_select")))
    ),
    
    tabsetPanel(
      id = ns("main_tabs"),
      
      # Time Series Plots Tab
      tabPanel("Time Series", 
        br(),
        plotlyOutput(ns("prices_plot")),
        br(),

        fluidRow(
          column(3,
            radioButtons(ns("returns_type"),
                        label = "Type of Log Returns:",
                        choices = c("Standard" = "normal",
                                   "Absolute" = "absolute", 
                                   "Squared" = "squared"),
                        selected = "normal")
          ),
        ),
        plotlyOutput(ns("returns_plot_dynamic")),
        br()
      ),
      
      # Volatility Analysis Tab
      tabPanel("Volatility Analysis",
        br(),
        tabsetPanel(
          tabPanel("Realized Volatility",
            br(),
            fluidRow(
              column(6,
                h4("Parameters"),
                numericInput(ns("volatility_window"), "Rolling Window (days):", 
                           value = 30, min = 10, max = 100, step = 5)
              ),

              column(6,
                h4("Information"),
                p("Volatility is calculated as the rolling standard deviation of log returns.",
                  style = "font-size: 12px; color: #888;")
              )
            ),
            plotlyOutput(ns("volatility_plot"))
          ),
          
          tabPanel("Persistence",
            br(),
            fluidRow(
              column(6,
                selectInput(ns("persistence_stock"), "Choose Asset:",
                           choices = NULL),
                numericInput(ns("persistence_lags"), "Number of Lags:",
                           value = 20, min = 5, max = 50, step = 1)
              ),
              column(6,
                h4("Type of Analysis"),
                radioButtons(ns("persistence_type"), "Series to Analyze:",
                           choices = c("Returns" = "returns",
                                      "Absolute Returns" = "abs_returns",
                                      "Squared Returns" = "squared_returns"),
                           selected = "returns")
              )
            ),
            br(),

            fluidRow(
              column(6, plotlyOutput(ns("persistence_acf_plot"))),
              column(6, plotlyOutput(ns("persistence_pacf_plot")))
            )
          ),
          
          tabPanel("Descriptive Stats",
            br(),
            h4("Returns Statistics"),
            DT::dataTableOutput(ns("returns_stats_table")),
            br(),
            h4("Correlations"),
            DT::dataTableOutput(ns("correlation_table"))
          )
        )
      ),
      
      # DCC Model Tab
      tabPanel("DCC Model",
        br(),
        fluidRow(
          column(4,
            selectInput(ns("garch_spec"), "GARCH Specification:",
                       choices = c("GARCH(1,1)" = "sGARCH",
                                  "GJR-GARCH(1,1)" = "gjrGARCH",
                                  "EGARCH(1,1)" = "eGARCH"),
                       selected = "sGARCH")
          ),
          column(4,
            br(),
            actionButton(ns("estimate_dcc"), "Estimate DCC Model",
                        class = "btn btn-primary")
          )
        ),
        br(),

        tabsetPanel(
          tabPanel("Results",
            br(),
            verbatimTextOutput(ns("dcc_results"))
          ),

          tabPanel("Estimated GARCH Volatilities",
            br(),
            plotlyOutput(ns("garch_volatility_plot"))
          ),
          
          tabPanel("Dynamic Correlations",
            br(),
            plotlyOutput(ns("dynamic_correlations_plot"))
          )
        )
      )
    )
  )
}

# Stocks Analysis Submodule Server
defineStocksAnalysisSubmoduleServer <- function(id, input_file) {
  moduleServer(id, function(input, output, session) {
    
    # Load and process stock data
    data <- reactive({
      req(input_file)
      if (!file.exists(input_file)) {
        return(NULL)
      }
      
      # Read CSV data
      raw_data <- read.csv(input_file, stringsAsFactors = FALSE)
      raw_data$dt_date <- as.Date(raw_data$dt_date)
      
      # Reshape data to wide format
      wide_data <- raw_data %>%
        tidyr::pivot_wider(names_from = rf_id, values_from = rf_value) %>%
        dplyr::arrange(dt_date)
      
      # Calculate log returns
      price_cols <- c("AAPL", "MSFT", "TSLA", "CL_SPOT")
      returns_data <- wide_data
      
      for (col in price_cols) {
        if (col %in% names(wide_data)) {
          log_prices <- log(wide_data[[col]])
          returns_data[[paste0(col, "_return")]] <- c(NA, diff(log_prices))
        }
      }
      
      list(
        prices = wide_data,
        returns = returns_data,
        stock_names = price_cols
      )
    })
    
    # Date range selection UI
    output$date_range_select <- renderUI({
      req(data())
      dates <- data()$prices$dt_date
      
      dateRangeInput(
        session$ns("date_range"),
        "Seleziona Periodo:",
        start = min(dates, na.rm = TRUE),
        end = max(dates, na.rm = TRUE),
        min = min(dates, na.rm = TRUE),
        max = max(dates, na.rm = TRUE)
      )
    })
    
    # Stocks selection UI
    output$stocks_select <- renderUI({
      req(data())
      
      shinyWidgets::pickerInput(
        session$ns("selected_stocks"),
        "Seleziona Titoli:",
        choices = data()$stock_names,
        selected = data()$stock_names,
        multiple = TRUE,
        options = list(
          `actions-box` = TRUE,
          `live-search` = TRUE
        )
      )
    })
    
    # Filter data based on date range
    filtered_data <- reactive({
      req(data(), input$date_range)
      
      prices_filtered <- data()$prices %>%
        dplyr::filter(dt_date >= input$date_range[1] & dt_date <= input$date_range[2])
      
      returns_filtered <- data()$returns %>%
        dplyr::filter(dt_date >= input$date_range[1] & dt_date <= input$date_range[2])
      
      list(
        prices = prices_filtered,
        returns = returns_filtered,
        stock_names = data()$stock_names
      )
    })

    ###################
    ### TIME SERIES ###
    ###################

    # Prices plot
    output$prices_plot <- renderPlotly({
      req(filtered_data(), input$selected_stocks)
      
      df <- filtered_data()$prices
      create_time_series_plot(
        data = df,
        x_col = "dt_date",
        y_cols = input$selected_stocks,
        title = "Time Series of Prices",
        yaxis_title = "Price ($)"
      )
    })

    # Returns plot based on selected type
    output$returns_plot_dynamic <- renderPlotly({
      req(filtered_data(), input$selected_stocks, input$returns_type)
      
      tryCatch({
        df <- filtered_data()$returns
        
        return_cols <- paste0(input$selected_stocks, "_return")   # AAPL_return
        
        existing_cols <- c(
          return_cols[return_cols %in% names(df)]
        )
        
        # Transform data based on type
        plot_data <- df
        for (col_name in existing_cols) {
          plot_data[[col_name]] <- transform_returns_data(plot_data[[col_name]], input$returns_type)
        }
        
        # Create names mapping for display
        display_names <- gsub("_return", "", existing_cols)
        names_mapping <- setNames(display_names, existing_cols)
        
        title <- get_transform_title(input$returns_type)
        
        create_time_series_plot(
          data = plot_data,
          x_col = "dt_date", 
          y_cols = existing_cols,
          names_mapping = names_mapping,
          title = title
        )
        
      }, error = function(e) {
        create_error_plot(paste("Error in returns chart:", e$message))
      })
    }) 

    ##################
    ### VOLATILITY ###
    ##################

    # Volatility calculation
    volatility_data <- reactive({
      req(filtered_data(), input$volatility_window, input$selected_stocks)
      
      df <- filtered_data()$returns
      
      for (stock in input$selected_stocks) {
        return_col <- paste0(stock, "_return")
        if (return_col %in% names(df)) {
          returns <- df[[return_col]]
          # Rolling volatility
          vol <- zoo::rollapply(returns, width = input$volatility_window, 
                               FUN = function(x) sd(x, na.rm = TRUE),
                               fill = NA, align = "right")
          
          df[[paste0(stock, "_vol")]] <- vol
        }
      }

      df
    })

    # Volatility plot
    output$volatility_plot <- renderPlotly({
      req(volatility_data(), input$selected_stocks)
      
      df <- volatility_data()

      create_time_series_plot(
        data = df,
        x_col = "dt_date",
        y_cols = paste0(input$selected_stocks, "_vol"),
        names_mapping = setNames(input$selected_stocks, paste0(input$selected_stocks, "_vol")),
        title = "Rolling Window Volatility"
      )
    })
    
    # Update persistence stock choices based on selected stocks
    observe({
      req(input$selected_stocks)
      
      choices <- input$selected_stocks
      if (length(choices) > 0) {
        updateSelectInput(session, "persistence_stock",
                         choices = choices,
                         selected = choices[1])
      }
    })
    
    # Persistence ACF Plot
    output$persistence_acf_plot <- renderPlotly({
      req(filtered_data(), input$persistence_stock, input$persistence_lags, input$persistence_type)
      
      tryCatch({
        returns_data <- filtered_data()$returns
          
        stock_col <- paste0(input$persistence_stock, "_return")

        if (!stock_col %in% names(returns_data)) {
          cat("Available columns for ACF:", paste(names(returns_data), collapse = ", "), "\n")
          return(create_error_plot(paste("Column", input$persistence_stock, "not found")))
        }
        
        series <- returns_data[[stock_col]]
        series <- transform_returns_data(series, input$persistence_type)

        # Create  title
        title_suffix <- switch(input$persistence_type,
          "abs_returns" = "Absolute Log Returns",
          "squared_returns" = "Squared Log Returns",
          "Log Returns"
        )
        
        title <- paste("ACF -", title_suffix, input$persistence_stock)
        
        create_acf_pacf_plot(series, input$persistence_lags, ci = 0.95, plot_type = "ACF", 
                                          title = title, subtitle = "", xaxis_title = "Lags")
        
      }, error = function(e) {
        create_error_plot(paste("Error ACF:", e$message))
      })
    })
    
    # Persistence PACF Plot
    # TODO: eliminate boilerplate acf/pacf
    output$persistence_pacf_plot <- renderPlotly({
      req(filtered_data(), input$persistence_stock, input$persistence_lags, input$persistence_type)
      
      tryCatch({
        returns_data <- filtered_data()$returns
          
        stock_col <- paste0(input$persistence_stock, "_return")

        if (!stock_col %in% names(returns_data)) {
          cat("Available columns for PACF:", paste(names(returns_data), collapse = ", "), "\n")
          return(create_error_plot(paste("Column", input$persistence_stock, "not found")))
        }
        
        series <- returns_data[[stock_col]]
        series <- transform_returns_data(series, input$persistence_type)

        # Create  title
        title_suffix <- switch(input$persistence_type,
          "abs_returns" = "Absolute Log Returns",
          "squared_returns" = "Squared Log Returns",
          "Log Returns"
        )
        
        title <- paste("PACF -", title_suffix, input$persistence_stock)
        
        create_acf_pacf_plot(series, input$persistence_lags, ci = 0.95, plot_type = "PACF", 
                                          title = title, subtitle = "", xaxis_title = "Lags")
        
      }, error = function(e) {
        create_error_plot(paste("Error PACF:", e$message))
      })
    })
    
    # Returns statistics table
    output$returns_stats_table <- DT::renderDataTable({
      req(filtered_data(), input$selected_stocks)
      
      df <- filtered_data()$returns
      stats_list <- list()
      
      for (stock in input$selected_stocks) {
        return_col <- paste0(stock, "_return")
        if (return_col %in% names(df)) {
          returns <- na.omit(df[[return_col]])
          if (length(returns) > 0) {
            stats_list[[stock]] <- c(
              round(mean(returns), 6),
              round(sd(returns), 6),
              round(min(returns), 6),
              round(max(returns), 6),
              round(e1071::skewness(returns), 4),
              round(e1071::kurtosis(returns), 4)
            )
          }
        }
      }
      
      if (length(stats_list) > 0) {
        stats_df <- data.frame(
          Statistica = c("Mean", "Standard Dev.", "Min", "Max", "Skewness", "Kurtosis"),
          do.call(cbind, stats_list)
        )
        
        DT::datatable(stats_df, options = list(pageLength = 10, dom = 't'),
                      caption = "Descriptive Statistics of Returns")
      }
    })
    
    # Correlation table
    output$correlation_table <- DT::renderDataTable({
      req(filtered_data(), input$selected_stocks)
      
      df <- filtered_data()$returns
      return_cols <- paste0(input$selected_stocks, "_return")
      return_cols <- return_cols[return_cols %in% names(df)]
      
      if (length(return_cols) > 1) {
        cor_matrix <- cor(df[return_cols], use = "complete.obs")
        colnames(cor_matrix) <- gsub("_return", "", colnames(cor_matrix))
        rownames(cor_matrix) <- gsub("_return", "", rownames(cor_matrix))
        
        cor_df <- round(cor_matrix, 4)
        
        DT::datatable(cor_df, options = list(pageLength = 10, dom = 't'),
                      caption = "Returns Correlation Matrix")
      }
    })
    
    #################
    ### DCC MODEL ###
    #################

    # DCC Model estimation
    dcc_model <- eventReactive(input$estimate_dcc, {
      req(filtered_data(), input$selected_stocks, input$garch_spec)
      
      tryCatch({
        df <- filtered_data()$returns
        return_cols <- paste0(input$selected_stocks, "_return")
        return_cols <- return_cols[return_cols %in% names(df)]
        
        if (length(return_cols) < 2) {
          return("Error: Select at least 2 stocks to estimate the DCC model.")
        }
        
        # Prepare returns matrix
        returns_matrix <- as.matrix(df[return_cols])
        returns_matrix <- na.omit(returns_matrix)
        colnames(returns_matrix) <- gsub("_return", "", colnames(returns_matrix))
        
        # Univariate GARCH specifications
        uspec <- multispec(replicate(ncol(returns_matrix), 
                                   ugarchspec(variance.model = list(model = input$garch_spec),
                                            mean.model = list(armaOrder = c(0,0)))))
        
        # DCC specification
        dcc_spec <- dccspec(uspec = uspec, dccOrder = c(1,1), distribution = "mvnorm")
        
        # Fit DCC model
        dcc_fit <- dccfit(dcc_spec, returns_matrix)
        
        dcc_fit
      }, error = function(e) {
        paste("Error in model estimation:", e$message)
      })
    })
    
    # DCC results output with detailed GARCH information
    output$dcc_results <- renderPrint({
      tryCatch({
        model <- dcc_model()
        print(model)
      }, error = function(e) {
        cat("Error in model visualization:", e$message, "\n")
        cat("Error traceback:\n")
        traceback()
      })
    })
    
    # Dynamic correlations plot
    output$dynamic_correlations_plot <- renderPlotly({
      tryCatch({
        model <- dcc_model()
        
        # Extract dynamic correlations safely
        cor_data <- rmgarch::rcor(model)
        returns_df <- filtered_data()$returns
        
        # Get the column names for selected stocks
        return_cols <- paste0(input$selected_stocks, "_return")
        existing_cols <- return_cols[return_cols %in% names(returns_df)]
        
        if (length(existing_cols) < 2) {
          return(plotly::plot_ly() %>% 
                 plotly::add_text(text = "Select at least 2 assets to visualize correlations", 
                                 x = 0.5, y = 0.5, textfont = list(color = "white")))
        }
        
        # Filter dates to match model data
        valid_rows <- complete.cases(returns_df[existing_cols])
        dates <- returns_df$dt_date[valid_rows]
        
        # Check dimensions
        if (length(dates) != dim(cor_data)[3]) {
          return(plotly::plot_ly() %>% 
                 plotly::add_text(text = "Mismatch between dates and correlation data", 
                                 x = 0.5, y = 0.5, textfont = list(color = "white")))
        }
        
        p <- plotly::plot_ly()
        
        # Plot all pairwise correlations
        n_assets <- dim(cor_data)[1]
        stock_names <- input$selected_stocks[1:n_assets]
        
        for (i in 1:(n_assets-1)) {
          for (j in (i+1):n_assets) {
            cor_series <- cor_data[i, j, ]
            stock_i <- stock_names[i]
            stock_j <- stock_names[j]
            
            p <- p %>% plotly::add_lines(
              x = dates,
              y = cor_series,
              name = paste(stock_i, "-", stock_j),
              hovertemplate = paste(
                "Data: %{x}<br>",
                "Correlazione: %{y:.4f}<br>",
                "Coppia: ", stock_i, "-", stock_j, "<br>",
                "<extra></extra>"
              ),
              mode = "lines"
            )
          }
        }

        get_plotly_theme(p, title = "DCC Correlations")

      }, error = function(e) {
        plotly::plot_ly() %>% 
          plotly::add_text(text = paste("Error:", e$message), 
                          x = 0.5, y = 0.5, textfont = list(color = "red")) %>%
          plotly::layout(plot_bgcolor = "#1e1e1e", paper_bgcolor = "#1e1e1e")
      })
    })
       
    # GARCH Volatility Plot  
    output$garch_volatility_plot <- renderPlotly({
      req(dcc_model(), input$selected_stocks)
      
      tryCatch({
        # Extract GARCH volatilities from DCC model
        dcc_fit <- dcc_model()
        
        # Get the original returns data to extract dates
        returns_data <- filtered_data()$returns
        dates <- returns_data$dt_date
        
        # Get conditional volatilities (sigma) - handle different DCC model structures
        if (inherits(dcc_fit, "DCCfit")) {
          garch_vol <- rugarch::sigma(dcc_fit)
        } else if (inherits(dcc_fit, "uGARCHmultifit")) {
          # If it's a multifit object, extract sigmas differently
          vol_list <- lapply(dcc_fit@fit, function(x) rugarch::sigma(x))
          garch_vol <- do.call(cbind, vol_list)
        } else {
          stop("Model format not supported")
        }
        
        # Ensure we have data
        if (is.null(garch_vol) || length(garch_vol) == 0) {
          return(create_error_plot("No volatility data available"))
        }
        
        # Convert to data frame safely
        if (is.matrix(garch_vol)) {
          # Multiple series case
          n_obs <- nrow(garch_vol)
          n_series <- ncol(garch_vol)
          
          # Use last n_obs dates (in case some observations were dropped during estimation)
          actual_dates <- tail(dates, n_obs)
          
          # Create data frame with proper column names
          vol_df <- data.frame(
            Date = actual_dates,
            garch_vol,
            stringsAsFactors = FALSE
          )
          
          # Set column names to match selected stocks
          if (ncol(garch_vol) == length(input$selected_stocks)) {
            names(vol_df)[-1] <- input$selected_stocks
          } else {
            names(vol_df)[-1] <- paste0("Stock", 1:n_series)
          }
          
        } else {
          # Single series case
          n_obs <- length(garch_vol)
          actual_dates <- tail(dates, n_obs)
          
          vol_df <- data.frame(
            Date = actual_dates,
            Volatility = as.numeric(garch_vol),
            stringsAsFactors = FALSE
          )
          
          # Name the column appropriately
          if (length(input$selected_stocks) == 1) {
            names(vol_df)[2] <- input$selected_stocks[1]
          } else {
            names(vol_df)[2] <- "Volatility"
          }
        }
        
        # Remove rows with NA dates
        vol_df <- vol_df[complete.cases(vol_df), ]
        
        if (nrow(vol_df) == 0) {
          return(create_error_plot("No data available"))
        }
        
        # Get column names for volatilities (all except Date)
        vol_cols <- names(vol_df)[-1]
        
        # Create the plot using utility function
        create_time_series_plot(
          data = vol_df,
          x_col = "Date",
          y_cols = vol_cols,
          title = "Conditional GARCH Volatility",
          subtitle = "Estimates from DCC-GARCH Model",
          yaxis_title = "Volatility"
        )
        
      }, error = function(e) {
        create_error_plot(paste("Error in GARCH volatility:", e$message))
      })
    })
  })
}
