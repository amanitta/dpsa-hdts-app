# CSV Series Selection Submodule UI
defineSeriesSelectSubmoduleUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(4, uiOutput(ns("series_select"))),  # Series selection
      column(4, uiOutput(ns("date_range_select")))  # Date range selection
    ),
    
    tabsetPanel(
      id = ns("main_tabs"),
      
      # Plots Tab
      tabPanel("Time Series Plots", 
        br(),
        fluidRow(
          column(4, checkboxInput(ns("transform"), "Show Transformed Data", value = FALSE)),
          br(),
          column(12, plotlyOutput(ns("plot")))
        ),
        br(),
        fluidRow(
          column(12, 
            h4("Comparable Returns (Z-score on Transformed Data)"),
            plotlyOutput(ns("comp_plot"))
          )
        )
      ),
      
      # Analysis Tab
      tabPanel("Time Series Analysis",
        br(),
        fluidRow(
          column(6,
            uiOutput(ns("analysis_series_select"))
          ),
          column(6,
            radioButtons(ns("analysis_data_type"), 
                        "Data to Analyze:",
                        choices = c("Original Data" = "original",
                                   "Transformed Data" = "transformed"),
                        selected = "original")
          )
        ),
        
        tabsetPanel(
          tabPanel("Descriptive Statistics",
            br(),
            fluidRow(
              column(4, DT::dataTableOutput(ns("desc_stats_table"))),
              column(8, plotlyOutput(ns("distribution_plot")))
            )
          ),

          tabPanel("Autocorrelation Analysis",
            br(),
            fluidRow(
              column(12,
                h4("Lag Selection"),
                fluidRow(
                  column(6,
                    numericInput(ns("max_lags"), 
                                "Maximum number of lags:",
                                value = 20, 
                                min = 5, 
                                max = 50, 
                                step = 1)
                  ),
                  column(6,
                    br(),
                    p("Note: Maximum lags will be automatically limited to 25% of data length.", 
                      style = "font-size: 12px; color: #888; margin-top: 10px;")
                  )
                )
              )
            ),
            br(),
            fluidRow(
              column(6, plotlyOutput(ns("acf_plot"))),
              column(6, plotlyOutput(ns("pacf_plot")))
            )
          ),
          
          tabPanel("Statistical Tests",
            br(),
            fluidRow(
              column(12, 
                h4("Time Series Tests"),
                DT::dataTableOutput(ns("tests_table"))
              )
            )
          ),
          
          tabPanel("Stationarity Analysis",
            br(),
            fluidRow(
              column(6, 
                h4("Augmented Dickey-Fuller Test"),
                DT::dataTableOutput(ns("adf_table"))
              ),
              column(6,
                h4("KPSS Test"),
                DT::dataTableOutput(ns("kpss_table"))
              )
            )
          )
        )
      )
    )
  )
}

# CSV Series Selection Submodule Server
defineSeriesSelectSubmoduleServer <- function(id, input_file, default_series) {
  moduleServer(id, function(input, output, session) {
    
    # Load CSV data using fbi package (similar to main.R)
    data <- reactive({
      req(input_file)
      if (!file.exists(input_file)) {
        return(NULL)
      }
      
      # Load original and transformed data using fredqd function
      series_original <- fredqd(file = input_file, transform = FALSE)
      series_transformed <- fredqd(file = input_file, transform = TRUE)
      
      # Convert fredqd objects to data frames
      df_original <- as.data.frame(series_original)
      df_transformed <- as.data.frame(series_transformed)
      
      list(
        original = df_original,
        transformed = df_transformed
      )
    })
    
    # Get available series names (excluding date column)
    available_series <- reactive({
      req(data())
      if (is.null(data()$original)) return(NULL)
      
      # Get column names excluding 'date'
      series_names <- names(data()$original)
      if (length(series_names) > 0) {
        series_names[series_names != "date"]
      } else {
        NULL
      }
    })

    # Get date range from data
    date_range <- reactive({
      req(data())
      if (is.null(data()$original)) return(NULL)
      
      dates <- data()$original$date
      list(
        min = min(dates, na.rm = TRUE),
        max = max(dates, na.rm = TRUE)
      )
    })

    # Series selection UI
    output$series_select <- renderUI({
      req(available_series())
      
      shinyWidgets::pickerInput(
        session$ns("selected_series"),
        "Select Series to Plot:",
        choices = available_series(),
        selected = if(length(available_series()) > 0) default_series else NULL,  # Default to first 3 series
        multiple = TRUE,
        options = list(
          `actions-box` = TRUE,  # Add "Select All" and "Deselect All" buttons
          `live-search` = TRUE   # Enable search functionality
        )
      )
    })
    
    # Date range selection UI
    output$date_range_select <- renderUI({
      req(date_range())
      
      dateRangeInput(
        session$ns("date_range"),
        "Select Date Range:",
        start = as.Date("1986-01-01"),
        end = as.Date("2019-01-01"),
        min = date_range()$min,
        max = date_range()$max
      )
    })
    
    # Filter data based on selected date range
    filtered_data <- reactive({
      req(data(), input$date_range, input$selected_series)

      # Choose dataset based on transform checkbox
      current_data <- if (input$transform) {
        data()$transformed
      } else {
        data()$original
      }

      # Ensure we have a proper data frame and filter by date range
      df <- as.data.frame(current_data)
      filtered_df <- df[df$date >= input$date_range[1] & df$date <= input$date_range[2], ]

      filtered_df
    })

    # Compute comparable (standardized) returns automatically
    comp_returns <- reactive({
      req(data(), input$date_range, input$selected_series)
      
      # Always use transformed data for comparable returns
      current_data <- data()$transformed
      
      # Ensure we have a proper data frame and filter by date range
      df <- as.data.frame(current_data)
      filtered_df <- df[df$date >= input$date_range[1] & df$date <= input$date_range[2], ]
      
      # Work on a copy with selected series
      cmp <- filtered_df[c("date", input$selected_series)]

      # Apply z-score standardization to each selected series
      for (nm in input$selected_series) {
        vec <- cmp[[nm]]
        
        # Z-score (standardize): (x - mean) / sd
        if (all(is.na(vec))) {
          z <- vec
        } else {
          mu <- mean(vec, na.rm = TRUE)
          s <- sd(vec, na.rm = TRUE)
          if (is.na(s) || s == 0) {
            z <- rep(NA_real_, length(vec))
          } else {
            z <- (vec - mu) / s
          }
        }

        # Replace column with standardized values
        cmp[[nm]] <- z
      }

      # Return comparable returns dataframe (date + standardized series)
      cmp
    })

    # Series plot
    output$plot <- renderPlotly({
      req(filtered_data(), input$selected_series)

      create_time_series_plot(
        data = filtered_data(),
        x_col = "date",
        y_cols = input$selected_series,
        title = "FRED Series",
        yaxis_title = "Value"
      )
    })

    # Comparable returns plot
    output$comp_plot <- renderPlotly({
      req(comp_returns(), input$selected_series)
      cmp <- comp_returns()

      create_time_series_plot(
        data = cmp,
        x_col = "date",
        y_cols = input$selected_series,
        title = "Comparable (Standardized) Returns",
        yaxis_title = "Value"
      )
    })
    
    ########################################
    # === TIME SERIES ANALYSIS FUNCTIONS ===
    ########################################
    
    # Series selection for analysis (only from selected series in plots tab)
    output$analysis_series_select <- renderUI({
      req(input$selected_series)
      
      selectInput(
        session$ns("analysis_series"),
        "Choose Series:",
        choices = input$selected_series,
        selected = if(length(input$selected_series) > 0) input$selected_series[1] else NULL
      )
    })
    
    # Get data for analysis based on selection
    analysis_data <- reactive({
      req(data(), input$analysis_series, input$analysis_data_type, input$date_range)
      
      # Choose dataset
      current_data <- if (input$analysis_data_type == "transformed") {
        data()$transformed
      } else {
        data()$original
      }
      
      # Filter by date range
      df <- as.data.frame(current_data)
      filtered_df <- df[df$date >= input$date_range[1] & df$date <= input$date_range[2], ]
      
      # Get the selected series
      series_data <- filtered_df[[input$analysis_series]]
      
      # Remove NAs
      clean_data <- series_data[!is.na(series_data)]
      
      list(
        data = clean_data,
        dates = filtered_df$date[!is.na(series_data)],
        series_name = input$analysis_series
      )
    })
    
    # Descriptive Statistics Table
    output$desc_stats_table <- DT::renderDataTable({
      req(analysis_data())
      
      data_vec <- analysis_data()$data
      series_name <- analysis_data()$series_name
      
      if (length(data_vec) == 0) {
        return(data.frame(Statistic = "No data available", Value = NA))
      }
      
      stats_df <- data.frame(
        Statistic = c("Count", "Mean", "Median", "Std Dev", "Variance", 
                     "Min", "Max", "Range", "Skewness", "Kurtosis",
                     "Q1", "Q3", "IQR", "Jarque-Bera p-value"),
        Value = c(
          length(data_vec),
          round(mean(data_vec, na.rm = TRUE), 4),
          round(median(data_vec, na.rm = TRUE), 4),
          round(sd(data_vec, na.rm = TRUE), 4),
          round(var(data_vec, na.rm = TRUE), 4),
          round(min(data_vec, na.rm = TRUE), 4),
          round(max(data_vec, na.rm = TRUE), 4),
          round(max(data_vec, na.rm = TRUE) - min(data_vec, na.rm = TRUE), 4),
          round(e1071::skewness(data_vec, na.rm = TRUE), 4),
          round(e1071::kurtosis(data_vec, na.rm = TRUE), 4),
          round(quantile(data_vec, 0.25, na.rm = TRUE), 4),
          round(quantile(data_vec, 0.75, na.rm = TRUE), 4),
          round(IQR(data_vec, na.rm = TRUE), 4),
          tryCatch({
            jb_test <- tseries::jarque.bera.test(data_vec)
            round(jb_test$p.value, 4)
          }, error = function(e) NA)
        )
      )
      
      DT::datatable(stats_df, 
                    options = list(pageLength = 15, dom = 't'),
                    caption = paste("Descriptive Statistics for", series_name))
    })
    
    # Distribution Plot
    output$distribution_plot <- renderPlotly({
      req(analysis_data())
      
      data_vec <- analysis_data()$data
      series_name <- analysis_data()$series_name
      
      create_distribution_plot(data_vec, series_name, "Distribution Plot")
    })
    
    # ACF Plot
    output$acf_plot <- renderPlotly({
      req(analysis_data(), input$max_lags)
      
      data_vec <- analysis_data()$data
      series_name <- analysis_data()$series_name
      
      # Determine maximum lags (limited by user input and data length)
      max_possible_lags <- floor(length(data_vec) / 4)
      selected_lags <- min(input$max_lags, max_possible_lags, 50)
      
      # Create ACF plot with consistent styling
      create_acf_pacf_plot(data_vec, selected_lags, ci = 0.95, plot_type = "ACF",
                            title = paste("Autocorrelation -", series_name),
                            subtitle = paste("Max Lags:", selected_lags),
                            yaxis_title = "ACF",
                            xaxis_title = "Lag")
    })
    
    # PACF Plot
    output$pacf_plot <- renderPlotly({
      req(analysis_data(), input$max_lags)
      
      data_vec <- analysis_data()$data
      series_name <- analysis_data()$series_name
      
      # Determine maximum lags (limited by user input and data length)
      max_possible_lags <- floor(length(data_vec) / 4)
      selected_lags <- min(input$max_lags, max_possible_lags, 50)
      
      # Create ACF plot with consistent styling
      create_acf_pacf_plot(data_vec, selected_lags, ci = 0.95, plot_type = "PACF",
                            title = paste("Partial Autocorrelation -", series_name),
                            subtitle = paste("Max Lags:", selected_lags),
                            yaxis_title = "PACF",
                            xaxis_title = "Lag")
    })
    
    # Statistical Tests Table
    output$tests_table <- DT::renderDataTable({
      req(analysis_data())
      
      data_vec <- analysis_data()$data
      series_name <- analysis_data()$series_name
      
      if (length(data_vec) < 10) {
        return(data.frame(Test = "Insufficient data", Statistic = NA, p_value = NA))
      }
      
      tests_df <- data.frame(
        Test = character(),
        Statistic = numeric(),
        p_value = numeric(),
        stringsAsFactors = FALSE
      )
      
      # Ljung-Box Test
      tryCatch({
        lb_test <- Box.test(data_vec, lag = min(10, length(data_vec)/4), type = "Ljung-Box")
        tests_df <- rbind(tests_df, data.frame(
          Test = "Ljung-Box (Serial Correlation)",
          Statistic = round(lb_test$statistic, 4),
          p_value = round(lb_test$p.value, 4)
        ))
      }, error = function(e) NULL)
      
      # Shapiro-Wilk Test (if sample size <= 5000)
      if (length(data_vec) <= 5000) {
        tryCatch({
          sw_test <- shapiro.test(data_vec)
          tests_df <- rbind(tests_df, data.frame(
            Test = "Shapiro-Wilk (Normality)",
            Statistic = round(sw_test$statistic, 4),
            p_value = round(sw_test$p.value, 4)
          ))
        }, error = function(e) NULL)
      }
      
      # Runs Test
      tryCatch({
        runs_test <- randtests::runs.test(data_vec)
        tests_df <- rbind(tests_df, data.frame(
          Test = "Runs Test (Randomness)",
          Statistic = round(runs_test$statistic, 4),
          p_value = round(runs_test$p.value, 4)
        ))
      }, error = function(e) NULL)
      
      DT::datatable(tests_df, 
                    options = list(pageLength = 10, dom = 't'),
                    caption = paste("Statistical Tests for", series_name))
    })
    
    # ADF Test Table
    output$adf_table <- DT::renderDataTable({
      req(analysis_data())
      
      data_vec <- analysis_data()$data
      series_name <- analysis_data()$series_name
      
      if (length(data_vec) < 10) {
        return(data.frame(Test = "Insufficient data", Statistic = NA, p_value = NA))
      }
      
      adf_results <- data.frame(
        Type = character(),
        Statistic = numeric(),
        p_value = numeric(),
        Conclusion = character(),
        stringsAsFactors = FALSE
      )
      
      # ADF Test with different specifications
      tryCatch({
        # ADF without trend or drift
        adf_none <- tseries::adf.test(data_vec, alternative = "stationary", k = 0)
        conclusion_none <- ifelse(adf_none$p.value < 0.05, "Stationary", "Non-stationary")
        
        adf_results <- rbind(adf_results, data.frame(
          Type = "ADF (no trend/drift)",
          Statistic = round(adf_none$statistic, 4),
          p_value = round(adf_none$p.value, 4),
          Conclusion = conclusion_none
        ))
      }, error = function(e) NULL)
      
      DT::datatable(adf_results, 
                    options = list(pageLength = 10, dom = 't'),
                    caption = paste("Augmented Dickey-Fuller Test for", series_name))
    })
    
    # KPSS Test Table
    output$kpss_table <- DT::renderDataTable({
      req(analysis_data())
      
      data_vec <- analysis_data()$data
      series_name <- analysis_data()$series_name
      
      if (length(data_vec) < 10) {
        return(data.frame(Test = "Insufficient data", Statistic = NA, p_value = NA))
      }
      
      kpss_results <- data.frame(
        Type = character(),
        Statistic = numeric(),
        p_value = numeric(),
        Conclusion = character(),
        stringsAsFactors = FALSE
      )
      
      # KPSS Test
      tryCatch({
        kpss_test <- tseries::kpss.test(data_vec, null = "Level")
        conclusion_kpss <- ifelse(kpss_test$p.value < 0.05, "Non-stationary", "Stationary")
        
        kpss_results <- rbind(kpss_results, data.frame(
          Type = "KPSS (Level stationary)",
          Statistic = round(kpss_test$statistic, 4),
          p_value = round(kpss_test$p.value, 4),
          Conclusion = conclusion_kpss
        ))
      }, error = function(e) NULL)
      
      DT::datatable(kpss_results, 
                    options = list(pageLength = 10, dom = 't'),
                    caption = paste("KPSS Test for", series_name))
    })
    
    # Return the filtered data and selected series for use by other modules
    return(list(
      filtered_data = filtered_data,
      comp_returns = comp_returns,
      selected_series = reactive({ input$selected_series })
    ))
  })
}