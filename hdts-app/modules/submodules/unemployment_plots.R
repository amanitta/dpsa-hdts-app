# Unemployment Plots Submodule UI
defineUnemploymentPlotsUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(4, 
        h4("State Selection"),
        uiOutput(ns("state_select"))
      ),
      column(4, 
        h4("Date Range"),
        uiOutput(ns("date_range_select"))
      ),
      column(4, 
        h4("Display Options"),
        br(),
        checkboxInput(ns("show_first_diff"), "Show First Differences", value = TRUE)
      )
    ),
    
    br(),
    
    fluidRow(
      column(12, 
        plotlyOutput(ns("unemployment_plot"), height = "500px")
      )
    ),
    
    br(),
    
    fluidRow(
      column(12, 
        h4("Summary Statistics"),
        DT::dataTableOutput(ns("summary_table"))
      )
    )
  )
}

# Unemployment Plots Submodule Server
defineUnemploymentPlotsServer <- function(id, input_file) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Load unemployment data
    unemployment_data <- reactive({
      req(input_file)
      
      if (!file.exists(input_file)) {
        return(NULL)
      }
      
      # Read the data
      tryCatch({
        data <- read.table(input_file, header = TRUE)
     
        # Calculate first differences
        first_diff <- diffM(data)

        # Create date sequence (assuming monthly data starting from 1976)
        start_date <- as.Date("1976-02-01")
        date_series <- seq(start_date, by = "month", length.out = nrow(first_diff))
        
        data <- cbind(data.frame(date = date_series), first_diff)

        return(data)
      }, error = function(e) {
        showNotification(paste("Error reading unemployment data:", e$message), type = "error")
        return(NULL)
      })
    })
    
    # Create state selection UI
    output$state_select <- renderUI({
      req(unemployment_data())
      
      states <- colnames(unemployment_data())[-1]
      
      shinyWidgets::pickerInput(
        ns("selected_states"),
        "Select States to Plot:",
        choices = setNames(states, states),
        selected = NULL, # head(states, 5),  # Default to first 5 states
        multiple = TRUE,
        options = list(
          `actions-box` = TRUE,  # Add "Select All" and "Deselect All" buttons
          `live-search` = TRUE   # Enable search functionality
        )
      )
    })
    
    # Create date range selection UI
    output$date_range_select <- renderUI({
      req(unemployment_data())
      
      date_range <- range(unemployment_data()$date, na.rm = TRUE)
      
      dateRangeInput(
        ns("date_range"),
        "Date Range:",
        start = date_range[1],
        end = date_range[2],
        min = date_range[1],
        max = date_range[2]
      )
    })
    
    # Filter data based on selections
    filtered_data <- reactive({
      req(unemployment_data(), input$selected_states, input$date_range)
      
      # Validate inputs
      if (is.null(input$selected_states) || length(input$selected_states) == 0) {
        return(NULL)
      }
      
      all_data <- unemployment_data()
      
      # Filter by date range and select columns for the chosen states
      filtered <- all_data[
        all_data$date >= input$date_range[1] &
        all_data$date <= input$date_range[2], 
        c("date", input$selected_states)
      ]
      
      return(filtered)
    })
    
    # Create unemployment rate plot
    output$unemployment_plot <- renderPlotly({
      req(filtered_data())
      
      plot_data <- filtered_data()

      create_time_series_plot(
        data = plot_data,
        x_col = "date",
        y_cols = input$selected_states,
        title = "Variazione del Tasso di Disoccupazione",
        yaxis_title = "Variazione (%)"
      )
    })
    
    # Create summary statistics table
    output$summary_table <- DT::renderDataTable({
      req(filtered_data())

            # Reshape the data to long format for plotting
      filtered <- tidyr::pivot_longer(
        filtered_data(), 
        cols = -date, 
        names_to = "state", 
        values_to = "first_difference"
      )
      
      states <- unique(filtered$state)
      
      # Calculate summary statistics for each state
      summary_list <- lapply(states, function(s) {
        state_data <- filtered[filtered$state == s, ]
        
        if (input$show_first_diff) {
          # Statistics for first differences
          values <- state_data$first_difference[!is.na(state_data$first_difference)]
          var_name <- "First Diff"
          
          if (length(values) > 0) {
            # Get latest first difference
            latest_idx <- which.max(state_data$date[!is.na(state_data$first_difference)])
            latest_value <- state_data$first_difference[!is.na(state_data$first_difference)][latest_idx]
            
            data.frame(
              State = s,
              `Mean` = round(mean(values), 3),
              `Median` = round(median(values), 3),
              `Min` = round(min(values), 3),
              `Max` = round(max(values), 3),
              `Std Dev` = round(sd(values), 3),
              `Latest` = round(latest_value, 3),
              `Observations` = length(values),
              stringsAsFactors = FALSE,
              check.names = FALSE
            )
          } else {
            data.frame(
              State = s,
              `Mean First Diff` = NA,
              `Median First Diff` = NA,
              `Min First Diff` = NA,
              `Max First Diff` = NA,
              `Std Dev` = NA,
              `Latest First Diff` = NA,
              `Observations` = 0,
              stringsAsFactors = FALSE,
              check.names = FALSE
            )
          }
        } else {
          # Statistics for unemployment rates
          unemployment_rates <- state_data$unemployment_rate[!is.na(state_data$unemployment_rate)]
          
          if (length(unemployment_rates) > 0) {
            # Get latest date for this state
            latest_idx <- which.max(state_data$date)
            latest_rate <- state_data$unemployment_rate[latest_idx]
            
            data.frame(
              State = s,
              `Mean Rate` = round(mean(unemployment_rates), 2),
              `Median Rate` = round(median(unemployment_rates), 2),
              `Min Rate` = round(min(unemployment_rates), 2),
              `Max Rate` = round(max(unemployment_rates), 2),
              `Std Dev` = round(sd(unemployment_rates), 2),
              `Latest Rate` = round(latest_rate, 2),
              `Observations` = length(unemployment_rates),
              stringsAsFactors = FALSE,
              check.names = FALSE
            )
          } else {
            data.frame(
              State = s,
              `Mean Rate` = NA,
              `Median Rate` = NA,
              `Min Rate` = NA,
              `Max Rate` = NA,
              `Std Dev` = NA,
              `Latest Rate` = NA,
              `Observations` = 0,
              stringsAsFactors = FALSE,
              check.names = FALSE
            )
          }
        }
      })
      
      summary_stats <- do.call(rbind, summary_list)
      
      DT::datatable(
        summary_stats,
        options = list(
          pageLength = 15,
          scrollX = TRUE,
          dom = 'ltip'
        ),
        class = 'cell-border stripe hover',
        rownames = FALSE
      ) %>%
        DT::formatStyle(columns = colnames(summary_stats), fontSize = '12px')
    })
  })
}
