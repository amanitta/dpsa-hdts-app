# VAR Order Selection Submodule
# Implements information criteria for VAR order selection

# VAR Order Selection UI
defineVAROrderSelectionUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(4,
        h4("Order Selection Parameters"),
        numericInput(ns("max_order"), "Maximum Order to Test:", 
                    value = 8, min = 1, max = 15, step = 1),
        br(),
        actionButton(ns("run_order_selection"), "Run Order Selection", 
                    class = "btn-primary", style = "width: 100%;"),
        br(), br(),
        h4("Recommended Order"),
        verbatimTextOutput(ns("recommended_order"))
      ),
      column(8,
        h4("Information Criteria Comparison"),
        plotlyOutput(ns("ic_plot"))
      )
    )
  )
}

# VAR Order Selection Server
defineVAROrderSelectionServer <- function(id, var_data_reactive, values) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Reactive values for order selection results
    order_results <- reactiveValues(
      ic_results = NULL,
      recommended_order = NULL,
      stationarity_tests = NULL
    )
    
    # Run order selection
    observeEvent(input$run_order_selection, {
      req(var_data_reactive())
      
      showNotification("Running VAR order selection using VARorder...", type = "message")
      
      tryCatch({
        # Get pre-processed data (already excludes date column and is cleaned)
        z <- var_data_reactive()
        
        if (is.null(z) || nrow(z) < 10) {
          showNotification("Insufficient data for VAR order selection", type = "error")
          return()
        }
        
        # Use VARorder function from MTS package - this gives all criteria at once
        ic_matrix <- VARorder(z, maxp = input$max_order, output=FALSE)
                
        # Convert to data frame with proper column names
        ic_results <- data.frame(
          Order = 1:length(ic_matrix$aic),
          AIC = ic_matrix$aic,
          BIC = ic_matrix$bic,
          HQ = ic_matrix$hq
        )
        
        # Find optimal orders (VARorder uses minimum criteria)
        optimal_aic <- which.min(ic_results$AIC)
        optimal_bic <- which.min(ic_results$BIC) 
        optimal_hq <- which.min(ic_results$HQ)
        
        # Store results
        order_results$ic_results <- ic_results
        order_results$recommended_order <- list(
          AIC = optimal_aic,
          BIC = optimal_bic,
          HQ = optimal_hq
        )
        
        # Update global values
        values$optimal_order <- optimal_bic  # Use BIC as default
        values$var_data <- z
        
        showNotification(paste("Order selection completed. BIC recommends order:", optimal_bic), 
                        type = "message")
        
        # Print results to console for debugging
        cat("VARorder results:\n")
        print(ic_matrix)
        
      }, error = function(e) {
        showNotification(paste("Error in order selection:", e$message), type = "error")
      })
    })
    
    # Information Criteria Plot
    output$ic_plot <- renderPlotly({
      req(order_results$ic_results)
      
      ic_data <- order_results$ic_results
      
      p <- plot_ly(data = ic_data, x = ~Order) %>%
        add_lines(y = ~AIC, name = "AIC", line = list(color = "#e74c3c", width = 3)) %>%
        add_lines(y = ~BIC, name = "BIC", line = list(color = "#3498db", width = 3)) %>%
        add_lines(y = ~HQ, name = "Hannan-Quinn", line = list(color = "#2ecc71", width = 3)) %>%
        
        # Mark optimal points
        add_markers(x = order_results$recommended_order$AIC, 
                   y = ic_data$AIC[order_results$recommended_order$AIC],
                   marker = list(color = "#e74c3c", size = 12, symbol = "diamond"),
                   name = paste("Optimal AIC (Order", order_results$recommended_order$AIC, ")"),
                   showlegend = FALSE) %>%
        add_markers(x = order_results$recommended_order$BIC, 
                   y = ic_data$BIC[order_results$recommended_order$BIC],
                   marker = list(color = "#3498db", size = 12, symbol = "diamond"),
                   name = paste("Optimal BIC (Order", order_results$recommended_order$BIC, ")"),
                   showlegend = FALSE) %>%
        add_markers(x = order_results$recommended_order$HQ, 
                   y = ic_data$HQ[order_results$recommended_order$HQ],
                   marker = list(color = "#2ecc71", size = 12, symbol = "diamond"),
                   name = paste("Optimal HQ (Order", order_results$recommended_order$HQ, ")"),
                   showlegend = FALSE)

        get_plotly_theme(p, title="Information Criteria for VAR Order Selection", xaxis_title = "VAR Order", yaxis_title = "IC Value")
    })
    
    # Recommended Order Text
    output$recommended_order <- renderText({
      req(order_results$recommended_order)
      
      rec <- order_results$recommended_order
      paste0(
        "Results from MTS::VARorder():\n\n",
        "AIC recommends order: ", rec$AIC, "\n",
        "BIC recommends order: ", rec$BIC, "\n", 
        "HQ recommends order: ", rec$HQ, "\n\n",
        "Default selection (BIC): ", rec$BIC, "\n\n",
        "Note: BIC tends to select more parsimonious models\n",
        "and is generally preferred for model selection."
      )
    })
  })
}