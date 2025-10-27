# VAR Bayesian Estimation Submodule
# Implements Bayesian VAR with Minnesota priors

# VAR Bayesian Estimation UI (Simplified)
defineVARBayesianEstimationUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(4,
        h4("Bayesian VAR Parameters"),
        numericInput(ns("bvar_order"), "VAR Order:", 
                    value = 3, min = 1, max = 10, step = 1),
        
        h5("Minnesota Prior Settings"),
        numericInput(ns("lambda1"), "λ₁ (Overall Tightness):", 
                    value = 0.2, min = 0.01, max = 1, step = 0.01),
        numericInput(ns("lambda2"), "λ₂ (Cross-variable Tightness):", 
                    value = 0.5, min = 0.01, max = 1, step = 0.01),
        numericInput(ns("lambda3"), "λ₃ (Lag Decay):", 
                    value = 1, min = 0.5, max = 2, step = 0.1),
        
        h5("MCMC Settings"),
        numericInput(ns("iterations"), "Iterations:", 
                    value = 10000, min = 5000, max = 50000, step = 1000),
        numericInput(ns("burnin"), "Burn-in:", 
                    value = 5000, min = 1000, max = 10000, step = 500),
        
        br(),
        actionButton(ns("run_bayesian_var"), "Estimate Bayesian VAR", 
                    class = "btn-success", style = "width: 100%;")
      ),
      column(8,
        h4("Bayesian VAR Model Summary"),
        verbatimTextOutput(ns("bvar_summary"))
      )
    )
  )
}

# VAR Bayesian Estimation Server (Simplified)
defineVARBayesianEstimationServer <- function(id, var_data_reactive, values) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Simple reactive value to store the BVAR model
    bvar_model <- reactiveVal(NULL)
    
    # Update VAR order when optimal order is determined
    observe({
      req(values$optimal_order)
      updateNumericInput(session, "bvar_order", value = values$optimal_order)
    })
    
    # Run Bayesian VAR Estimation (Simplified)
    observeEvent(input$run_bayesian_var, {
      req(var_data_reactive(), input$bvar_order)
      
      showNotification("Running Bayesian VAR estimation...", type = "message", duration = 5)
      
      tryCatch({
        # Get pre-processed data 
        z <- as.matrix(var_data_reactive())
        
        if (is.null(z) || nrow(z) < input$bvar_order * ncol(z) + 10) {
          showNotification("Insufficient data for Bayesian VAR estimation", type = "error")
          return()
        }
        
        # Create time series object
        data_ts <- ts(z)
        
        # Generate Bayesian VAR model specification
        bvar_spec <- bvartools::gen_var(
          data = data_ts,
          p = input$bvar_order,
          deterministic = "const",
          iterations = input$iterations,
          burnin = input$burnin
        )
        
        # Set Minnesota priors (simplified)
        bvar_spec <- bvartools::add_priors(bvar_spec,
          coef = list(minnesota = list(
            kappa0 = input$lambda1^2,
            kappa1 = input$lambda2^2,
            kappa2 = input$lambda3,
            kappa3 = 10000^2/input$lambda1^2
          )),
          sigma = list(df = 3, scale = 1)
        )
        
        # Estimate the model
        estimated_bvar <- bvartools::draw_posterior(bvar_spec)
        
        # Store the model in the reactive value
        bvar_model(estimated_bvar)
        
        # Print summary to console
        cat("=== Bayesian VAR Model Summary ===\n")
        print(summary(estimated_bvar))
        cat("===================================\n")
        
        showNotification("Bayesian VAR estimation completed!", type = "message")
        
      }, error = function(e) {
        showNotification(paste("Error:", e$message), type = "error")
        cat("BVAR Error:", e$message, "\n")
      })
    })
    
    # Simple BVAR Summary Output
    output$bvar_summary <- renderText({
      req(bvar_model())
      
      tryCatch({
        model <- bvar_model()
        
        # Capture the summary output as text
        summary_output <- capture.output(summary(model))
        paste(summary_output, collapse = "\n")
        
      }, error = function(e) {
        paste("Error generating summary:", e$message)
      })
    })
  })
}