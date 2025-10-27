# Define server logic for the Shiny app
server <- function(input, output, session) {
    defineHomeServer("home")
    
    # Get filtered data from series module
    series_data <- defineSeriesServer("series")
    
    # Pass filtered data to VAR analysis module
    defineVARAnalysisServer("var_analysis", series_filtered_data = function() {
      if (is.null(series_data)) return(NULL)
      return(series_data)
    })
    
    defineStocksServer("stocks")
    defineUnemploymentServer("unemployment")
}