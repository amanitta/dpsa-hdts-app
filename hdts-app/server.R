# Define server logic for the Shiny app
server <- function(input, output, session) {
    defineHomeServer("home")
    defineSeriesServer("series")
    defineStocksServer("stocks")
    defineUnemploymentServer("unemployment")
}