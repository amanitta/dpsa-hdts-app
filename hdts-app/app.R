# install.packages(c("shiny", "shinydashboard", "shinyjs", "ggplot2", "plotly", "dplyr", "readxl", "tidyverse", "glue"))
library(shiny)

options(shiny.port = 4384, shiny.autoreload = TRUE)
setwd("c:/Users/M033247/GitLab/dspa-dg-project/HDTS/project/code/shiny_app")

source("global.R")
source("ui.R")
source("server.R")

# Run the Shiny app
shinyApp(
  ui = ui,
  server = server,
  options = list(
    port = 4384,
    # launch.browser = TRUE,
    host = "127.0.0.1"
  )
)

# run from terminal with: Rscript app.R