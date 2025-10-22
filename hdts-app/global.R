library(shinydashboard)
library(shinyjs)
library(ggplot2)
# library(patchwork)
library(plotly)
library(dplyr)
library(zoo)
library(readxl)
library(tidyverse)
# library(duckdb)
library(glue)
library(DT)
# library(fbi)
library(shinyWidgets)

# Time series analysis packages
library(tseries)  # For ADF, KPSS tests
library(e1071)    # For skewness, kurtosis
library(randtests) # For runs test

# Stock analysis packages
library(rugarch)  # For GARCH models  
library(rmgarch)  # For multivariate GARCH (DCC)

# Unemployment analysis packages
library(MTS)      # For Stock and Watson forecasting

# Load utility functions
source("utils.R")

source("modules/series.R")
source("modules/home.R")
source("modules/stocks.R")
source("modules/unemployment.R")