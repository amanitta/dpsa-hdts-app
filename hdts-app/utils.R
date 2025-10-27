# Utility functions for plotting and common operations

# Common theme and layout for plotly charts - matches series_select style
get_plotly_theme <- function(fig, title = "", subtitle = "", xaxis_title = "Date", yaxis_title = "Value") {
  fig <- fig %>% layout(
    title = list(
      text = if (subtitle != "") paste0(title, "<br><sub>", subtitle, "</sub>") else title,
      font = list(color = "white", size = 16),
      x = 0.5,
      xanchor = "center"
    ),
    plot_bgcolor = "#1e1e1e",
    paper_bgcolor = "#1e1e1e",
    font = list(color = "white"),
    margin = list(t = 60, b = 60, l = 60, r = 40),
    xaxis = list(
      title = xaxis_title,
      gridcolor = "gray",
      zerolinecolor = "gray"
    ),
    yaxis = list(
      title = yaxis_title,
      gridcolor = "gray",
      zerolinecolor = "gray"
    ),
    legend = list(
      yanchor = 'bottom',
      xanchor = 'center',
      y = -.4, x = 0.5, orientation = 'h',
      bgcolor = "rgba(0,0,0,0)",
      font = list(color = "white")
    )
  )
  
  fig
}

# Create time series plot with consistent styling - matches series_select approach
create_time_series_plot <- function(data, x_col, y_cols, names_mapping = NULL, title, 
                                   subtitle = "", yaxis_title = "Value", xaxis_title = "Date") {
  p <- plot_ly()
  
  # Use provided names mapping or default to column names
  if (is.null(names_mapping)) {
    names_mapping <- setNames(y_cols, y_cols)
  }
  
  for (col_name in y_cols) {
    if (col_name %in% names(data)) {
      # Get data, removing NA values (like series_select)
      y_data <- data[[col_name]]
      x_data <- data[[x_col]]
      
      # Remove rows where y_data is NA
      valid_indices <- !is.na(y_data)
      y_clean <- y_data[valid_indices]
      x_clean <- x_data[valid_indices]
      
      display_name <- names_mapping[col_name]
      if (is.na(display_name)) display_name <- col_name
      
      p <- p %>% add_lines(
        x = x_clean,
        y = y_clean,
        name = display_name,
        hovertemplate = paste(
          "Date: %{x}<br>",
          yaxis_title, ": %{y}<br>",
          "Series: ", display_name, "<br>",
          "<extra></extra>"
        )
      )
    }
  }
  
  get_plotly_theme(p, title, subtitle, xaxis_title, yaxis_title)
}

# Create distribution plot
create_distribution_plot <- function(data, series_name, title, 
                                   subtitle = "", yaxis_title = "Density", xaxis_title = "Value") {
  # Remove NAs
  clean_data <- data[!is.na(data)]
  
  # Calculate statistics
  data_mean <- mean(clean_data)
  data_sd <- sd(clean_data)
  data_min <- min(clean_data)
  data_max <- max(clean_data)
  
  # Create histogram
  p <- plot_ly() %>%
    add_histogram(
      x = clean_data,
      histnorm = "probability density",
      name = "Data Distribution",
      marker = list(color = "#2E86AB", opacity = 0.7),
      hovertemplate = paste(
        "Bin: %{x}<br>",
        "Density: %{y}<br>",
        "<extra></extra>"
      )
    )
  
  # Add normal distribution overlay
  x_range <- seq(data_min - 0.5 * data_sd, data_max + 0.5 * data_sd, length.out = 200)
  normal_density <- dnorm(x_range, mean = data_mean, sd = data_sd)
  
  p <- p %>% add_lines(
    x = x_range,
    y = normal_density,
    name = "Normal Distribution",
    line = list(color = "#F18F01", width = 3),
    hovertemplate = paste(
      "Value: %{x}<br>",
      "Normal Density: %{y}<br>",
      "<extra></extra>"
    )
  )
  
  get_plotly_theme(p, title, subtitle, xaxis_title, yaxis_title)  
}

# Create ACF/PACF plot with consistent styling
create_acf_pacf_plot <- function(series, lags, ci = 0.95, plot_type = "ACF", 
                              title, subtitle, yaxis_title = "", xaxis_title = "") {
  tryCatch({
    # Remove NA values
    clean_series <- series[!is.na(series)]
    
    if (length(clean_series) < 10) {
      return(create_error_plot("Insufficient data"))
    }
    
    # Calculate ACF or PACF
    if (plot_type == "ACF") {
      result <- stats::acf(clean_series, lag.max = lags, plot = FALSE)
      y_label <- "Autocorrelation"
      line_color <- "#3498db"
    } else {
      result <- stats::pacf(clean_series, lag.max = lags, plot = FALSE)
      y_label <- "Partial Autocorrelation"
      line_color <- "#e74c3c"
    }
    
    # Create data frame
    df <- data.frame(
      lag = as.numeric(result$lag),
      value = as.numeric(result$acf)
    )
    
    # Confidence intervals
    ci <- qnorm(ci) / sqrt(length(clean_series))
    
    p <- plot_ly()
    
    # Add confidence interval lines
    max_lag <- max(df$lag)
    start_lag <- if (plot_type == "ACF") 0 else 1
    
    p <- p %>% add_lines(
      x = c(start_lag, max_lag), 
      y = c(ci, ci), 
      line = list(color = "gray", dash = "dash", width = 1), 
      name = paste0(ci * 100,"% CI"), 
      showlegend = FALSE,
      hoverinfo = "skip"
    ) %>% add_lines(
      x = c(start_lag, max_lag), 
      y = c(-ci, -ci), 
      line = list(color = "gray", dash = "dash", width = 1), 
      showlegend = FALSE,
      hoverinfo = "skip"
    )
    
    # Add bars (segments from 0 to value)
    for (i in seq_len(nrow(df))) {
      p <- p %>% add_segments(
        x = df$lag[i], xend = df$lag[i],
        y = 0, yend = df$value[i],
        line = list(color = line_color, width = 3),
        showlegend = FALSE,
        hoverinfo = "skip"
      )
    }
    
    # Add points
    p <- p %>% add_markers(
      x = df$lag,
      y = df$value,
      marker = list(color = line_color, size = 6),
      name = plot_type,
      hovertemplate = paste0("Lag: %{x}<br>", y_label, ": %{y:.4f}<extra></extra>")
    )
    
    get_plotly_theme(p, title, subtitle, xaxis_title, yaxis_title)  
    
  }, error = function(e) {
    create_error_plot(paste("Errore:", e$message))
  })
}

# Create error plot with consistent styling
create_error_plot <- function(message) {
  plot_ly() %>% 
    add_text(
      text = message, 
      x = 0.5, y = 0.5, 
      textfont = list(color = "white", size = 14),
      showlegend = FALSE
    ) %>%
    layout(get_plotly_theme("", "", "", ""))
}

# Transform data based on type
transform_returns_data <- function(data, transform_type) {
  switch(transform_type,
    "abs_returns" = abs(data),
    "squared_returns" = data^2,
    "absolute" = abs(data),     # backward compatibility
    "squared" = data^2,         # backward compatibility
    data  # default: return original (for "returns")
  )
}

# Get transform title suffix
get_transform_title <- function(transform_type, base_title = "Log Returns") {
  switch(transform_type,
    "abs_returns" = paste(base_title, " - Absolute"),
    "squared_returns" = paste(base_title, " - Squared"),
    "absolute" = paste(base_title, " - Absolute"),      # backward compatibility
    "squared" = paste(base_title, " - Squared"),     # backward compatibility
    base_title  # default for "returns"
  )
}

# fredq trasnformation copied from file -- cannot export package to shinylive
fredqd <- function (file = "", date_start = NULL, date_end = NULL, transform = TRUE) 
{
    if (!is.logical(transform)) 
        stop("'transform' must be logical.")
    if ((class(date_start) != "Date") && (!is.null(date_start))) 
        stop("'date_start' must be Date or NULL.")
    if ((class(date_end) != "Date") && (!is.null(date_end))) 
        stop("'date_end' must be Date or NULL.")
    if (class(date_start) == "Date") {
        if (as.numeric(format(date_start, "%d")) != 1) 
            stop("'date_start' must be Date whose day is 1.")
        if (!as.numeric(format(date_start, "%m")) %in% c(3, 6, 
            9, 12)) 
            stop("'date_start' must be Date whose month is March, June,\n           September, or December.")
        if (date_start < as.Date("1959-03-01")) 
            stop("'date_start' must be later than 1959-03-01.")
    }
    if (class(date_end) == "Date") {
        if (as.numeric(format(date_end, "%d")) != 1) 
            stop("'date_end' must be Date whose day is 1.")
        if (!as.numeric(format(date_end, "%m")) %in% c(3, 6, 
            9, 12)) 
            stop("'date_end' must be Date whose month is March, June,\n           September, or December.")
    }
    rawdata <- readr::read_csv(file, col_names = FALSE, col_types = cols(X1 = col_date(format = "%m/%d/%Y")), 
        skip = 3)
    rawdata <- as.data.frame(rawdata)
    row_to_remove = c()
    for (row in (nrow(rawdata) - 20):nrow(rawdata)) {
        if (!any(is.finite(unlist(rawdata[row, ])))) {
            row_to_remove = c(row_to_remove, row)
        }
    }
    if (length(row_to_remove) > 0) {
        rawdata = rawdata[-row_to_remove, ]
    }
    attrdata <- utils::read.csv(file, header = FALSE, nrows = 3)
    header <- c("date", unlist(attrdata[1, 2:ncol(attrdata)]))
    colnames(rawdata) <- header
    tcode <- unlist(attrdata[3, 2:ncol(attrdata)])
    transxf <- function(x, tcode) {
        n <- length(x)
        small <- 1e-06
        y <- rep(NA, n)
        y1 <- rep(NA, n)
        if (tcode == 1) {
            y <- x
        }
        else if (tcode == 2) {
            y[2:n] <- x[2:n] - x[1:(n - 1)]
        }
        else if (tcode == 3) {
            y[3:n] <- x[3:n] - 2 * x[2:(n - 1)] + x[1:(n - 2)]
        }
        else if (tcode == 4) {
            if (min(x, na.rm = TRUE) > small) 
                y <- log(x)
        }
        else if (tcode == 5) {
            if (min(x, na.rm = TRUE) > small) {
                x <- log(x)
                y[2:n] <- x[2:n] - x[1:(n - 1)]
            }
        }
        else if (tcode == 6) {
            if (min(x, na.rm = TRUE) > small) {
                x <- log(x)
                y[3:n] <- x[3:n] - 2 * x[2:(n - 1)] + x[1:(n - 
                  2)]
            }
        }
        else if (tcode == 7) {
            y1[2:n] <- (x[2:n] - x[1:(n - 1)])/x[1:(n - 1)]
            y[3:n] <- y1[3:n] - y1[2:(n - 1)]
        }
        return(y)
    }
    if (transform) {
        N <- ncol(rawdata)
        data <- rawdata
        data[, 2:N] <- NA
        for (i in 2:N) {
            temp <- transxf(rawdata[, i], tcode[i - 1])
            data[, i] <- temp
        }
    }
    else {
        data <- rawdata
    }
    if (is.null(date_start)) 
        date_start <- as.Date("1959-03-01")
    if (is.null(date_end)) 
        date_end <- data[, 1][nrow(data)]
    index_start <- which.max(data[, 1] == date_start)
    index_end <- which.max(data[, 1] == date_end)
    outdata <- data[index_start:index_end, ]
    class(outdata) <- c("data.frame", "fredqd")
    return(outdata)
}
