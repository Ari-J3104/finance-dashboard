get_stock_history <-
function(tickers, refresh = FALSE) 
  {

  tickers <- unique(toupper(trimws(as.character(tickers))))
  tickers <- tickers[!is.na(tickers) & nzchar(tickers)]

  if (length(tickers) == 0) 
    {
    stop("Please enter at least one ticker.")
  }

  all_data <- lapply(tickers, function(ticker) 
    {

    if (!grepl("^[A-Z0-9^][A-Z0-9.^=_-]*$", ticker)) {
      warning("Invalid ticker: ", ticker)
      return(NULL)
    }

    cache_file <- file.path("data/raw", paste0(ticker, ".rds"))

    # Use today's cached data unless refresh is requested
    use_cache <- file.exists(cache_file) && !refresh &&
      as.Date(file.info(cache_file)$mtime) == Sys.Date()

    if (use_cache) {
      prices <- readRDS(cache_file)
    } else {

      prices <- tryCatch(
        getSymbols(
          Symbols = ticker,
          src = "yahoo",
          from = "1900-01-01",
          to = Sys.Date() + 1,
          periodicity = "daily",
          auto.assign = FALSE
        ),
        error = function(e) {
          warning("Yahoo download failed for ", ticker,
                  ": ", conditionMessage(e))

          # Fall back to older cache if available
          if (file.exists(cache_file)) {
            return(readRDS(cache_file))
          }

          return(NULL)
        }
      )

      if (is.null(prices)) return(NULL)

      saveRDS(prices, cache_file)
    }

    # Convert Yahoo time-series data to a regular data frame
    stock_data <- data.frame(
      date = as.Date(zoo::index(prices)),
      ticker = ticker,
      open = as.numeric(Op(prices)),
      high = as.numeric(Hi(prices)),
      low = as.numeric(Lo(prices)),
      close = as.numeric(Cl(prices)),
      volume = as.numeric(Vo(prices)),
      adjusted = as.numeric(Ad(prices))
    )

    # Sort chronologically and remove duplicate dates
    stock_data <- stock_data[order(stock_data$date), ]
    stock_data <- stock_data[!duplicated(stock_data$date), ]

    message(ticker, ": ", nrow(stock_data),
            " daily records available")

    return(stock_data)
  })

  all_data <- Filter(Negate(is.null), all_data)

  if (length(all_data) == 0) {
    stop("No historical data could be retrieved.")
  }

  combined_data <- do.call(rbind, all_data)
  rownames(combined_data) <- NULL

  return(combined_data)
}
prepare_stock_data <-
function(tickers, refresh = FALSE) {

  # Retrieve available historical data from Yahoo Finance
  stock_data <- get_stock_history(tickers, refresh = refresh)

  # Ensure correct date and numeric formats
  stock_data$date <- as.Date(stock_data$date)

  numeric_cols <- c(
    "open", "high", "low", "close", "volume", "adjusted"
  )

  stock_data[numeric_cols] <- lapply(
    stock_data[numeric_cols], as.numeric
  )

  # Arrange observations by stock and trading date
  stock_data <- stock_data[
    order(stock_data$ticker, stock_data$date),
  ]

  # Remove duplicate stock-date observations
  stock_data <- stock_data[
    !duplicated(stock_data[c("ticker", "date")]),
  ]

  # Process each stock independently
  stock_list <- split(stock_data, stock_data$ticker)

  cleaned_list <- lapply(stock_list, function(df) {

    ticker <- df$ticker[1]
    original_rows <- nrow(df)

    # Keep observations with valid adjusted prices
    df <- df[
      !is.na(df$date) &
      is.finite(df$adjusted) &
      df$adjusted > 0,
    ]

    if (nrow(df) == 0) {
      warning("No usable prices for ", ticker)
      return(NULL)
    }

    # Sort trading days
    df <- df[order(df$date), ]

    # Previous trading day's adjusted price
    previous_price <- c(
      NA_real_,
      head(df$adjusted, -1)
    )

    # Simple daily return
    df$daily_return <- df$adjusted / previous_price - 1

    # Logarithmic daily return
    df$log_return <- log(df$adjusted / previous_price)

    # Store percentage return for reporting
    df$return_pct <- df$daily_return * 100

    # Record how much data was retained
    message(
      ticker, ": ",
      nrow(df), "/", original_rows,
      " valid trading observations (",
      min(df$date), " to ", max(df$date), ")"
    )

    # Save each cleaned stock independently
    saveRDS(
      df,
      file.path("data/processed", paste0(ticker, ".rds"))
    )

    return(df)
  })

  # Remove stocks without usable historical data
  cleaned_list <- Filter(Negate(is.null), cleaned_list)

  if (length(cleaned_list) == 0) {
    stop("No usable stock data after cleaning.")
  }

  # Combine all selected stocks into one dataset
  clean_data <- do.call(rbind, cleaned_list)
  rownames(clean_data) <- NULL

  # Save combined dataset for reporting and EDA
  saveRDS(clean_data, "data/processed/stock_data.rds")

  write.csv(
    clean_data,
    "data/processed/stock_data.csv",
    row.names = FALSE
  )

  message("Data cleaning and return calculations complete.")

  return(clean_data)
}
run_stock_eda <-
function() {

  # Allow users to enter any Yahoo Finance stock tickers
  input <- readline(
    "Enter stock tickers separated by commas: "
  )

  tickers <- trimws(strsplit(toupper(input), ",")[[1]])
  tickers <- unique(tickers[nzchar(tickers)])

  if (length(tickers) == 0) {
    stop("Please enter at least one ticker.")
  }

  # Download, clean, and calculate returns
  stock_data <- prepare_stock_data(tickers)

  # Calculate descriptive statistics for each stock
  stock_groups <- split(stock_data, stock_data$ticker)

  summary_list <- lapply(stock_groups, function(df) {

    returns <- df$daily_return
    returns <- returns[is.finite(returns)]

    if (length(returns) < 2) return(NULL)

    data.frame(
      ticker = df$ticker[1],
      first_date = min(df$date),
      last_date = max(df$date),
      trading_days = nrow(df),

      annual_return_pct = mean(returns) * 252 * 100,

      annual_volatility_pct = sd(returns) * sqrt(252) * 100,

      best_day_pct = max(returns) * 100,
      worst_day_pct = min(returns) * 100,

      positive_days_pct = mean(returns > 0) * 100
    )
  })

  summary_list <- Filter(Negate(is.null), summary_list)

  if (length(summary_list) == 0) {
    stop("Insufficient return data for EDA.")
  }

  eda_summary <- do.call(rbind, summary_list)
  rownames(eda_summary) <- NULL

  # Create date-aligned daily return data
  valid_data <- stock_data[
    stock_data$ticker %in% eda_summary$ticker,
    c("date", "ticker", "daily_return")
  ]

  returns_wide <- reshape(
    valid_data,
    idvar = "date",
    timevar = "ticker",
    direction = "wide"
  )

  returns_wide <- returns_wide[
    order(returns_wide$date),
  ]

  # Correlation matrix using overlapping trading dates
  return_matrix <- as.matrix(
    returns_wide[, -1, drop = FALSE]
  )

  colnames(return_matrix) <- sub(
    "^daily_return\\.", "", colnames(return_matrix)
  )

  correlation_matrix <- cor(
    return_matrix,
    use = "pairwise.complete.obs"
  )

  # Require at least 60 shared observations for correlation
  for (i in seq_len(ncol(return_matrix))) {
    for (j in seq_len(ncol(return_matrix))) {

      overlap <- sum(
        is.finite(return_matrix[, i]) &
        is.finite(return_matrix[, j])
      )

      if (overlap < 60) {
        correlation_matrix[i, j] <- NA_real_
      }
    }
  }

  # Save EDA outputs for Quarto and dashboard
  dir.create("data/eda", recursive = TRUE,
             showWarnings = FALSE)

  write.csv(
    eda_summary,
    "data/eda/summary_statistics.csv",
    row.names = FALSE
  )

  write.csv(
    correlation_matrix,
    "data/eda/correlation_matrix.csv"
  )

  write.csv(
    returns_wide,
    "data/eda/daily_returns_wide.csv",
    row.names = FALSE
  )

  # Display results
  cat("\n===== SUMMARY STATISTICS =====\n")
  print(eda_summary, row.names = FALSE)

  cat("\n===== STOCK CORRELATIONS =====\n")
  print(round(correlation_matrix, 3))

  invisible(list(
    prices = stock_data,
    summary = eda_summary,
    correlations = correlation_matrix,
    returns = returns_wide
  ))
}
create_eda_plots <-
function() {

  # Load cleaned Yahoo Finance data
  stock_data <- readRDS("data/processed/stock_data.rds")

  dir.create("figures/eda", recursive = TRUE,
             showWarnings = FALSE)

  # Consistent visual style for the final project
  plot_theme <- theme_minimal(base_size = 14) +
    theme(
      plot.title = element_text(face = "bold"),
      plot.subtitle = element_text(size = 11),
      legend.position = "bottom",
      panel.grid.minor = element_blank()
    )

  # --------------------------------------------------------
  # PLOT 1: HISTORICAL NORMALIZED STOCK PERFORMANCE
  # --------------------------------------------------------

  # Use the latest first-available date for fair comparison
  first_dates <- aggregate(
    date ~ ticker, data = stock_data, FUN = min
  )

  common_start <- max(first_dates$date)

  performance_data <- stock_data[
    stock_data$date >= common_start, 
  ]

  performance_data <- do.call(
    rbind,
    lapply(split(performance_data,
                 performance_data$ticker), function(df) {

      df <- df[order(df$date), ]

      # Normalize each stock to a starting value of $100
      df$indexed_price <- 100 *
        df$adjusted / df$adjusted[1]

      return(df)
    })
  )

  p1 <- ggplot(
    performance_data,
    aes(x = date, y = indexed_price, color = ticker)
  ) +
    geom_line(linewidth = 0.8) +
    scale_y_log10(labels = scales::label_dollar()) +
    labs(
      title = "Historical Stock Performance",
      subtitle = paste(
        "Indexed to $100 from", common_start,
        "| Logarithmic vertical scale"
      ),
      x = "Trading Date",
      y = "Indexed Value ($)",
      color = "Stock"
    ) +
    plot_theme

  
  
  
  
  
  
# --------------------------------------------------------
# PLOT 2: DAILY RETURN DISTRIBUTIONS
# --------------------------------------------------------

distribution_data <- stock_data[
  is.finite(stock_data$daily_return),
]

distribution_data$return_percent <-
  distribution_data$daily_return * 100

p2 <- ggplot(
  distribution_data,
  aes(x = return_percent)
) +
  geom_density(
    fill = "#4472C4",
    color = "#214F8C",
    alpha = 0.45,
    linewidth = 1
  ) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    color = "red",
    linewidth = 0.8
  ) +
  facet_wrap(~ticker, scales = "free_y") +
  coord_cartesian(xlim = c(-10, 10)) +
  labs(
    title = "Distribution of Daily Stock Returns",
    subtitle = "Historical daily returns | Focus on -10% to +10%",
    x = "Daily Return (%)",
    y = "Probability Density",
    caption = "Extreme returns remain in the underlying dataset."
  ) +
  plot_theme


  # --------------------------------------------------------
  # PLOT 3: 63-DAY ROLLING ANNUALIZED VOLATILITY
  # --------------------------------------------------------

  volatility_data <- do.call(
    rbind,
    lapply(split(stock_data, stock_data$ticker),
           function(df) {

      df <- df[order(df$date), ]

      if (nrow(df) >= 63) {

        df$rolling_volatility <- zoo::rollapplyr(
          df$daily_return,
          width = 63,
          FUN = function(x) {
            if (all(is.finite(x))) {
              sd(x) * sqrt(252) * 100
            } else {
              NA_real_
            }
          },
          fill = NA_real_
        )

      } else {
        df$rolling_volatility <- NA_real_
      }

      return(df)
    })
  )

  p3 <- ggplot(
    volatility_data,
    aes(x = date, y = rolling_volatility,
        color = ticker)
  ) +
    geom_line(linewidth = 0.7, na.rm = TRUE) +
    labs(
      title = "Historical Rolling Volatility",
      subtitle = "63-trading-day annualized volatility",
      x = "Trading Date",
      y = "Annualized Volatility (%)",
      color = "Stock"
    ) +
    plot_theme

  # --------------------------------------------------------
  # PLOT 4: STOCK RETURN CORRELATION HEATMAP
  # --------------------------------------------------------

  correlation_matrix <- as.matrix(
    read.csv(
      "data/eda/correlation_matrix.csv",
      row.names = 1,
      check.names = FALSE
    )
  )

  correlation_data <- as.data.frame(
    as.table(correlation_matrix)
  )

  names(correlation_data) <- c(
    "Stock_1", "Stock_2", "Correlation"
  )

  p4 <- ggplot(
    correlation_data,
    aes(x = Stock_1, y = Stock_2,
        fill = Correlation)
  ) +
    geom_tile(color = "white", linewidth = 1) +
    geom_text(
      aes(label = ifelse(
        is.na(Correlation), "N/A",
        sprintf("%.2f", Correlation)
      )),
      size = 5
    ) +
    scale_fill_gradient2(
      low = "#C0392B",
      mid = "white",
      high = "#2471A3",
      midpoint = 0,
      limits = c(-1, 1),
      na.value = "grey85"
    ) +
    coord_equal() +
    labs(
      title = "Stock Return Correlation Matrix",
      subtitle = "Pairwise historical daily return correlations",
      x = NULL,
      y = NULL,
      fill = "Correlation"
    ) +
    plot_theme

  # --------------------------------------------------------
  # SAVE ALL FOUR FIGURES
  # --------------------------------------------------------

  plots <- list(
    "01_historical_performance" = p1,
    "02_return_distributions" = p2,
    "03_rolling_volatility" = p3,
    "04_correlation_heatmap" = p4
  )

  for (name in names(plots)) {

    ggsave(
      filename = file.path(
        "figures/eda", paste0(name, ".png")
      ),
      plot = plots[[name]],
      width = 11,
      height = 6.5,
      dpi = 200,
      bg = "white"
    )

    message("Saved: ", name, ".png")
  }

  message("All four EDA visualizations created.")

  invisible(plots)
}
analyze_portfolio <-
function(
    tickers,
    weights = NULL,
    initial_investment = 10000,
    start_date = NULL,
    end_date = Sys.Date(),
    refresh = FALSE,
    save_outputs = TRUE
) {

  # 1. Validate user-selected stocks
  tickers <- toupper(trimws(as.character(tickers)))

  if (length(tickers) == 0 ||
      anyNA(tickers) ||
      any(!nzchar(tickers)) ||
      anyDuplicated(tickers)) {
    stop("Provide unique, nonempty stock tickers.")
  }

  # 2. Assign or validate portfolio weights
  if (is.null(weights)) {
    weights <- rep(1 / length(tickers), length(tickers))
  }

  weights <- as.numeric(weights)

  if (length(weights) != length(tickers) ||
      any(!is.finite(weights)) ||
      any(weights < 0) ||
      abs(sum(weights) - 1) > 1e-6) {
    stop("Weights must be nonnegative and sum to 1.")
  }

  if (!is.finite(initial_investment) ||
      initial_investment <= 0) {
    stop("Initial investment must be positive.")
  }

  # 3. Retrieve cleaned historical Yahoo Finance data
  stock_data <- prepare_stock_data(
    tickers,
    refresh = refresh
  )

  missing_tickers <- setdiff(
    tickers, unique(stock_data$ticker)
  )

  if (length(missing_tickers) > 0) {
    stop("Missing stock data: ",
         paste(missing_tickers, collapse = ", "))
  }

  # 4. Create individual daily return tables
  return_tables <- lapply(tickers, function(ticker) {

    df <- stock_data[
      stock_data$ticker == ticker &
      is.finite(stock_data$daily_return),
      c("date", "daily_return")
    ]

    names(df)[2] <- ticker
    return(df)
  })

  # 5. Align all stocks on common trading dates
  aligned <- Reduce(
    function(x, y) merge(x, y, by = "date"),
    return_tables
  )

  aligned <- aligned[order(aligned$date), ]

  if (!is.null(start_date)) {
    aligned <- aligned[
      aligned$date >= as.Date(start_date), 
    ]
  }

  aligned <- aligned[
    aligned$date <= as.Date(end_date),
  ]

  # Remove days where any selected return is missing
  aligned <- aligned[complete.cases(aligned), ]

  if (nrow(aligned) < 60) {
    stop("At least 60 shared return observations are required.")
  }

  # 6. Construct return matrix
  return_matrix <- as.matrix(
    aligned[, tickers, drop = FALSE]
  )

  storage.mode(return_matrix) <- "double"

  # 7. Calculate portfolio daily returns
  portfolio_returns <- as.numeric(
    return_matrix %*% weights
  )

  # 8. Calculate historical portfolio growth
  portfolio_value <- initial_investment *
    cumprod(1 + portfolio_returns)

  # 9. Calculate portfolio drawdowns
  running_peak <- cummax(
    c(initial_investment, portfolio_value)
  )[-1]

  drawdown <- portfolio_value / running_peak - 1

  # 10. Calculate portfolio risk statistics
  annual_return <- mean(portfolio_returns) * 252

  annual_volatility <- sd(portfolio_returns) *
    sqrt(252)

  # Compound annualized historical return
  compound_return <- exp(
    mean(log1p(portfolio_returns)) * 252
  ) - 1

  # Historical 95% Value at Risk
  fifth_percentile <- as.numeric(
    quantile(portfolio_returns, 0.05)
  )

  historical_var <- max(0, -fifth_percentile)

  # Conditional Value at Risk / Expected Shortfall
  tail_returns <- portfolio_returns[
    portfolio_returns <= fifth_percentile
  ]

  historical_cvar <- max(0, -mean(tail_returns))

  # Maximum historical drawdown
  maximum_drawdown <- min(drawdown)

  # 11. Calculate diversification
  correlation_matrix <- cor(return_matrix)
  covariance_matrix <- cov(return_matrix)

  individual_volatility <- apply(
    return_matrix, 2, sd
  )

  diversification_ratio <- if (
    sd(portfolio_returns) > 0
  ) {
    sum(weights * individual_volatility) /
      sd(portfolio_returns)
  } else {
    NA_real_
  }

  # 12. Create portfolio summary table
  portfolio_summary <- data.frame(
    number_of_stocks = length(tickers),
    observations = length(portfolio_returns),
    initial_investment = initial_investment,
    ending_value = tail(portfolio_value, 1),

    annual_return_pct = annual_return * 100,
    compound_return_pct = compound_return * 100,
    annual_volatility_pct = annual_volatility * 100,

    historical_var_95_pct = historical_var * 100,
    historical_cvar_95_pct = historical_cvar * 100,

    maximum_drawdown_pct = maximum_drawdown * 100,
    diversification_ratio = diversification_ratio
  )

  # 13. Create portfolio holdings table
  holdings <- data.frame(
    ticker = tickers,
    weight_pct = weights * 100,
    annual_volatility_pct =
      individual_volatility * sqrt(252) * 100
  )

  # 14. Create daily portfolio performance table
  portfolio_daily <- data.frame(
    date = aligned$date,
    daily_return = portfolio_returns,
    portfolio_value = portfolio_value,
    drawdown_pct = drawdown * 100
  )

  # 15. Save results for Quarto and Shiny
  results <- list(
    summary = portfolio_summary,
    holdings = holdings,
    daily = portfolio_daily,
    aligned_returns = aligned,
    correlations = correlation_matrix,
    covariance = covariance_matrix
  )

  if (save_outputs) {

    dir.create(
      "data/portfolio",
      recursive = TRUE,
      showWarnings = FALSE
    )

    saveRDS(
      results,
      "data/portfolio/portfolio_results.rds"
    )

    write.csv(
      portfolio_summary,
      "data/portfolio/portfolio_summary.csv",
      row.names = FALSE
    )

    write.csv(
      holdings,
      "data/portfolio/portfolio_holdings.csv",
      row.names = FALSE
    )

    write.csv(
      portfolio_daily,
      "data/portfolio/portfolio_daily.csv",
      row.names = FALSE
    )
  }

  # 16. Display results
  cat("\n===== PORTFOLIO HOLDINGS =====\n")
  print(holdings, row.names = FALSE)

  cat("\n===== PORTFOLIO RISK & PERFORMANCE =====\n")
  print(round(portfolio_summary, 3))

  cat("\nAnalysis period:",
      as.character(min(aligned$date)), "to",
      as.character(max(aligned$date)), "\n")

  return(invisible(results))
}
historical_forecast <-
function(
    portfolio_results,
    initial_investment = 10000,
    horizon_days = 252,
    n_simulations = 2000,
    lookback_years = 10,
    block_size = 5,
    seed = 123
) {

  # 1. Retrieve historical portfolio returns
  historical_data <- portfolio_results$daily

  historical_data <- historical_data[
    order(historical_data$date),
  ]

  # Use the requested recent historical period
  cutoff_date <- max(historical_data$date) -
    round(365.25 * lookback_years)

  historical_data <- historical_data[
    historical_data$date >= cutoff_date,
  ]

  returns <- historical_data$daily_return
  returns <- returns[is.finite(returns)]

  # 2. Validate simulation settings
  if (length(returns) < max(60, block_size * 2)) {
    stop("Insufficient historical returns for simulation.")
  }

  if (horizon_days < 1 ||
      n_simulations < 1 ||
      block_size < 1 ||
      initial_investment <= 0) {
    stop("Invalid simulation settings.")
  }

  if (any(returns <= -1)) {
    stop("Invalid historical returns detected.")
  }

  set.seed(seed)

  # 3. Allocate matrix for simulated portfolio values
  simulated_paths <- matrix(
    NA_real_,
    nrow = horizon_days + 1,
    ncol = n_simulations
  )

  simulated_paths[1, ] <- initial_investment

  # 4. Generate historical bootstrap simulations
  for (sim in seq_len(n_simulations)) {

    number_of_blocks <- ceiling(horizon_days / block_size)

    # Sample starting points for historical return blocks
    block_starts <- sample.int(
      length(returns) - block_size + 1,
      size = number_of_blocks,
      replace = TRUE
    )

    simulated_returns <- unlist(
      lapply(block_starts, function(start) {
        returns[start:(start + block_size - 1)]
      }),
      use.names = FALSE
    )

    simulated_returns <- simulated_returns[
      seq_len(horizon_days)
    ]

    # Compound simulated daily returns
    simulated_paths[-1, sim] <- initial_investment *
      cumprod(1 + simulated_returns)
  }

  # 5. Calculate forecast distribution over time
  forecast_percentiles <- t(
    apply(
      simulated_paths,
      1,
      quantile,
      probs = c(0.05, 0.25, 0.50, 0.75, 0.95),
      names = FALSE
    )
  )

  forecast_data <- data.frame(
    trading_day = 0:horizon_days,
    p05 = forecast_percentiles[, 1],
    p25 = forecast_percentiles[, 2],
    median = forecast_percentiles[, 3],
    p75 = forecast_percentiles[, 4],
    p95 = forecast_percentiles[, 5]
  )

  # 6. Analyze final investment outcomes
  ending_values <- simulated_paths[
    nrow(simulated_paths),
  ]

  forecast_summary <- data.frame(
    method = "Historical Block Bootstrap",
    historical_start = min(historical_data$date),
    historical_end = max(historical_data$date),
    forecast_days = horizon_days,
    simulations = n_simulations,
    initial_investment = initial_investment,

    expected_ending_value = mean(ending_values),
    median_ending_value = median(ending_values),

    fifth_percentile = as.numeric(
      quantile(ending_values, 0.05)
    ),

    ninetyfifth_percentile = as.numeric(
      quantile(ending_values, 0.95)
    ),

    probability_of_loss_pct =
      mean(ending_values < initial_investment) * 100
  )

  # 7. Create forecast visualization
  forecast_plot <- ggplot2::ggplot(
    forecast_data,
    ggplot2::aes(x = trading_day)
  ) +

    ggplot2::geom_ribbon(
      ggplot2::aes(ymin = p05, ymax = p95),
      fill = "#4472C4",
      alpha = 0.18
    ) +

    ggplot2::geom_ribbon(
      ggplot2::aes(ymin = p25, ymax = p75),
      fill = "#4472C4",
      alpha = 0.35
    ) +

    ggplot2::geom_line(
      ggplot2::aes(y = median),
      color = "#17365D",
      linewidth = 1.2
    ) +

    ggplot2::geom_hline(
      yintercept = initial_investment,
      linetype = "dashed",
      color = "#C0392B"
    ) +

    ggplot2::scale_y_continuous(
      labels = scales::label_dollar()
    ) +

    ggplot2::labs(
      title = "Historical Simulation: Portfolio Forecast",
      subtitle = paste(
        format(n_simulations, big.mark = ","),
        "simulations |",
        horizon_days,
        "trading-day horizon"
      ),
      x = "Future Trading Days",
      y = "Simulated Portfolio Value ($)",
      caption = paste(
        "Bands: 50% and 90% simulation intervals.",
        "Dashed line: Initial investment."
      )
    ) +

    ggplot2::theme_minimal(base_size = 14) +

    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold"),
      panel.grid.minor = ggplot2::element_blank()
    )

  # 8. Save forecasting results
  dir.create("data/forecast", recursive = TRUE,
             showWarnings = FALSE)

  dir.create("figures/forecast", recursive = TRUE,
             showWarnings = FALSE)

  write.csv(
    forecast_data,
    "data/forecast/historical_forecast.csv",
    row.names = FALSE
  )

  write.csv(
    forecast_summary,
    "data/forecast/historical_summary.csv",
    row.names = FALSE
  )

  saveRDS(
    simulated_paths,
    "data/forecast/historical_paths.rds"
  )

  ggplot2::ggsave(
    "figures/forecast/historical_forecast.png",
    plot = forecast_plot,
    width = 11,
    height = 6.5,
    dpi = 200,
    bg = "white"
  )

  # 9. Display results
  cat("\n===== HISTORICAL FORECAST SUMMARY =====\n")
  print(forecast_summary, row.names = FALSE)

  print(forecast_plot)

  invisible(list(
    summary = forecast_summary,
    forecast = forecast_data,
    paths = simulated_paths,
    plot = forecast_plot
  ))
}
monte_carlo_forecast <-
function(
    portfolio_results,
    initial_investment = 10000,
    horizon_days = 252,
    n_simulations = 2000,
    lookback_years = 10,
    seed = 456,
    save_outputs = TRUE
) {

  # 1. Retrieve portfolio holdings and aligned Yahoo returns
  holdings <- portfolio_results$holdings
  tickers <- as.character(holdings$ticker)
  weights <- holdings$weight_pct / 100

  historical_data <- portfolio_results$aligned_returns
  historical_data <- historical_data[
    order(historical_data$date),
  ]

  if (!all(tickers %in% names(historical_data))) {
    stop("Selected stock returns are missing.")
  }

  # 2. Use the most recent historical period
  cutoff_date <- max(historical_data$date) -
    round(365.25 * lookback_years)

  historical_data <- historical_data[
    historical_data$date >= cutoff_date,
  ]

  returns <- as.matrix(
    historical_data[, tickers, drop = FALSE]
  )

  valid_rows <- apply(
    returns, 1,
    function(x) all(is.finite(x) & x > -1)
  )

  returns <- returns[valid_rows, , drop = FALSE]

  if (nrow(returns) < 60) {
    stop("Insufficient data for Monte Carlo simulation.")
  }

  if (initial_investment <= 0 ||
      horizon_days < 1 ||
      n_simulations < 1) {
    stop("Invalid simulation settings.")
  }

  # 3. Convert simple returns to logarithmic returns
  log_returns <- log1p(returns)

  # Estimate expected daily log returns
  mean_returns <- colMeans(log_returns)

  # Estimate covariance between stock log returns
  covariance_matrix <- cov(log_returns)

  # 4. Construct covariance square root
  # Eigen decomposition handles singular covariance matrices
  eigen_result <- eigen(
    covariance_matrix,
    symmetric = TRUE
  )

  positive_values <- pmax(eigen_result$values, 0)

  covariance_sqrt <- eigen_result$vectors %*%
    diag(sqrt(positive_values), nrow = length(tickers)) %*%
    t(eigen_result$vectors)

  # 5. Initialize simulated portfolio paths
  set.seed(seed)

  simulated_paths <- matrix(
    NA_real_,
    nrow = horizon_days + 1,
    ncol = n_simulations
  )

  simulated_paths[1, ] <- initial_investment

  # 6. Simulate correlated future stock returns
  for (day in seq_len(horizon_days)) {

    # Generate independent standard normal shocks
    random_shocks <- matrix(
      rnorm(n_simulations * length(tickers)),
      nrow = n_simulations,
      ncol = length(tickers)
    )

    # Introduce historical stock correlations
    simulated_log_returns <- sweep(
      random_shocks %*% covariance_sqrt,
      2,
      mean_returns,
      "+"
    )

    # Convert to simulated simple daily returns
    simulated_stock_returns <- expm1(
      simulated_log_returns
    )

    # Combine using portfolio weights
    portfolio_daily_returns <- as.numeric(
      simulated_stock_returns %*% weights
    )

    # Daily rebalanced portfolio growth
    simulated_paths[day + 1, ] <-
      simulated_paths[day, ] *
      (1 + portfolio_daily_returns)
  }

  # 7. Calculate forecast percentiles
  percentiles <- t(
    apply(
      simulated_paths,
      1,
      quantile,
      probs = c(0.05, 0.25, 0.50, 0.75, 0.95),
      names = FALSE
    )
  )

  forecast_data <- data.frame(
    trading_day = 0:horizon_days,
    p05 = percentiles[, 1],
    p25 = percentiles[, 2],
    median = percentiles[, 3],
    p75 = percentiles[, 4],
    p95 = percentiles[, 5]
  )

  # 8. Calculate final investment outcomes
  ending_values <- simulated_paths[horizon_days + 1, ]

  forecast_summary <- data.frame(
    method = "Parametric Monte Carlo",
    historical_start = min(historical_data$date),
    historical_end = max(historical_data$date),
    forecast_days = horizon_days,
    simulations = n_simulations,
    initial_investment = initial_investment,

    expected_ending_value = mean(ending_values),
    median_ending_value = median(ending_values),

    fifth_percentile = as.numeric(
      quantile(ending_values, 0.05)
    ),

    ninetyfifth_percentile = as.numeric(
      quantile(ending_values, 0.95)
    ),

    probability_of_loss_pct =
      mean(ending_values < initial_investment) * 100
  )

  # 9. Create Monte Carlo forecast visualization
  forecast_plot <- ggplot2::ggplot(
    forecast_data,
    ggplot2::aes(x = trading_day)
  ) +

    ggplot2::geom_ribbon(
      ggplot2::aes(ymin = p05, ymax = p95),
      fill = "#16A085",
      alpha = 0.18
    ) +

    ggplot2::geom_ribbon(
      ggplot2::aes(ymin = p25, ymax = p75),
      fill = "#16A085",
      alpha = 0.35
    ) +

    ggplot2::geom_line(
      ggplot2::aes(y = median),
      color = "#117864",
      linewidth = 1.2
    ) +

    ggplot2::geom_hline(
      yintercept = initial_investment,
      color = "#C0392B",
      linetype = "dashed"
    ) +

    ggplot2::scale_y_continuous(
      labels = scales::label_dollar()
    ) +

    ggplot2::labs(
      title = "Monte Carlo Simulation: Portfolio Forecast",
      subtitle = paste(
        format(n_simulations, big.mark = ","),
        "simulations |",
        horizon_days,
        "trading-day horizon"
      ),
      x = "Future Trading Days",
      y = "Simulated Portfolio Value ($)",
      caption = paste(
        "Bands: 50% and 90% simulation intervals.",
        "Dashed line: Initial investment."
      )
    ) +

    ggplot2::theme_minimal(base_size = 14) +

    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold"),
      panel.grid.minor = ggplot2::element_blank()
    )

  # 10. Store results
  results <- list(
    summary = forecast_summary,
    forecast = forecast_data,
    paths = simulated_paths,
    plot = forecast_plot
  )

  if (save_outputs) {

    dir.create(
      "data/forecast",
      recursive = TRUE,
      showWarnings = FALSE
    )

    dir.create(
      "figures/forecast",
      recursive = TRUE,
      showWarnings = FALSE
    )

    write.csv(
      forecast_data,
      "data/forecast/monte_carlo_forecast.csv",
      row.names = FALSE
    )

    write.csv(
      forecast_summary,
      "data/forecast/monte_carlo_summary.csv",
      row.names = FALSE
    )

    saveRDS(
      results,
      "data/forecast/monte_carlo_results.rds"
    )

    ggplot2::ggsave(
      "figures/forecast/monte_carlo_forecast.png",
      plot = forecast_plot,
      width = 11,
      height = 6.5,
      dpi = 200,
      bg = "white"
    )
  }

  # 11. Display results
  cat("\n===== MONTE CARLO FORECAST SUMMARY =====\n")
  print(forecast_summary, row.names = FALSE)

  print(forecast_plot)

  return(invisible(results))
}
bayesian_forecast <-
function(
    portfolio_results,
    initial_investment = 10000,
    horizon_days = 252,
    n_simulations = 2000,
    lookback_years = 10,
    prior_annual_return = 0,
    prior_strength_days = 252,
    seed = 789,
    save_outputs = TRUE
) {

  # 1. Retrieve selected portfolio holdings
  holdings <- portfolio_results$holdings

  tickers <- as.character(holdings$ticker)
  weights <- holdings$weight_pct / 100

  # 2. Retrieve aligned historical Yahoo Finance returns
  historical_data <- portfolio_results$aligned_returns

  historical_data <- historical_data[
    order(historical_data$date),
  ]

  cutoff_date <- max(historical_data$date) -
    round(365.25 * lookback_years)

  historical_data <- historical_data[
    historical_data$date >= cutoff_date,
  ]

  returns <- as.matrix(
    historical_data[, tickers, drop = FALSE]
  )

  valid_rows <- apply(
    returns, 1,
    function(x) all(is.finite(x) & x > -1)
  )

  returns <- returns[valid_rows, , drop = FALSE]

  # 3. Validate model inputs
  if (nrow(returns) < 60) {
    stop("Insufficient historical data for Bayesian model.")
  }

  if (initial_investment <= 0 ||
      horizon_days < 1 ||
      n_simulations < 1 ||
      lookback_years <= 0 ||
      prior_strength_days <= 0 ||
      !is.finite(prior_annual_return) ||
      prior_annual_return <= -1) {
    stop("Invalid Bayesian model settings.")
  }

  # 4. Calculate historical daily log returns
  log_returns <- log1p(returns)

  n <- nrow(log_returns)
  p <- ncol(log_returns)

  sample_mean <- colMeans(log_returns)
  sample_covariance <- cov(log_returns)

  # --------------------------------------------------------
  # BAYESIAN PRIOR
  # --------------------------------------------------------

  # Prior mean: default assumes zero annual growth
  prior_mean <- rep(
    log1p(prior_annual_return) / 252,
    p
  )

  # Prior strength measured in equivalent observations
  kappa_0 <- prior_strength_days

  # --------------------------------------------------------
  # BAYESIAN POSTERIOR
  # --------------------------------------------------------

  # Posterior mean of daily log returns
  posterior_mean <- (
    kappa_0 * prior_mean +
    n * sample_mean
  ) / (kappa_0 + n)

  # Posterior covariance of expected returns
  # Conditional on estimated historical covariance
  posterior_covariance <-
    sample_covariance / (kappa_0 + n)

  # 5. Create covariance square root
  # Supports portfolios with correlated stocks
  eigen_result <- eigen(
    sample_covariance,
    symmetric = TRUE
  )

  eigenvalues <- pmax(eigen_result$values, 0)

  covariance_sqrt <- eigen_result$vectors %*%
    diag(sqrt(eigenvalues), nrow = p) %*%
    t(eigen_result$vectors)

  posterior_sqrt <-
    covariance_sqrt / sqrt(kappa_0 + n)

  # 6. Generate posterior samples of expected returns
  set.seed(seed)

  posterior_shocks <- matrix(
    rnorm(n_simulations * p),
    nrow = n_simulations,
    ncol = p
  )

  simulated_means <- sweep(
    posterior_shocks %*% posterior_sqrt,
    2,
    posterior_mean,
    "+"
  )

  # 7. Initialize future portfolio paths
  simulated_paths <- matrix(
    NA_real_,
    nrow = horizon_days + 1,
    ncol = n_simulations
  )

  simulated_paths[1, ] <- initial_investment

  # --------------------------------------------------------
  # POSTERIOR PREDICTIVE SIMULATION
  # --------------------------------------------------------

  for (day in seq_len(horizon_days)) {

    # Generate correlated daily random shocks
    daily_shocks <- matrix(
      rnorm(n_simulations * p),
      nrow = n_simulations,
      ncol = p
    )

    # Combine posterior drift with daily market uncertainty
    simulated_log_returns <- simulated_means +
      daily_shocks %*% covariance_sqrt

    # Convert log returns into simple returns
    simulated_stock_returns <- expm1(
      simulated_log_returns
    )

    # Calculate daily rebalanced portfolio returns
    portfolio_daily_returns <- as.numeric(
      simulated_stock_returns %*% weights
    )

    # Update simulated portfolio values
    simulated_paths[day + 1, ] <-
      simulated_paths[day, ] *
      (1 + portfolio_daily_returns)
  }

  # 8. Calculate forecast distribution
  percentiles <- t(
    apply(
      simulated_paths,
      1,
      quantile,
      probs = c(0.05, 0.25, 0.50, 0.75, 0.95),
      names = FALSE
    )
  )

  forecast_data <- data.frame(
    trading_day = 0:horizon_days,
    p05 = percentiles[, 1],
    p25 = percentiles[, 2],
    median = percentiles[, 3],
    p75 = percentiles[, 4],
    p95 = percentiles[, 5]
  )

  # 9. Calculate final investment outcomes
  ending_values <- simulated_paths[
    horizon_days + 1,
  ]

  forecast_summary <- data.frame(
    method = "Bayesian Posterior Predictive",
    historical_start = min(historical_data$date),
    historical_end = max(historical_data$date),
    forecast_days = horizon_days,
    simulations = n_simulations,
    initial_investment = initial_investment,

    expected_ending_value = mean(ending_values),
    median_ending_value = median(ending_values),

    fifth_percentile = as.numeric(
      quantile(ending_values, 0.05)
    ),

    ninetyfifth_percentile = as.numeric(
      quantile(ending_values, 0.95)
    ),

    probability_of_loss_pct =
      mean(ending_values < initial_investment) * 100
  )

  # 10. Summarize Bayesian parameter estimates
  posterior_table <- data.frame(
    ticker = tickers,
    historical_annual_log_return_pct =
      sample_mean * 252 * 100,
    posterior_annual_log_return_pct =
      posterior_mean * 252 * 100,
    posterior_daily_mean_sd =
      sqrt(diag(posterior_covariance))
  )

  # 11. Create forecast visualization
  forecast_plot <- ggplot2::ggplot(
    forecast_data,
    ggplot2::aes(x = trading_day)
  ) +

    ggplot2::geom_ribbon(
      ggplot2::aes(ymin = p05, ymax = p95),
      fill = "#8E44AD",
      alpha = 0.18
    ) +

    ggplot2::geom_ribbon(
      ggplot2::aes(ymin = p25, ymax = p75),
      fill = "#8E44AD",
      alpha = 0.35
    ) +

    ggplot2::geom_line(
      ggplot2::aes(y = median),
      color = "#6C3483",
      linewidth = 1.2
    ) +

    ggplot2::geom_hline(
      yintercept = initial_investment,
      color = "#C0392B",
      linetype = "dashed"
    ) +

    ggplot2::scale_y_continuous(
      labels = scales::label_dollar()
    ) +

    ggplot2::labs(
      title = "Bayesian Forecast: Portfolio Performance",
      subtitle = paste(
        format(n_simulations, big.mark = ","),
        "posterior predictive simulations |",
        horizon_days,
        "trading days"
      ),
      x = "Future Trading Days",
      y = "Simulated Portfolio Value ($)",
      caption = paste(
        "Bands: 50% and 90% posterior predictive intervals.",
        "Dashed line: Initial investment."
      )
    ) +

    ggplot2::theme_minimal(base_size = 14) +

    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold"),
      panel.grid.minor = ggplot2::element_blank()
    )

  # 12. Store model results
  results <- list(
    summary = forecast_summary,
    posterior = posterior_table,
    forecast = forecast_data,
    paths = simulated_paths,
    plot = forecast_plot
  )

  if (save_outputs) {

    dir.create(
      "data/forecast",
      recursive = TRUE,
      showWarnings = FALSE
    )

    dir.create(
      "figures/forecast",
      recursive = TRUE,
      showWarnings = FALSE
    )

    write.csv(
      forecast_summary,
      "data/forecast/bayesian_summary.csv",
      row.names = FALSE
    )

    write.csv(
      posterior_table,
      "data/forecast/bayesian_posterior.csv",
      row.names = FALSE
    )

    write.csv(
      forecast_data,
      "data/forecast/bayesian_forecast.csv",
      row.names = FALSE
    )

    saveRDS(
      results,
      "data/forecast/bayesian_results.rds"
    )

    ggplot2::ggsave(
      "figures/forecast/bayesian_forecast.png",
      plot = forecast_plot,
      width = 11,
      height = 6.5,
      dpi = 200,
      bg = "white"
    )
  }

  # 13. Display Bayesian results
  cat("\n===== BAYESIAN POSTERIOR ESTIMATES =====\n")
  print(
    round(
      posterior_table[, -1, drop = FALSE], 5
    ),
    row.names = FALSE
  )
  print(posterior_table$ticker)

  cat("\n===== BAYESIAN FORECAST SUMMARY =====\n")
  print(forecast_summary, row.names = FALSE)

  print(forecast_plot)

  return(invisible(results))
}
compare_forecasts <-
function(
    historical_results,
    monte_carlo_results,
    bayesian_results
) {

  # 1. Organize all three forecasting models
  models <- list(
    "Historical" = historical_results,
    "Monte Carlo" = monte_carlo_results,
    "Bayesian" = bayesian_results
  )

  # 2. Verify that models use comparable settings
  required_summary <- c(
    "initial_investment", "forecast_days",
    "expected_ending_value", "median_ending_value",
    "fifth_percentile", "ninetyfifth_percentile",
    "probability_of_loss_pct"
  )

  required_forecast <- c(
    "trading_day", "p05", "median", "p95"
  )

  for (name in names(models)) {

    if (!all(required_summary %in%
             names(models[[name]]$summary))) {
      stop("Missing summary statistics for ", name)
    }

    if (!all(required_forecast %in%
             names(models[[name]]$forecast))) {
      stop("Missing forecast data for ", name)
    }
  }

  investment_amounts <- sapply(
    models, function(x) x$summary$initial_investment
  )

  horizons <- sapply(
    models, function(x) x$summary$forecast_days
  )

  if (length(unique(investment_amounts)) != 1 ||
      length(unique(horizons)) != 1) {
    stop("All models must use the same investment and horizon.")
  }

  initial_investment <- investment_amounts[1]

  # 3. Build the statistical comparison table
  comparison_table <- do.call(
    rbind,
    lapply(names(models), function(name) {

      s <- models[[name]]$summary

      data.frame(
        Model = name,

        Expected_Value = s$expected_ending_value,

        Median_Value = s$median_ending_value,

        Expected_Return_Pct =
          (s$expected_ending_value /
             initial_investment - 1) * 100,

        Lower_5_Pct = s$fifth_percentile,

        Upper_95_Pct = s$ninetyfifth_percentile,

        Interval_Width =
          s$ninetyfifth_percentile -
          s$fifth_percentile,

        Probability_Loss_Pct =
          s$probability_of_loss_pct
      )
    })
  )

  rownames(comparison_table) <- NULL

  # 4. Combine forecast data for visualization
  combined_forecasts <- do.call(
    rbind,
    lapply(names(models), function(name) {

      df <- models[[name]]$forecast

      data.frame(
        Model = name,
        trading_day = df$trading_day,
        p05 = df$p05,
        median = df$median,
        p95 = df$p95
      )
    })
  )

  combined_forecasts$Model <- factor(
    combined_forecasts$Model,
    levels = c("Historical", "Monte Carlo", "Bayesian")
  )

  # 5. Create combined comparison visualization
  model_colors <- c(
    "Historical" = "#4472C4",
    "Monte Carlo" = "#16A085",
    "Bayesian" = "#8E44AD"
  )

  comparison_plot <- ggplot2::ggplot(
    combined_forecasts,
    ggplot2::aes(
      x = trading_day,
      color = Model,
      fill = Model
    )
  ) +

    # 90% simulation intervals
    ggplot2::geom_ribbon(
      ggplot2::aes(ymin = p05, ymax = p95),
      alpha = 0.10,
      color = NA
    ) +

    # Median forecast lines
    ggplot2::geom_line(
      ggplot2::aes(y = median),
      linewidth = 1.2
    ) +

    # Starting investment reference line
    ggplot2::geom_hline(
      yintercept = initial_investment,
      linetype = "dashed",
      color = "#C0392B"
    ) +

    ggplot2::scale_color_manual(
      values = model_colors
    ) +

    ggplot2::scale_fill_manual(
      values = model_colors
    ) +

    ggplot2::scale_y_continuous(
      labels = scales::label_dollar()
    ) +

    ggplot2::guides(fill = "none") +

    ggplot2::labs(
      title = "Comparison of Portfolio Forecasting Models",
      subtitle = paste(
        "Historical Bootstrap vs Monte Carlo vs Bayesian |",
        horizons[1], "trading days"
      ),
      x = "Future Trading Days",
      y = "Projected Portfolio Value ($)",
      color = "Forecast Model",
      caption = paste(
        "Lines show median forecasts.",
        "Shaded regions show 90% simulation intervals.",
        "Dashed line represents the initial investment."
      )
    ) +

    ggplot2::theme_minimal(base_size = 14) +

    ggplot2::theme(
      plot.title = ggplot2::element_text(
        face = "bold"
      ),
      legend.position = "bottom",
      panel.grid.minor = ggplot2::element_blank()
    )

  # 6. Save comparison results
  dir.create(
    "data/forecast",
    recursive = TRUE,
    showWarnings = FALSE
  )

  dir.create(
    "figures/forecast",
    recursive = TRUE,
    showWarnings = FALSE
  )

  write.csv(
    comparison_table,
    "data/forecast/model_comparison.csv",
    row.names = FALSE
  )

  write.csv(
    combined_forecasts,
    "data/forecast/combined_forecasts.csv",
    row.names = FALSE
  )

  ggplot2::ggsave(
    "figures/forecast/model_comparison.png",
    plot = comparison_plot,
    width = 12,
    height = 7,
    dpi = 200,
    bg = "white"
  )

  # 7. Display formatted comparison results
  display_table <- comparison_table

  numeric_columns <- sapply(display_table, is.numeric)

  display_table[numeric_columns] <- lapply(
    display_table[numeric_columns],
    round,
    digits = 2
  )

  cat("\n===== FORECAST MODEL COMPARISON =====\n")

  print(display_table, row.names = FALSE)

  print(comparison_plot)

  # 8. Return results for Quarto and Shiny
  return(invisible(list(
    summary = comparison_table,
    forecasts = combined_forecasts,
    plot = comparison_plot
  )))
}
