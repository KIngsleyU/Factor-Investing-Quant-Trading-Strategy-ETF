# File: util_functions.R
# Author: [Your Name]
# Date: [Current Date]
#
# Description: This file contains utility functions for portfolio construction and analysis
#              in stock trading strategy backtests. It provides essential helper functions
#              for calculating portfolio ranks, weighted means, portfolio construction, 
#              and plotting. 
#
# Dependencies: data.table, ggplot2
#
# Usage: Use these functions in the trader functions and main.R scripts


get_rank <- function(x, n = 10) {
  # Function: get_rank()
  # Purpose: This function is used to assign stocks to quantile portfolios
  # Input: x - numeric vector to rank, n - number of quantiles (default 10)
  # Output: integer vector with quantile ranks (1 to n)
  # e.g.: `get_rank(1:20)` would assign ranks 1-10 to 20 observations
  
  # Implementation hints:
  # rank(x, na.last = 'keep') # returns the rank order of each observation
  # ceiling() # rounds a number up to the nearest integer
  # sum(!is.na(x)) # counts the number of valid observations in x
  
  ceiling(rank(x, na.last = "keep") / sum(!is.na(x)) * n)
}


weighted.mean.na.rm <- function(x, w) {
  # Function: weighted.mean.na.rm()
  # Purpose: Calculate weighted mean while properly handling missing values
  # Input: x - data vector, w - weights vector
  # Output: weighted mean value
  # This function is essential for portfolio return calculations
    
  # Step 1: Handle NA values in weights by setting them to 0
  # Step 2: Calculate weighted mean with na.rm = TRUE to handle NA values in x
  #   - Use base R weighted.mean() function
  # Step 3: Return the weighted mean result
  
  weighted.mean(
    x = x,
    w = ifelse(
      test = is.na(w),
      yes = 0,
      no = w
    ),
    na.rm = TRUE
  )
}


get_portfolio <- function(trader_name = "main",
                         trader = NULL,
                         data = stock,
                         date_list = stock[, unique(date)]) {
  # Function: get_portfolio()
  
  # Purpose: Construct portfolio weights and calculate performance metrics for a trading strategy
  #
  # Input: 
  #   - trader_name: string identifier for the strategy (e.g., 'momentum', 'market')
  #   - trader: function that implements the specific trading strategy (optional, will be auto-loaded if NULL)
  #   - data: the data.table containing stock data for backtesting
  #   - date_list: vector of dates to run the backtest over
  #
  # Output: data.table with columns:
  #   - date: trading dates
  #   - strategy: strategy identifier
  #   - ret: portfolio return for each date
  #   - turnover: portfolio turnover for each date  
  #   - w: list of data.tables containing portfolio weights for each date
  #
  # This function orchestrates the backtesting process by calling the trader function for each date
  # and tracking portfolio performance metrics over time
  
  # Initialize trader function if not provided
  # This allows the function to work with different strategy implementations
  if (is.null(trader)) {
    trader <- get(paste0("trader_", trader_name))
  }
  
  # monthly rebalancing 1st of every month
  monthly_rebal <- date_list[!duplicated(format(date_list, "%Y-%m"))]
  
  # 10 trading days rebalancing
  rebalance_10d <- date_list[seq(1, length(date_list), by = 10)]
  
  # 5 trading days rebalancing
  rebalance_5d <- date_list[seq(1, length(date_list), by = 5)]
  
  # Initialize portfolio results data.table
  # This will store the results for each date in the backtest period
  portfolio <- data.table(
    # date = monthly_rebal,           # Trading dates
    # date = rebalance_5d,
    date = date_list,
    strategy = trader_name,     # Strategy identifier
    ret = NaN,                  # Portfolio return (to be calculated)
    turnover = NaN,             # Portfolio turnover (to be calculated)
    w = list(data.table())      # Portfolio weights (to be calculated)
  )
  
  # Implement the backtesting loop
  # 1. Initialize last_trade as NULL (for the first iteration)
  # 2. Loop through each date in the portfolio data.table
  # 3. For each date, call the trader function with current date and last_trade
  # 4. Use set() to update portfolio values:
  # 5. Update last_trade to this_trade for the next iteration
  # 6. Return the completed portfolio data.table
  
  last_trade <- NULL

  for (i in 1:nrow(portfolio)) {
    # cat("this_date:", this_date, "\n")
    # cat("Inside get_portfolio():", "\n")
    this_trade <- trader(portfolio$date[i], last_trade = last_trade)
    
    set(portfolio, i, "ret", value = this_trade$ret)
    set(portfolio, i, "turnover", value = this_trade$turnover)
    set(portfolio, i, "w", value = this_trade$w)
    
    last_trade <- this_trade
  }
  
  return(portfolio)
}


get_performance <- function(trader_name = "market",
                           trading_cost = 0,
                           data = portfolio) {
  # Function: get_performance()
  # Purpose: Calculate comprehensive performance metrics for a trading strategy including
  #          risk-adjusted returns, factor model analysis, and portfolio characteristics
  #
  # Input: 
  #   - trader_name: string identifier for the strategy (e.g., 'momentum', 'market')
  #   - trading_cost: decimal representing transaction costs as a percentage of turnover
  #   - data: data.table containing portfolio results with columns: date, strategy, ret, turnover
  #
  # Output: list containing performance metrics:
  #   - strategy: strategy identifier
  #   - sharpe: annualized Sharpe ratio (excess return / volatility)
  #   - information_ratio_capm: CAPM information ratio (alpha / residual volatility)
  #   - information_ratio_ff3: FF3 information ratio (alpha / residual volatility)
  #   - alpha_capm: annualized CAPM alpha (intercept from market model)
  #   - beta_m_capm: CAPM beta (market risk exposure)
  #   - beta_smb_ff3: FF3 small-minus-big beta (size factor exposure)
  #   - beta_hml_ff3: FF3 high-minus-low beta (value factor exposure)
  #   - avg_turnover: annualized portfolio turnover rate
  #   - avg_holding_period: average holding period in years (1/turnover)
  #
  # This function performs factor model analysis using CAPM and Fama-French 3-factor model
  # to evaluate risk-adjusted performance and factor exposures of the trading strategy
  
  # Merge portfolio data with Fama-French factors
  this_data <- merge(data[strategy == trader_name], ff_factors, by = "date", all.x = TRUE)
  
  # Calculate excess returns adjusted for trading costs
  # Ensure your strategy is long only (sum of weights = 1)
  this_data[, excess_ret := ret - rf - (ifelse(is.na(turnover), 0, turnover) * trading_cost)]
  
  # Calculate Sharpe Ratio
  sharpe <- as.numeric(this_data[, .(mean(excess_ret, na.rm = TRUE) / sd(excess_ret, na.rm = TRUE) * sqrt(252))])
  
  # CAPM Analysis
  model_capm <- lm(formula = excess_ret ~ mrp, data = this_data, na.action = na.exclude)
  information_ratio_capm <- as.numeric(model_capm$coefficients["(Intercept)"] / sd(model_capm$residuals) * sqrt(252))
  alpha_capm <- as.numeric(model_capm$coefficients["(Intercept)"] * 252)
  beta_m_capm <- as.numeric(model_capm$coefficients["mrp"])
  
  # Fama-French 3-Factor Model Analysis
  model_ff3 <- lm(formula = excess_ret ~ mrp + hml + smb, data = this_data, na.action = na.exclude)
  information_ratio_ff3 <- as.numeric(model_ff3$coefficients["(Intercept)"] / sd(model_ff3$residuals) * sqrt(252))
  alpha_ff3 <- as.numeric(model_ff3$coefficients["(Intercept)"] * 252)
  beta_m_ff3 <- as.numeric(model_ff3$coefficients["mrp"])
  beta_hml_ff3 <- as.numeric(model_ff3$coefficients["hml"])
  beta_smb_ff3 <- as.numeric(model_ff3$coefficients["smb"])
  
  # Average Turnover and Holding Period
  avg_turnover <- mean(this_data[!is.na(turnover), turnover], na.rm = TRUE) * 252
  avg_holding_period <- 1 / avg_turnover
  
  # Return performance metrics
  output <- list(
    strategy = trader_name,
    sharpe = sharpe,
    information_ratio_capm = information_ratio_capm,
    information_ratio_ff3 = information_ratio_ff3,
    alpha_capm = alpha_capm,
    beta_m_capm = beta_m_capm,
    alpha_ff3 = alpha_ff3,
    beta_m_ff3 = beta_m_ff3,
    beta_smb_ff3 = beta_smb_ff3,
    beta_hml_ff3 = beta_hml_ff3,
    avg_turnover = avg_turnover,
    avg_holding_period = avg_holding_period
  )
  
  return(output)
}


plot_portfolio <- function(portfolio) {
  # Function: plot_portfolio()
  # Purpose: Visualize portfolio cumulative log returns over time
  # Input: portfolio - data.table with portfolio results
  # Output: ggplot image of portfolio cumulative log returns over time
  # This function helps analyze how portfolio allocations change over time
  
  # Step 1: Prepare data for plotting
  #   - Sort table by strategy and date
  #   - Remove missing values
  #   - Calculate cumulative log returns for each strategy

  setorder(portfolio, strategy, date)
  plot_data <- portfolio[!is.na(ret)]
  plot_data[, cum_log_ret := cumsum(log(1 + ifelse(is.na(ret), 0, ret))), by = strategy]

  # Step 2: Create the visualization
  #   - Use ggplot for plotting
  #   - Plot cumulative log returns over time for each strategy
  #   - Add appropriate labels and formatting  
  
  plot <- ggplot(plot_data, aes(x = date, y = cum_log_ret, color = strategy)) +
    geom_line() +
    labs(
      title = "Portfolio Cumulative Log Returns",
      x = "Date",
      y = "Cumulative Log Returns"
    ) +
    theme_minimal()

  print(plot)

  # Step 3: Save the plot to output folder
  #   - Use ggsave() to save the plot to an output folder
  #   - Specify filename, path, and plot dimensions
  #   - Example: ggsave("portfolio.png", path = "output/", width = 10, height = 6)

  # Save the plot to output folder
  # Use output_dir parameter if available, otherwise default to "output"
  output_dir <- if (exists("output_dir")) output_dir else "output"
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
  }
  
  ggsave("portfolio.png", plot = plot, path = output_dir, width = 10, height = 6)
}

