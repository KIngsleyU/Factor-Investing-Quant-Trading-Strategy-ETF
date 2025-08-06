# File: main.R

#
# Description: Main execution script for portfolio construction and backtesting
#
# Dependencies: data.table, ggplot2, parallel, httr, digest
#
# Usage: Run this script to execute the complete backtesting pipeline

# 0- Load required packages --------------------------------------------------

required_packages <- c(
  "data.table",  # for data manipulation
  "ggplot2",     # for plotting
  "parallel",    # for parallel processing
  "httr",        # for data verify
  "digest" ,    # for data download
  "cvCovEst",    # for Ledoit-Wolf nonLinear Shrinkage Estimator to make covar invertible
  "norm",
  "nlshrink",    # for Ledoit-Wolf Linear Shrinkage Estimator to make covar invertible
  "PerformanceAnalytics",  # to get factor beta
  "dotenv",        
  "RPostgres",   # for crsp stock data
  "DBI",
  "RPostgres"
)

# Install required packages, only need to run once
missing_packages <- required_packages[!required_packages %in% rownames(installed.packages())]
sapply(missing_packages, install.packages)

# Load packages
sapply(required_packages, require, character.only = TRUE)

# Define directory parameters
data_dir <- "data"                    # Directory for data files
output_dir <- "output"                # Directory for output files

# 1- Load data and functions ------------------------------------------------

# Load data from load_data.R. No modification to this file is needed.
# The data description is available in the README.md file
# Stock data will be saved as `stock` variable
# Fama-French factors data will be saved as `ff_factors` variable
source("src/load_data.R")

# Load utility functions for portfolio construction and backtesting
source("src/util_functions.R")

# Load parallel processing functions
source("src/parallel.R")

# 2- Data preprocessing ------------------------------------------------------
# Define lag parameters
lag_period <- 2        # Lag for fundamental variables (me, be, roe, i2a)
momentum_start <- 21   # Start of momentum lookback period (1 month)
momentum_end <- 252    # End of momentum lookback period (1 year)

# Index data by permno, date using setkeyv()
setkeyv(stock, c("permno", "date"))
setkeyv(ff_factors, c("date"))

# Calculate lagged variables and cumulative returns
stock[, `:=`(
  lag_me = shift(me, lag_period),
  lag_be = shift(be, lag_period),
  lag_roe = shift(roe, lag_period),
  lag_i2a = shift(i2a, lag_period)
), by = "permno"]

# Calculate cumulative log returns
stock[, cumulative_log_ret := cumsum(log(1 + ifelse(is.na(ret), 0, ret))), by = "permno"]

# Calculate momentum
stock[, momentum := shift(cumulative_log_ret, momentum_start) - 
             shift(cumulative_log_ret, momentum_end)]

<<<<<<< HEAD
# merge stock with ff_factors to calculate excess market returns then calculate 3months rolling market beta
stock <- merge(stock, ff_factors[, .(date, rf, mrp)], by = c("date"), all.x = TRUE)
stock[, exret := ret - rf]
stock[, beta_mkt := 
        rollapplyr(
          data = cbind(exret, mrp),
          width = 63,
          FUN = function(X) {
            # X is a 252×2 matrix: col1=ret_ex, col2=mrp
            cov(X[,1], X[,2], use = "pairwise.complete.obs") /
              var(X[,2],      na.rm = TRUE)
          },
          by.column = FALSE,
          fill = NA
        ),
      by = permno
]
stock[, beta_mkt:=shift(beta_mkt, 2)]

# load stock_hist, which is a merge of stock from year 2005 - 2009 with current stock data
# for tangency weights
source("src/load_more_data.R")
stock_hist

# # 3- Sample Strategies ------------------------------------------------------
# # Uncomment and run the sample strategies if needed
# 
# # # Load sample strategies
# for (sample_strategy in list.files(
#   path = "src/traders/sample",
#   pattern = "\\.R$",
#   full.names = TRUE
# )) {
#   source(sample_strategy)
# }
# # Run Sample Strategies
# sample_portfolio <- rbindlist(
#  lapply(
#     c('market', 'value', 'size', 'momentum', 'value_momentum'),
#    get_portfolio
#   )
# )

# Calculate performance metrics for each strategy
# sample_performance <- rbindlist(
#   lapply(

# 
# # Calculate performance metrics for each strategy
#  sample_performance <- rbindlist(
#   lapply_par_default(
#     main
#     c('market', 'value', 'size', 'momentum', 'value_momentum'),
#     function(strategy) get_performance(strategy, trading_cost = 0, data = sample_portfolio)
#   )
# )
# # Plot portfolio cumulative returns
# plot_portfolio(sample_portfolio)


# 4- Construct your own strategy --------------------------------------------

# Team Strategy Development:
# Each team member should develop one strategy using different factors
# The group will develop one "main" strategy together that performs the best for pitching
# All new strategies should be saved as separate R files in src/traders/custom folder 
# Naming convention: trader_[strategy_name].R 
# The function name inside should match as well: trader_[strategy_name] 
# See sample folder for examples

# Load your own traders
for (custom_strategy in list.files(
  path = "src/traders/custom", 
  pattern = "\\.R$", 
  full.names = TRUE
)) {
  source(custom_strategy)
}

# To run a single strategy, use the following code
# portfolio <- get_portfolio(trader_name = "main")

# Run your own strategies
# Note: 'main' should be your team's best performing strategy that you want to pitch
# 'custom_1', 'custom_2', 'custom_3' are strategies that your team members have developed 

portfolio <- rbindlist(
  # replace with lapply if parallel session fails
  lapply( 
    c(
      'market'     # Benchmark strategy
      #       , 'quality_momentum'  # Additional strategy (replace with actual name)
      , 'value_momentum',  # Additional strategy (replace with actual name)
      #       , 'low_investment'  # Additional strategy (replace with actual name)
      'all_factors_equal_weight', # Additional strategy 
      #       "all_factors_weighted", # Additional strategy 
      "factor_market_beta"
      # "tangency_portfolio"
      #      , 'main'     # Your main strategy 
      , 'momentum_plus_value'     # Your momentum_plus_value strategy
      #      , 'custom_1'  # Additional strategy (replace with actual name)
      #      , 'custom_2'  # Additional strategy (replace with actual name)
      #      , 'custom_3'  # Additional strategy (replace with actual name)
      
    ),
    get_portfolio
  )
)

# To run performance for a single strategy, use the following code
# performance <- get_performance(trader_name = "main", trading_cost = 0, data = portfolio)

# Calculate performance metrics
performance <- rbindlist(
  lapply(
    c(
      'market'     # Benchmark strategy
#       , 'quality_momentum'  # Additional strategy (replace with actual name)
      , 'value_momentum',  # Additional strategy (replace with actual name)
#       , 'low_investment'  # Additional strategy (replace with actual name)
      'all_factors_equal_weight', # Additional strategy 
#       "all_factors_weighted", # Additional strategy 
      "factor_market_beta"
      # "tangency_portfolio"
#      , 'main'     # Your main strategy 
      , 'momentum_plus_value'     # Your momentum_plus_value strategy
#      , 'custom_1'  # Additional strategy (replace with actual name)
#      , 'custom_2'  # Additional strategy (replace with actual name)
#      , 'custom_3'  # Additional strategy (replace with actual name)

    ),
    function(strategy) get_performance(strategy, trading_cost = 0, data = portfolio)
  )
)

# Save performance to a csv file in output directory
if (!is.null(performance)) {
  # Create output directory if it doesn't exist
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
  }
  fwrite(performance, file.path(output_dir, "performance.csv"))
}

# Plot portfolio cumulative returns
# To plot a single strategy, use the following code
# plot_portfolio(portfolio[strategy == "main"])
plot_portfolio(portfolio[strategy == "main"])
ggsave("main_portfolio.png", plot = last_plot(), path = output_dir, width = 10, height = 6)

plot_portfolio(portfolio)
ggsave("all_strategies.png", plot = last_plot(), path = output_dir, width = 10, height = 6)


