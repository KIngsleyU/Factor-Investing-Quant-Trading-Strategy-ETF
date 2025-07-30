## File: trader_tangency_portfolio.R
#
# Description:
#   Implements a stock-level tangency portfolio using historical excess returns.
#   At each rebalance date, we estimate means and covariances over a 30-year window,
#   compute the tangency weights, and normalize to sum to one.
#
# Dependencies: data.table, stats
#
# Usage: trader_tangency_portfolio(this_date, data=stock, ff_data=ff, last_trade=NULL)

trader_tangency_portfolio <- function(this_date,
                                      data = stock,
                                      ff_data = ff_factors,
                                      lookback_years = 30,
                                      trading_days = 252,
                                      last_trade = NULL) {
  
  # Compute estimation window for history data
  end_date <- as.IDate(this_date) - 1
  start_date <- as.IDate(this_date) - lookback_years * trading_days
}