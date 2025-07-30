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
<<<<<<< HEAD
  
  # Prepare excess returns: lag rf, lag mrp (market excess return) by one to avoid lookahead
  ff_window <- ff_data[date >= start_date & date <= end_date]
  ff_window <- ff_window[, .(date,
                             rf_lag = shift(rf, 2, type = "lag"),
                             mrp_lag = shift(mrp, 2, type = "lag"))]
  
  # Merge stock data with ff data
  hist <- data[date >= start_date & date <= end_date]
  hist <- merge(hist, ff_window[, .(date, rf_lag, mrp_lag)], by = "date", all.x = TRUE)
  
}
=======
}
>>>>>>> 0f6f8d3f5a8a824072aa2d6384a1b4dc46dd9f35
