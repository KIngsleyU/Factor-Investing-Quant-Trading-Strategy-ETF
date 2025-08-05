# File: trader_value_momentum.R
#
# Description: selects stocks that are both undervalued (top 40% by book-to-market ratio) 
#             and have positive price momentum (top 60% by recent returns), 
#             using equal weighting to avoid value traps where cheap stocks continue declining. 
#
# Dependencies: data.table
#



trader_value_momentum <- function(this_date, data = stock, last_trade = NULL) {
  # Function: trader_value_momentum()
  # Purpose: Value-momentum strategy that selects high value stocks (high BE/ME) 
  #          with positive momentum to avoid value traps
  # Input:
  #   - this_date: Current trading date
  #   - data: Stock data (default: stock)
  #   - last_trade: Previous portfolio
  # Output:
  #   - List with portfolio weights, return, and turnover
  
  # Get current date data
  this_data <- data[date == this_date]
  
  # Calculate value and momentum scores
  # Value factor: Higher book-to-market ratio (BE/ME) is better
  this_data[, value_score := ifelse(is.na(lag_be) | is.na(lag_me) | lag_me <= 0, 
                                    NA, lag_be / lag_me)]
  
  # Momentum factor: Higher momentum is better
  this_data[, momentum_score := momentum]
  
  # Create quintiles for both factors using get_rank function
  this_data[, value_quintile := get_rank(value_score, 5)]
  this_data[, momentum_quintile := get_rank(momentum_score, 5)]
  
  # Select stocks: High value (quintile 4-5) AND positive momentum (quintile 3-5)
  # This avoids value traps (high value but negative momentum)
  selected_stocks <- this_data[!is.na(value_quintile) & !is.na(momentum_quintile) &
                                 value_quintile >= 4 & momentum_quintile >= 3]
  
  # Create portfolio weights
  if (nrow(selected_stocks) > 0) {
    # Equal weighting within selected stocks
    # This prevents over-concentration in any single stock
    this_w <- selected_stocks[, .(permno, w = 1)]
    this_w[, w := w / sum(w, na.rm = TRUE)]
  } else {
    # No valid stocks - create empty portfolio
    this_w <- data.table(permno = integer(0), w = numeric(0))
  }
  
  # Calculate return and turnover (following exact sample pattern)
  if (sum(!is.na(this_w$w)) == 0) {
    this_ret <- NaN
    this_turnover <- NaN
  } else {
    this_ret <- this_w[this_data, .(sum(w * ret, na.rm = TRUE)), on = "permno"][[1]]
    
    if (is.null(last_trade)) {
      this_turnover <- NaN
    } else {
      last_w <- last_trade$w
      merged_w <- merge(
        this_w, 
        last_w, 
        by = "permno", 
        all = TRUE, 
        suffixes = c("_this", "_last")
      )
      
      if (sum(!is.na(merged_w$w_last)) == 0) {
        this_turnover <- NaN
      } else {
        merged_w[is.na(merged_w)] <- 0
        this_turnover <- merged_w[, .(
          sum(abs(w_this - w_last)) / 2
        )][[1]]
      }
    }
  }
  
  return(list(
    ret = this_ret,
    turnover = this_turnover,
    w = list(this_w)
  ))
}
