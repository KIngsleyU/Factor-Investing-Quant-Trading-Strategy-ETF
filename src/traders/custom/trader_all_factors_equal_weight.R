## File: trader_all_factors_equal_weight.R
#
# Description: 
#   Implements an equal‑weight long‑only multi‑factor screen.
#   At each rebalance date, we compute six factor scores per stock,
#   build a composite signal, then equally weight the top decile.
#
# Dependencies: data.table
#
# Usage: trader_all_factors_equal_weight(this_date, data=stock, last_trade=NULL)

trader_all_factors_equal_weight <- function(this_date, data = stock, last_trade = NULL) {
  # Function: trader_all_factors_equal_weight()
  # Purpose: Implement value strategy based on book-to-market ratio
  # Input:
  #   - this_date: Current trading date
  #   - data: Stock data (default: stock)
  #   - last_trade: Previous portfolio
  # Output:
  #   - List with portfolio weights, return, and turnover
  
  # Subset the full stock data to only today’s observations
  this_data <- data[date == this_date]
  
  # Step 1: compute individual factor ranks ("signals") per stock
  #   - lag_be/lag_me: book‑to‑market (Value)
  
  this_w <- this_data[, .(
    permno,
    s_value = get_rank(lag_be / lag_me),   # Value: higher B/P → higher rank
  )]
    
    

  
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
