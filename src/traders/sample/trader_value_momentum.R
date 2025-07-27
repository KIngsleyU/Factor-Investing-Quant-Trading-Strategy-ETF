# File: trader_value_momentum.R
#
# Description: 
# This file contains a sample combined value-momentum strategy
#
# Dependencies: data.table
#
# Usage: trader_value_momentum(this_date, data=stock, last_trade=NULL)

trader_value_momentum <- function(this_date, data = stock, last_trade = NULL) {
  # Function: trader_value_momentum()
  # Purpose: Implement combined value-momentum strategy
  # Input:
  #   - this_date: Current trading date
  #   - data: Stock data (default: stock)
  #   - last_trade: Previous portfolio
  # Output:
  #   - List with portfolio weights, return, and turnover
  
  this_data <- data[date == this_date]
  
  # Combine value and momentum strategies
  this_w <- merge(
    trader_value(this_date = this_date, data = data)$w[[1]],
    trader_momentum(this_date = this_date, data = data)$w[[1]],
    by = "permno",
    all = TRUE
  )
  this_w <- this_w[, .(w = (ifelse(is.na(w.y), 0, w.y) + ifelse(is.na(w.x), 0, w.x)) / 2), by = "permno"]
  this_w[, w := w / sum(w, na.rm = TRUE)]
  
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