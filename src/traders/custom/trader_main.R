# File: trader_main.R
#
# Author: [Brandy Bao]
# Date: [Aug 2, 2025]

trader_main <- function(this_date, data = stock, last_trade = NULL) {
  # Function: trader_main()
  # Purpose: Dynamic multi-factor strategy combining value, size, and momentum factors
  #          with adaptive weighting to maximize information ratio
  # Input:
  #   - this_date: Current trading date
  #   - data: Stock data (default: stock)
  #   - last_trade: Previous portfolio
  # Output:
  #   - List with portfolio weights, return, and turnover
  
  # TODO: Implement your custom trading strategy here
  # Get current date data
  this_data <- data[date == this_date]
  
  # Calculate individual factor ranks with better NA handling
  # Value factor: Higher book-to-market (BE/ME) is better
  this_data[, value_rank := ifelse(is.na(lag_be) | is.na(lag_me) | lag_me <= 0, 
                                   NA, rank(lag_be / lag_me, na.last = "keep"))]
  
  # Size factor: Smaller market cap is better (negative rank)
  this_data[, size_rank := ifelse(is.na(lag_me) | lag_me <= 0, 
                                  NA, rank(-lag_me, na.last = "keep"))]
  
  # Momentum factor: Higher momentum is better
  this_data[, momentum_rank := rank(momentum, na.last = "keep")]
  
  # Simple equal weighting (no adaptive weighting initially)
  value_weight <- 1/3
  size_weight <- 1/3
  momentum_weight <- 1/3
  
  # Combine factor ranks - only for stocks with ALL three factors
  this_data[, combined_score := ifelse(
    !is.na(value_rank) & !is.na(size_rank) & !is.na(momentum_rank),
    value_weight * value_rank + size_weight * size_rank + momentum_weight * momentum_rank,
    NA
  )]
  
  # Create portfolio weights using combined score
  valid_stocks <- this_data[!is.na(combined_score) & !is.na(ret)]
  
  if (nrow(valid_stocks) > 0) {
    this_w <- valid_stocks[, .(permno, w = combined_score)]
    this_w[, w := w / sum(w, na.rm = TRUE)]
  } else {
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
  

  # Return a list containing:
  # - ret: portfolio return for this period 
  # - turnover: portfolio turnover (trading activity)
  # - w: list containing current portfolio weights 
  return(list(
    ret = this_ret,       
    turnover = this_turnover, 
    w = list(this_w)     
  ))
}

