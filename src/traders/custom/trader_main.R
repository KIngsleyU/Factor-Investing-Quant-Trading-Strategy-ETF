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
  
  # Calculate individual factor ranks
  # Value factor: Higher book-to-market (BE/ME) is better
  this_data[, value_rank := rank(lag_be / lag_me, na.last = "keep")]
  
  # Size factor: Smaller market cap is better (negative rank)
  this_data[, size_rank := rank(-lag_me, na.last = "keep")]
  
  # Momentum factor: Higher momentum is better
  this_data[, momentum_rank := rank(momentum, na.last = "keep")]
  
  # Dynamic factor weighting based on recent performance
  value_weight <- 0.4    # Default weights
  size_weight <- 0.3
  momentum_weight <- 0.3
  
  # Adjust weights if we have previous performance data
  if (!is.null(last_trade) && "factor_perf" %in% names(last_trade)) {
    recent_perf <- last_trade$factor_perf
    if (nrow(recent_perf) >= 10) {
      # Calculate recent Sharpe ratios for each factor
      value_sharpe <- mean(recent_perf$value_ret, na.rm = TRUE) / 
        sd(recent_perf$value_ret, na.rm = TRUE)
      size_sharpe <- mean(recent_perf$size_ret, na.rm = TRUE) / 
        sd(recent_perf$size_ret, na.rm = TRUE)
      momentum_sharpe <- mean(recent_perf$momentum_ret, na.rm = TRUE) / 
        sd(recent_perf$momentum_ret, na.rm = TRUE)
      
      # Convert to weights (handle NAs and normalize)
      sharpe_vec <- c(
        ifelse(is.finite(value_sharpe), pmax(value_sharpe, 0), 0.33),
        ifelse(is.finite(size_sharpe), pmax(size_sharpe, 0), 0.33),
        ifelse(is.finite(momentum_sharpe), pmax(momentum_sharpe, 0), 0.33)
      )
      
      # Normalize to sum to 1
      total_sharpe <- sum(sharpe_vec)
      if (total_sharpe > 0) {
        value_weight <- sharpe_vec[1] / total_sharpe
        size_weight <- sharpe_vec[2] / total_sharpe
        momentum_weight <- sharpe_vec[3] / total_sharpe
      }
    }
  }
  
  # Combine factor ranks with dynamic weights
  this_data[, combined_score := 
              value_weight * ifelse(is.na(value_rank), 0, value_rank) +
              size_weight * ifelse(is.na(size_rank), 0, size_rank) +
              momentum_weight * ifelse(is.na(momentum_rank), 0, momentum_rank)]
  
  # Create portfolio weights using combined score
  this_w <- this_data[!is.na(combined_score), .(permno, w = combined_score)]
  this_w[, w := w / sum(w, na.rm = TRUE)]
  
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
  
  # Track factor performance for adaptive weighting
  factor_perf <- data.table()
  if (nrow(this_w) > 0) {
    # Calculate returns for each factor's top performers
    value_cutoff <- quantile(this_data$value_rank, 0.8, na.rm = TRUE)
    size_cutoff <- quantile(this_data$size_rank, 0.8, na.rm = TRUE)
    momentum_cutoff <- quantile(this_data$momentum_rank, 0.8, na.rm = TRUE)
    
    value_ret <- mean(this_data[value_rank >= value_cutoff, ret], na.rm = TRUE)
    size_ret <- mean(this_data[size_rank >= size_cutoff, ret], na.rm = TRUE)
    momentum_ret <- mean(this_data[momentum_rank >= momentum_cutoff, ret], na.rm = TRUE)
    
    factor_perf <- data.table(
      date = this_date,
      value_ret = ifelse(is.finite(value_ret), value_ret, 0),
      size_ret = ifelse(is.finite(size_ret), size_ret, 0),
      momentum_ret = ifelse(is.finite(momentum_ret), momentum_ret, 0)
    )
    
    # Maintain rolling window of 30 days for performance tracking
    if (!is.null(last_trade) && "factor_perf" %in% names(last_trade)) {
      factor_perf <- rbind(last_trade$factor_perf, factor_perf)
      if (nrow(factor_perf) > 30) {
        factor_perf <- factor_perf[(nrow(factor_perf) - 29):nrow(factor_perf)]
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

