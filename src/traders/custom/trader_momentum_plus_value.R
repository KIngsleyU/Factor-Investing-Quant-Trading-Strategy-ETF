# File: trader_main.R
# Author: Ankish Shenoy
# Date: July 30th, 2025

trader_momentum_plus_value <- function(this_date, data = stock, last_trade = NULL) {
  # Function: trader_main()
  # Purpose: [Describe your strategy here]
  # Input:
  #   - this_date: Current trading date
  #   - data: Stock data (default: stock)
  #   - last_trade: Previous portfolio
  # Output:
  #   - List with portfolio weights, return, and turnover
  
  # TODO: Implement your custom trading strategy here
  # YOUR CODE HERE
  
  #Subsetting today's data
  today_data <- data[date== this_date]
  
  #remove NA 
  today_data <- today_data[!is.na(momentum) & !is.na(lag_be) & !is.na(lag_me)]
  
  # Calculate the value score by
  today_data[, value_score := log(lag_be / lag_me)]
  
  # lets try z-scores for momentum / value
  today_data[, z_momentum := scale(momentum)]
  today_data[, z_value := scale(value_score)]
  
  #Combine zscores to form composite score
  today_data[, combo_score := z_momentum + z_value]
  
  # Select top 100 stocks by combo_score
  top_n <- 100
  today_data <- today_data[order(-combo_score)][1:min(.N, top_n)]
  
  # Assign equal weights
  today_data[, weight := 1/ .N]
  
  # Portfolio return = weighted sum of today's returns
  this_ret <- weighted.mean.na.rm(today_data$ret, today_data$weight)
  
  # Portfolio weights for today
  this_w <- today_data[,.(permno, weight)]
  
  # Compute turnover if last_trade is available
  if (!is.null(last_trade)) {
    last_w <- last_trade$w[[1]]
    setkey(last_w, permno)
    setkey(this_w, permno)
    
    # Handle missing weights with 0
    merged_weights <- merge(this_w, last_w, by ="permno",all= TRUE)
    merged_weights[is.na(weight.x), weight.x := 0]
    merged_weights[is.na(weight.y), weight.y := 0]
    
    # Turnover: sum of absolute weight changes divided by 2
    this_turnover <- sum(abs(merged_weights$weight.x - merged_weights$weight.y))/ 2
  } else {
    this_turnover <- 0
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

