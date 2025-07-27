# File: trader_main.R
#
# Author: [Your Name]
# Date: [Current Date]

trader_main <- function(this_date, data = stock, last_trade = NULL) {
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

