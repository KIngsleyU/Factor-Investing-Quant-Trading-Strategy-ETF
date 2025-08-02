# File: trader_low_inverstment.R
#
# Description: Targets stocks with low lag_i2a (investment-to-assets ratio)
#
# Dependencies: data.table
#


trader_low_investment <- function(this_date, data = stock, last_trade = NULL) {
  # Function: trader_low_investment()
  # Purpose: Low investment strategy that targets stocks with low investment-to-assets ratios
  #          based on the investment anomaly (low capex companies tend to outperform)
  # Input:
  #   - this_date: Current trading date
  #   - data: Stock data (default: stock)
  #   - last_trade: Previous portfolio
  # Output:
  #   - List with portfolio weights, return, and turnover
  
  # Get current date data
  this_data <- data[date == this_date]
  
  # Calculate investment score (lower investment-to-assets ratio is better)
  # Rank in ascending order so low investment gets high rank
  this_data[, investment_rank := rank(-lag_i2a, na.last = "keep")]
  
  # Select top 30% of stocks by investment rank (lowest investment rates)
  valid_stocks <- this_data[!is.na(investment_rank)]
  
  if (nrow(valid_stocks) > 0) {
    # Get 70th percentile cutoff (top 30% of stocks with lowest investment)
    cutoff <- quantile(valid_stocks$investment_rank, 0.7, na.rm = TRUE)
    selected_stocks <- valid_stocks[investment_rank >= cutoff]
    
    # Market cap weighting within selected stocks
    # This provides liquidity and reduces concentration risk
    this_w <- selected_stocks[!is.na(lag_me) & lag_me > 0, 
                              .(permno, w = lag_me)]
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
