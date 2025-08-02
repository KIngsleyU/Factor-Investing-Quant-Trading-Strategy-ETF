# File: trader_quality_momentum.R
#
# Description: Uses existing momentum variable (past returns), Combines both factors with equal importance
#
# Dependencies: data.table
#


trader_quality_momentum <- function(this_date, data = stock, last_trade = NULL) {
  # Function: trader_quality_momentum()
  # Purpose: Quality-momentum strategy combining profitability (ROE) with momentum
  #          to select high-quality stocks with strong price momentum
  # Input:
  #   - this_date: Current trading date
  #   - data: Stock data (default: stock)
  #   - last_trade: Previous portfolio
  # Output:
  #   - List with portfolio weights, return, and turnover
  
  # Get current date data
  this_data <- data[date == this_date]
  
  # Calculate quality and momentum ranks
  # Quality factor: Higher ROE is better
  this_data[, quality_rank := rank(lag_roe, na.last = "keep")]
  
  # Momentum factor: Higher momentum is better
  this_data[, momentum_rank := rank(momentum, na.last = "keep")]
  
  # Create combined quality-momentum score
  # Equal weighting of quality and momentum factors
  this_data[, combined_score := 
              ifelse(is.na(quality_rank), 0, quality_rank) + 
              ifelse(is.na(momentum_rank), 0, momentum_rank)]
  
  # Select top 30% of stocks by combined score
  valid_stocks <- this_data[!is.na(combined_score) & combined_score > 0]
  
  if (nrow(valid_stocks) > 0) {
    # Get 70th percentile cutoff (top 30% of stocks)
    cutoff <- quantile(valid_stocks$combined_score, 0.7, na.rm = TRUE)
    selected_stocks <- valid_stocks[combined_score >= cutoff]
    
    # Weight by market cap within selected stocks
    # This provides diversification while maintaining the quality-momentum tilt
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
