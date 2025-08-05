
# File: src/trader_factor_market_beta.R
#
# DESCRIPTION:
# At each rebalance date, screen the universe by six factor scores
# (Value, Size, Momentum, Profitability, Investment, Market Beta),
# build a composite signal, then allocate signal proportionally across the top decile.
#
# DEPENDENCIES:
# data.table, fcoalesce(), get_rank()
#
# USAGE:
# trader_factor_market_beta(this_date, data = stock, last_trade = NULL)


trader_factor_market_beta <- function(this_date,
                                      data = stock,
                                      last_trade = NULL) {
  
  # FILTER TODAY’S OBSERVATIONS
  # Subset the full `stock` table to the rows matching `this_date`.
  this_data <- data[date==this_date]
  

  # COMPUTE FACTOR RANKS (signals)
  # For each stock, compute decile ranks of:
  #  - Value       = lag_be / lag_me       (high B/M → high rank)
  #  - Size        = lag_me                (large ME → high rank; will invert)
  #  - Momentum    = momentum              (strong past returns → high rank)
  #  - Profitability = lag_roe             (high ROE → high rank)
  #  - Investment  = lag_i2a               (high I2A → high rank; will invert)
  #  - Market Beta = beta_mkt              (high beta → high rank; small weight)
  this_w <- this_data[, .(
    permno,
    s_value = get_rank(lag_be / lag_me),  # Value: higher B/P → higher rank
    s_size = get_rank(lag_me),            # Size: larger ME → higher rank (we’ll invert later)
    s_mom = get_rank(momentum),           # Momentum: stronger past returns → higher rank
    s_profitability = get_rank(lag_roe),  # Profitability: higher ROE → higher rank
    s_investment = get_rank(lag_i2a),     # Investment: higher I2A → higher rank (we’ll invert)
    s_beta_mkt = get_rank(beta_mkt)       # Market
  )]
  
  
  # BUILD COMPOSITE SCORE
  # Weighted sum of factor ranks; we:
  # • maximize: Value, Momentum, Profitability
  # • minimize: Size, Investment, Market Beta
  # Wrap missing ranks to zero via fcoalesce(), then re-rank the composite into deciles.
  this_w <- this_w[, s := 
    1.5 * fcoalesce(as.numeric(s_value), 0) 
    - 2 * fcoalesce(as.numeric(s_size), 0)     
    + 1 * fcoalesce(as.numeric(s_mom), 0)
    + 1.6 * fcoalesce(as.numeric(s_profitability), 0)  
    - 1 * fcoalesce(as.numeric(s_investment), 0)
    - 0.1 * fcoalesce(as.numeric(s_beta_mkt), 0)
  ]
  
  # Select the top‑decile stocks (s == 10), assign signal proportional weights
  this_w <- this_w[get_rank(s) == 10, .(
    permno,
    w = s/sum(s, na.rm = TRUE)   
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
  
  # cat("on", as.character(as.IDate(this_date)), "Return:", this_ret, "Turnover:", this_turnover, "\n")
  
  return(list(
    ret = this_ret,
    turnover = this_turnover,
    w = list(this_w)
  ))
}
# p = get_portfolio(trader_name = "factor_market_beta")
# p
# get_performance(trader_name="factor_market_beta", data = p)
# plot_portfolio(p)
