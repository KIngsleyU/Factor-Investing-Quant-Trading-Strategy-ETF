## File: trader_tangency_portfolio.R
#
# Description:
#   Implements a stock-level tangency portfolio using historical excess returns.
#   At each rebalance date, we estimate means and covariances using nlShrinkLWEst,
#   compute the tangency weights, and normalize to sum to one.
#
# Dependencies: data.table, stats, nlShrinkLWEst, solve, dcast, as.matrix
#
# Usage: trader_tangency_portfolio(this_date, data=stock, hist = stock_hist, last_trade=NULL)

# install.packages("cvCovEst")    # CRAN
# library(cvCovEst)

trader_tangency_portfolio <- function(this_date,
                                      data = stock,
                                      hist = stock_hist,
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
    
    
  # subset hist to only those rows whose permno is in that vector
  hist_selected <- stock_hist[date < this_date][this_w, on = "permno"]
  
  # Pivot to wide matrix: rows = dates, cols = permno
  exret_wide <- dcast(
    hist_selected,
    date   ~ permno,           # rows = dates, columns = each permno
    value.var = "lag_exret",       # the column whose values fill the matrix
    fill = NA_real_            # (optional) what to put where data is missing
  )
  dim(exret_wide)
  
  # Prepare excess returns matrix - dealing with na:
  # compute missingness %
  # if exclude stocks with missingness <= 10%
  cols <- setdiff(names(exret_wide), "date")
  miss_pct <- exret_wide[, lapply(.SD, function(x) mean(is.na(x))), .SDcols = cols]
  keep <- names(miss_pct)[which(unlist(miss_pct) <= 0.10)]  # keep assets ≤10% missing
  exret_wide <- exret_wide[, c("date", keep), with = FALSE]
  dim(exret_wide)
  
  # then LOCF/NOCB on the rest for na imputation
  cols <- setdiff(names(exret_wide), "date")
  exret_wide[, (cols) := lapply(.SD, function(x) {
    # forward fill, leaving leading NAs
    x2 <- nafill(x, type = "locf")
    # backward fill leading gaps (first non‐NA) -> ensures no NA at top
    x3 <- nafill(x2, type = "nocb")
    # # catch-all: if still NA (i.e. column was entirely missing), set to 0
    # x3[is.na(x3)] <- 0
    x3
  }), .SDcols = cols]
  
  # convert to matrix
  R_clean <- as.matrix(exret_wide[, -1, with = FALSE])

  # if row is less than 2, can do calculate covariance matrix
  dim_R_clean <- dim(R_clean)
  if (dim_R_clean[1] <= 1) {
    cat("-dim_R_clean:", dim(dim_R_clean), "low dim\n")
  }
  
  # Call the Ledoit–Wolf routine:
  # nlShrinkLWEst(dat) invokes the analytical estimator presented by Ledoit and Wolf (2018)
  # for applying a nonlinear shrinkage function to the sample eigenvalues of the covariance matrix.
  # link: [https://search.r-project.org/CRAN/refmans/cvCovEst/html/nlShrinkLWEst.html]
  Sigma_shrunk <- nlShrinkLWEst(R_clean)
  # Sigma_shrunk <- linearShrinkLWEst(R_clean)
  colnames(Sigma_shrunk) <- colnames(R_clean)
 
  # calulate mu of stock history
  mu_hist <- colMeans(R_clean, na.rm = TRUE)
  mu <- matrix(mu_hist, ncol = 1)
  # mu_T <- matrix(mu_hist, nrow = 1)

  # rolling average if market excess return
  # mu_market <- mean(hist[date >= start_date & date <= end_date]$mrp, na.rm = TRUE)
 
  # calculate tangency weight
  # numerator = Σ^{-1} μ
  num <- solve(Sigma_shrunk, mu)
  colnames(num) <- c("w")
  num <- as.data.table(num, keep.rownames = "permno")
  this_w <- num[w >= 0, .(permno = as.numeric(permno), w = w/sum(w, na.rm = TRUE))]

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
# p = get_portfolio(trader_name = "tangency_portfolio")
# p
# get_performance(trader_name="tangency_portfolio", data = p)
# plot_portfolio(p)