## File: trader_tangency_portfolio.R
#
# Description:
#   Implements a stock-level tangency portfolio using historical excess returns.
#   At each rebalance date, we estimate means and covariances over a 30-year window,
#   compute the tangency weights, and normalize to sum to one.
#
# Dependencies: data.table, stats, ShrinkCovMat
#
# Usage: trader_tangency_portfolio(this_date, data=stock, ff_data=ff, last_trade=NULL)

# install.packages("cvCovEst")    # CRAN
# library(cvCovEst)

trader_tangency_portfolio <- function(this_date,
                                      data = stock,
                                      ff_data = ff_factors,
                                      lookback_years = 30,
                                      trading_days = 252,
                                      last_trade = NULL) {
  
  # Compute estimation window for history data
  # this_date = as.IDate(14614)
  end_date <- as.IDate(this_date) - 1
  start_date <- as.IDate(this_date) - lookback_years * trading_days
  
  # Prepare excess returns: lag rf, lag mrp (market excess return) by one to avoid lookahead
  ff_window <- ff_data[date >= start_date & date <= end_date]
  ff_window <- ff_window[, .(date,
                             rf_lag = shift(rf, 2, type = "lag"),
                             mrp_lag = shift(mrp, 2, type = "lag"))]
  
  # Merge stock data with ff data
  hist <- data[date >= start_date & date <= end_date]
  
  if (sum(!is.nan(hist$date)) == 0) {
    # cat("No history\n")
    return(trader_all_factors_weighted(as.IDate(this_date), last_trade = last_trade))
  }
  hist <- merge(hist, ff_window[, .(date, rf_lag, mrp_lag)], by = "date", all.x = TRUE)
  
  # Compute excess returns per stock
  hist[, exret := shift(ret, 2, type = "lag") - rf_lag]
  
  
  # stock screening stage
  # Subset the full stock data to only today’s observations
  this_data <- data[date == this_date]
  
  # Step 1: compute individual factor ranks ("signals") per stock
  #   - lag_be/lag_me: book‑to‑market (Value)
  #   - lag_me: market cap (Size)
  #   - momentum: past return (Momentum)
  #   - lag_roe: profitability (RMW)
  #   - lag_i2a: investment ratio (CMA)
  
  this_w <- this_data[, .(
    permno,
    s_value = get_rank(lag_be / lag_me),  # Value: higher B/P → higher rank
    s_size = get_rank(lag_me),            # Size: larger ME → higher rank (we’ll invert later)
    s_mom = get_rank(momentum),           # Momentum: stronger past returns → higher rank
    s_profitability = get_rank(lag_roe),  # Profitability: higher ROE → higher rank
    s_investment = get_rank(lag_i2a)      # Investment: higher I2A → higher rank (we’ll invert)
  )]
  
  # Step 2: form a composite score by adding/subtracting factor ranks
  #   We *long* Value (maximize), *short* Size (minimize, so subtract s_size),
  #   long Momentum  & Profitability (maximize), and short Investment (manimize).
  #   Then re‑rank that combination into deciles 1…10.
  # this_w <- this_w[, .(
  #   permno,
  #   s = get_rank(s_value - s_size + s_mom + s_profitability - s_investment))]
  
  this_w <- this_w[, .(permno, s = get_rank(
                            0.1 * fcoalesce(as.numeric(s_value), 0)    - # lower exposure to the value factor
                            0.2 * fcoalesce(as.numeric(s_size), 0)     +
                            0.7 * fcoalesce(as.numeric(s_mom), 0)       +
                            1.5 * fcoalesce(as.numeric(s_profitability), 0)  -
                            fcoalesce(as.numeric(s_investment), 0)
  ))]
  
  # Step 3: select the top‑decile stocks (s == 10) and assign them an indicator weight = 1
  this_w <- this_w[s > 0, .(
    permno,
    w = as.numeric(s == 10)   # 1 for top‑decile, 0 otherwise
  )]
  
  # 1) pull out factor screened out stocks (permnos) 
  stocks_selected <- this_w[w > 0 & !is.na(w), permno]
  
  # 2) subset hist to only those rows whose permno is in that vector
  hist_selected <- hist[ permno %in% stocks_selected ]
  
  # Pivot to wide matrix: rows = dates, cols = permno
  exret_wide <- dcast(
    hist_selected,
    date   ~ permno,           # rows = dates, columns = each permno
    value.var = "exret",       # the column whose values fill the matrix
    fill = NA_real_            # (optional) what to put where data is missing
  )
  
  # 1) Prepare your returns matrix (no NAs):
  # cat("this_date:", this_date, "\n")
  # R_clean <- as.matrix(exret_wide[complete.cases(exret_wide), -1, with = FALSE])
  
  # --- 2) LOCF per-column, then fill leading NAs with 0 ---
  cols <- setdiff(names(exret_wide), "date")
  
  # detect fully‐NA columns
  all_na <- sapply(exret_wide[, ..cols], function(x) all(is.na(x)))
  # drop them
  exret_wide[, (names(all_na)[all_na]) := NULL]
  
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
  
  R_clean <- as.matrix(exret_wide[, -1, with = FALSE])
  
  # Remove columns with zero variance
  # epsilon <- 1e-10
  # near_zero_var_cols <- apply(R_clean, 2, function(x) var(x, na.rm = TRUE) < epsilon)
  # R_clean <- R_clean[, !near_zero_var_cols]

  # 67029
  # if row is less than 2, can do calculate covariance matrix
  dim_R_clean <- dim(R_clean)
  if (dim_R_clean[1] <= 1) {
    # cat("-dim_exret_wide:", dim(exret_wide), "-dim_R_clean:", dim_R_clean, "low dim\n")
    return(trader_all_factors_weighted(as.IDate(this_date), last_trade = last_trade))
  }
  
  # S_pairwise <- cov(R_clean, use="pairwise.complete.obs")
  # Sigma_shrunk <- linearShrinkLWEst(S_pairwise)
  
  # 3) Call the Ledoit–Wolf routine:
  # nlShrinkLWEst(dat) invokes the analytical estimator presented by Ledoit and Wolf (2018) 
  # for applying a nonlinear shrinkage function to the sample eigenvalues of the covariance matrix.
  # link: [https://search.r-project.org/CRAN/refmans/cvCovEst/html/nlShrinkLWEst.html]
  # Sigma_shrunk <- nlShrinkLWEst(R_clean)
  Sigma_shrunk <- linearShrinkLWEst(R_clean)
  
  # # 4) Invert for portfolio optimization:
  # invSigma <- solve(Sigma_shrunk)
  
  # 5) calulate mu of stock history
  mu_hist <- colMeans(R_clean, na.rm = TRUE)
  mu <- matrix(mu_hist, ncol = 1)
  mu_T <- matrix(mu_hist, nrow = 1)
  
  # 6) rolling average if market excess return
  mu_market <- mean(ff_window$mrp_lag, na.rm = TRUE)
  
  # calculate tangency weight
  # 1) numerator = Σ^{-1} μ
  num <- solve(Sigma_shrunk, mu) 
  #    num is a 2×1 vector
  
  # 2) denominator = μᵀ num
  den <- as.numeric(mu_T %*% num)
  #    den is a single number
  
  # 3) calculate tangency weights
  tan_w <- (num * mu_market) / den
  #    divides each element of `num` by `den`
  

  # final weights with softmax
  exp_w <- exp(num)
  w_softmax <- exp_w / sum(exp_w)
  
  
  matched_idx <- match(this_w$permno, rownames(w_softmax))
  this_w[, w := w_softmax[matched_idx]]
  
  
  
  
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
# get_portfolio(trader_name = "tangency_portfolio")
