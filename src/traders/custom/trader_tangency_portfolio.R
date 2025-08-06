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
                                      # ff_data = ff_factors,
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
                                      lookback_years = 30,
                                      trading_days = 252,
                                      last_trade = NULL) {
  
  # Compute estimation window for history data
  # this_date = as.IDate(14614)
  end_date <- as.IDate(this_date) - 1
  start_date <- as.IDate(this_date) - lookback_years * trading_days
  
  curr <- hist[date==this_date]
  # Merge stock data with ff data
  hist <- hist[date >= start_date & date <= end_date]
  
  
  if (sum(!is.nan(hist$date)) == 0) {
    # cat("No history\n")
    return(trader_all_factors_weighted(as.IDate(this_date), last_trade = last_trade))
  }
  
  # stock screening stage
  # Subset the full stock data to only today’s observations
  need_per <- unique(data[date == this_date]$permno)
  this_data <- curr[date == this_date & permno %in% need_per]
  this_data <- this_data[, lag_beta_mkt := shift(beta_mkt, 2)]
  
  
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
    # s_value = get_rank(lag_be / lag_me),  # Value: higher B/P → higher rank
    # s_size = get_rank(lag_me),            # Size: larger ME → higher rank (we’ll invert later)
    s_mom = get_rank(momentum),           # Momentum: stronger past returns → higher rank
    s_profitability = get_rank(lag_roe),  # Profitability: higher ROE → higher rank
    s_investment = get_rank(lag_i2a),     # Investment: higher I2A → higher rank (we’ll invert)
    s_beta_mkt = get_rank(beta_mkt)       # Market
    # s_profitability = get_rank(lag_roe),  # Profitability: higher ROE → higher rank
    # s_investment = get_rank(lag_i2a)      # Investment: higher I2A → higher rank (we’ll invert)
    s_beta_mkt = get_rank(lag_beta_mkt, 10)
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
  this_w <- this_w[, .(permno, s = get_rank(
                            # 1 * fcoalesce(as.numeric(s_value), 0)    - # lower exposure to the value factor
                            # 1 * fcoalesce(as.numeric(s_size), 0)     +
                            + 1 * fcoalesce(as.numeric(s_mom), 0)
                            # 1 * fcoalesce(as.numeric(s_profitability), 0)  -
                            # fcoalesce(as.numeric(s_investment), 0) -
                            #   fcoalesce(as.numeric(s_investment), 0) +
                            - 1 * fcoalesce(as.numeric(s_beta_mkt), 0)
  ))]
  
  # Select the top‑decile stocks (s == 10), assign signal proportional weights
  this_w <- this_w[get_rank(s) == 10, .(
    permno,
    w = s/sum(s, na.rm = TRUE)   
  )]
  
  
  # 2) subset hist to only those rows whose permno is in that vector
  hist_selected <- stock_hist[date < this_date][this_w, on = "permno"]

  # Pivot to wide matrix: rows = dates, cols = permno
  exret_wide <- dcast(
    hist_selected,
    date   ~ permno,           # rows = dates, columns = each permno
    value.var = "exret",       # the column whose values fill the matrix
    fill = NA_real_            # (optional) what to put where data is missing
  )

  # Prepare your returns matrix (no NAs):
  # --- 2) LOCF per-column, then fill leading NAs with 0 ---
  cols <- setdiff(names(exret_wide), "date")

  # detect fully‐NA columns
  all_na <- sapply(exret_wide[, ..cols], function(x) all(is.na(x)))
  # drop them
  exret_wide[, (names(all_na)[all_na]) := NULL]

    w = as.numeric(get_rank(s) == 10)   # 1 for top‑decile, 0 otherwise
  )]
  
  this_w[, w := w/sum(w, na.rm = TRUE)]
  
  
  
  # # 1) pull out factor screened out stocks (permnos) 
  # stocks_selected <- this_w[w > 0 & !is.na(w), permno]
  # 
  # # 2) subset hist to only those rows whose permno is in that vector
  # hist_selected <- hist[ permno %in% stocks_selected ]
  # 
  # # Pivot to wide matrix: rows = dates, cols = permno
  # exret_wide <- dcast(
  #   hist_selected,
  #   date   ~ permno,           # rows = dates, columns = each permno
  #   value.var = "exret",       # the column whose values fill the matrix
  #   fill = NA_real_            # (optional) what to put where data is missing
  # )
  # 
  # # 1) Prepare your returns matrix (no NAs):
  # # cat("this_date:", this_date, "\n")
  # # R_clean <- as.matrix(exret_wide[complete.cases(exret_wide), -1, with = FALSE])
  # 
  # # --- 2) LOCF per-column, then fill leading NAs with 0 ---
  # cols <- setdiff(names(exret_wide), "date")
  # 
  # # detect fully‐NA columns
  # all_na <- sapply(exret_wide[, ..cols], function(x) all(is.na(x)))
  # # drop them
  # exret_wide[, (names(all_na)[all_na]) := NULL]
  # 
  # cols <- setdiff(names(exret_wide), "date")
  # exret_wide[, (cols) := lapply(.SD, function(x) {
  #   # forward fill, leaving leading NAs
  #   x2 <- nafill(x, type = "locf")
  #   # backward fill leading gaps (first non‐NA) -> ensures no NA at top
  #   x3 <- nafill(x2, type = "nocb")
  #   # # catch-all: if still NA (i.e. column was entirely missing), set to 0
  #   # x3[is.na(x3)] <- 0
  #   x3
  # }), .SDcols = cols]
  # 
  # # detect fully‐NA columns
  # all_na <- sapply(exret_wide[, ..cols], function(x) all(is.na(x)))
  # # drop them
  # exret_wide[, (names(all_na)[all_na]) := NULL]
  # 
  # R_clean <- as.matrix(exret_wide[, -1, with = FALSE])
  # 
  # # Remove columns with zero variance
  # # epsilon <- 1e-10
  # # near_zero_var_cols <- apply(R_clean, 2, function(x) var(x, na.rm = TRUE) < epsilon)
  # # R_clean <- R_clean[, !near_zero_var_cols]
  # 
  # # 67029
  # # if row is less than 2, can do calculate covariance matrix
  # dim_R_clean <- dim(R_clean)
  # if (dim_R_clean[1] <= 1) {
  #   # cat("-dim_exret_wide:", dim(exret_wide), "-dim_R_clean:", dim_R_clean, "low dim\n")
  #   return(trader_all_factors_weighted(as.IDate(this_date), last_trade = last_trade))
  # }
  # 
  # # S_pairwise <- cov(R_clean, use="pairwise.complete.obs")
  # # Sigma_shrunk <- linearShrinkLWEst(S_pairwise)
  # 
  # # 3) Call the Ledoit–Wolf routine:
  # # nlShrinkLWEst(dat) invokes the analytical estimator presented by Ledoit and Wolf (2018) 
  # # for applying a nonlinear shrinkage function to the sample eigenvalues of the covariance matrix.
  # # link: [https://search.r-project.org/CRAN/refmans/cvCovEst/html/nlShrinkLWEst.html]
  # # Sigma_shrunk <- nlShrinkLWEst(R_clean)
  # Sigma_shrunk <- linearShrinkLWEst(R_clean)
  # colnames(Sigma_shrunk) <- colnames(R_clean)
  # 
  # # # 4) Invert for portfolio optimization:
  # # invSigma <- solve(Sigma_shrunk)
  # 
  # # 5) calulate mu of stock history
  # mu_hist <- colMeans(R_clean, na.rm = TRUE)
  # mu <- matrix(mu_hist, ncol = 1)
  # mu_T <- matrix(mu_hist, nrow = 1)
  # 
  # # 6) rolling average if market excess return
  # mu_market <- mean(hist[date >= start_date & date <= end_date]$mrp, na.rm = TRUE)
  # 
  # # calculate tangency weight
  # # 1) numerator = Σ^{-1} μ
  # num <- solve(Sigma_shrunk, mu) 
  # #    num is a 2×1 vector
  # 
  # # 2) denominator = μᵀ num
  # den <- as.numeric(mu_T %*% num)
  # #    den is a single number
  # 
  # # 3) calculate tangency weights
  # tan_w <- (num * mu_market) / den
  # colnames(tan_w) <- c("w")
  # #    divides each element of `num` by `den`
  # 
  # 
  # # final weights with softmax
  # # exp_w <- exp(10000*tan_w)
  # # w_softmax <- exp_w / sum(exp_w)
  # tan_w <- as.data.table(tan_w, keep.rownames = "permno")[w>0]
  # tan_w[, w := w/sum(w, na.rm = TRUE)]
  # 
  # 
  # matched_idx <- match(this_w$permno, as.numeric(tan_w$permno))
  # this_w[, w := w_softmax[matched_idx]]
  
  
  
  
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