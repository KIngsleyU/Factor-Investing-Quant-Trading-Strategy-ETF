# Stock Data Pipeline: WRDS CRSP Extraction
cat("Stock Data Pipeline: WRDS CRSP Extraction......\n")


# Log: start loading env
cat("[1] Loading .env file...\n")
load_dot_env(file = ".env")
cat("[1] .env loaded\n\n")

# 1) Establish a connection
cat("[2] Connecting to WRDS...\n")
con <- dbConnect(
  Postgres(),
  host     = "wrds-pgdata.wharton.upenn.edu",
  port     = 9737,
  dbname   = "wrds",
  user     = Sys.getenv("WRDS_USER"),
  password = Sys.getenv("WRDS_PW"),
  sslmode  = "require"
)
cat("[2] Connected to WRDS\n\n")

# 3) Define your permno vector
cat("[3] Gathering permno list...\n")
permnos <- unique(stock$permno)
cat("[3] Found", length(permnos), "unique permnos\n\n")

# 4) Build & run SQL
cat("[4] Building and sending SQL query...\n")
sql <- sprintf("
  SELECT
    d.permco,
    d.permno,
    s.ticker        AS ticker,
    d.date,
    d.prc,
    d.ret,
    d.vol,
    d.shrout
  FROM crsp.dsf AS d
  LEFT JOIN crsp.stocknames AS s
    ON d.permno = s.permno
   AND s.namedt <= d.date
   AND (s.nameenddt IS NULL OR s.nameenddt >= d.date)
  WHERE d.permno IN (%s)
    AND d.date BETWEEN '2005-01-01' AND '2009-12-31'
  ORDER BY d.permno, d.date
", paste(permnos, collapse = ","))
df_crsp <- dbGetQuery(con, sql)
cat("[4] Query complete: retrieved", nrow(df_crsp), "rows\n\n")

# 5) Convert to data.table and coerce types
cat("[5] Converting to data.table and parsing dates...\n")
dt_crsp <- as.data.table(df_crsp)
dt_crsp[, date := as.IDate(date)]
cat("[5] Conversion done\n\n")

# 6) Set key on stock_pre2010
cat("[6] Copying dt_crsp to stock_pre2010 and setting key...\n")
stock_pre2010 <- copy(dt_crsp)
setkeyv(stock_pre2010, c("permno", "date"))
cat("[6] stock_pre2010 keyed by permno, date\n\n")

# 7) Concatenate with historical stock
cat("[7] Binding pre-2010 data with stock...\n")
stock_hist <- rbindlist(
  list(stock_pre2010, stock),
  use.names = TRUE,
  fill      = TRUE
)
setkeyv(stock_hist, c("permno", "date"))
cat("[7] stock_hist has", nrow(stock_hist), "rows and is keyed\n\n")

# 8) Calculate cumulative log returns
cat("[8] Calculating cumulative log returns...\n")
stock_hist[, cumulative_log_ret := cumsum(log(1 + ifelse(is.na(ret), 0, ret))), by = "permno"]
cat("[8] Cumulative log returns done\n\n")

# 9) Calculate momentum
cat("[9] Computing momentum...\n")
temp <- copy(stock_hist)[, momentum := shift(cumulative_log_ret, momentum_start) -
                           shift(cumulative_log_ret, momentum_end)]

# if temp already has rf/mrp, remove them:
temp[, c("rf", "mrp") := NULL]
cat("[9] Momentum computed\n\n")

# 10) Merge with ff_factors and compute exret
cat("[10] Merging with ff_factors and computing exret...\n")
stock_hist <- merge(temp, ff_factors[, .(date, rf, mrp)], by = "date", all.x = TRUE)
stock_hist[, exret := ret - rf]
cat("[10] Merge complete; exret column added\n\n")

# 11) Compute lagged values
cat("[11] Computing lag_exret and lag_rf...\n")
stock_hist[, lag_exret := shift(exret, 2)]
stock_hist[, lag_rf    := shift(rf, 2)]
cat("[11] Lagged columns added;\n Process complete\n")
