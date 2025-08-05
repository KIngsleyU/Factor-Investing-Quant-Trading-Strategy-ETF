# Make sure you’ve set your WRDS credentials as environment variables:
# Sys.setenv(WRDS_USER="your_username", WRDS_PW="your_password")
load_dot_env(file = ".env")

# 1) Establish a connection
con <- dbConnect(
  Postgres(),
  host     = "wrds-pgdata.wharton.upenn.edu",
  port     = 9737,
  dbname   = "wrds",
  user     = Sys.getenv("WRDS_USER"),
  password = Sys.getenv("WRDS_PW"),
  sslmode  = "require"
)

# 3) Define your permno vector
permnos <- unique(stock$permno)  # ← replace with your actual permnos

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

# 5) Convert to data.table and coerce types
dt_crsp <- as.data.table(df_crsp)
stock_pre2010 <- dt_crsp[, date := as.IDate(date)]

# make primary key: c("permno", "date")
setkeyv(stock_pre2010, c("permno", "date")) 

# concat (stock_pre2010, stock)
stock_hist <- rbindlist(
  list(stock_pre2010, stock),
  use.names = TRUE,    # match on column names
  fill      = TRUE     # fill missing cols with NA
)

# make primary key: c("permno", "date")
setkeyv(stock_hist, c("permno", "date")) 

# Calculate cumulative log returns
stock_hist[, cumulative_log_ret := cumsum(log(1 + ifelse(is.na(ret), 0, ret))), by = "permno"]

# Calculate momentum
stock_hist[, momentum := shift(cumulative_log_ret, momentum_start) - 
                         shift(cumulative_log_ret, momentum_end)]

# merge stock with ff_factors to calculate excess market returns then calculate 3months rolling market beta
stock_hist <- merge(stock_hist, ff_factors[, .(date, lag_rf = shift(rf, 0), lag_mrp = shift(mrp, 0))], by = c("date"), all.x = TRUE)
stock_hist[, exret := shift(ret, 0) - lag_rf]
# stock_hist[, 
#   beta_mkt := 
#     rollapplyr(
#       data = cbind(exret, lag_mrp),
#       width = 63,
#       FUN = function(X) {
#         # X is a 252×2 matrix: col1=ret_ex, col2=mrp
#         cov(X[,1], X[,2], use = "pairwise.complete.obs") /
#           var(X[,2],      na.rm = TRUE)
#       },
#       by.column = FALSE,
#       fill = NA
#     ),
#   by = permno
# ]
# stock_hist[, beta_mkt:=shift(beta_mkt, 2)]
stock_hist[, lag_exret:=shift(exret, 2)]
stock_hist[, lag_rf:=shift(lag_rf, 2)]
