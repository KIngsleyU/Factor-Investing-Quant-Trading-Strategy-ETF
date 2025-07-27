# Load required libraries
library(httr)
library(digest)
library(data.table)

# Define download path and create directory if needed
# Use data_dir parameter if available, otherwise default to "data"
download_path <- if (exists("data_dir")) data_dir else "data"
if (!dir.exists(download_path)) {
  dir.create(download_path, recursive = TRUE)
  cat("Created data directory:", download_path, "\n")
}

# Define file download list
files_to_download <- list(
  stock.csv = "http://evan-jo.com/data/stock.csv",
  ff_factors_daily.csv = "http://evan-jo.com/data/ff_factors_daily.csv"
)

# SHA-256 checksums for each file (or set to NULL to skip)
checksums <- list(
  stock.csv = "3c6a528436ff31ae498f155b70545c888ea28492553a573c0f7dc7d3da7012a4",
  ff_factors_daily.csv = "c5365f70cf63ea19b26695ee67d136f10c87806eda5a3d6935da64935bfb570e"
)

# Function to verify file checksum
verify_checksum <- function(file_path, expected_hash) {
  if (is.null(expected_hash)) return(TRUE)
  
  tryCatch({
    actual_hash <- digest(file = file_path, algo = "sha256", serialize = FALSE)
    return(identical(tolower(actual_hash), tolower(expected_hash)))
  }, error = function(e) {
    message("Checksum verification failed: ", e$message)
    return(FALSE)
  })
}

# Robust downloader with retry, redirect, and checksum
download_and_verify <- function(url, destfile, expected_hash = NULL, retries = 3) {
  attempt <- 1
  while (attempt <= retries) {
    cat(sprintf("Downloading %s (attempt %d/%d)\n", basename(destfile), attempt, retries))
    
    # Resolve final URL (follow redirects)
    head_res <- tryCatch(
      HEAD(url, config(followlocation = TRUE)), 
      error = function(e) NULL
    )
    if (is.null(head_res) || status_code(head_res) >= 400) {
      Sys.sleep(1)
      attempt <- attempt + 1
      next
    }
    final_url <- head_res$url
    
    # Download with progress bar
    res <- tryCatch(
      GET(final_url, write_disk(destfile, overwrite = TRUE), progress()),
      error = function(e) NULL
    )
    
    if (is.null(res) || status_code(res) != 200) {
      cat("Download failed, retrying...\n")
      if (file.exists(destfile)) file.remove(destfile)
      Sys.sleep(1)
      attempt <- attempt + 1
      next
    }
    
    # Validate file size
    size <- file.info(destfile)$size
    if (is.na(size) || size == 0) {
      cat("Empty file, retrying...\n")
      file.remove(destfile)
      Sys.sleep(1)
      attempt <- attempt + 1
      next
    }
    
    # Checksum validation
    if (!is.null(expected_hash)) {
      if (verify_checksum(destfile, expected_hash)) {
        cat("Checksum verified\n")
      } else {
        cat("Checksum mismatch, retrying...\n")
        file.remove(destfile)
        Sys.sleep(1)
        attempt <- attempt + 1
        next
      }
    }
    
    cat("Download successful:", basename(destfile), "\n\n")
    return(TRUE)
  }
  
  message("All download attempts failed for ", basename(destfile))
  message("Try to download manually and add to the data folder")
  return(FALSE)
}

# Download files if missing
for (filename in names(files_to_download)) {
  path <- file.path(download_path, filename)
  if (!file.exists(path)) {
    url <- files_to_download[[filename]]
    expected_hash <- checksums[[filename]]
    success <- download_and_verify(url, path, expected_hash, retries = 3)
    if (!success) stop("Download failed for file: ", filename)
  } else {
    cat("File already exists:", filename, "\n")
  }
}

# Load data into R
cat("Loading data...\n")
stock <- fread(file.path(download_path, "stock.csv"))
ff_factors <- fread(file.path(download_path, "ff_factors_daily.csv"))

# Display data summary
cat("Data loaded successfully!\n")

# Stock dataset details
cat("Stock dataset dimensions:", nrow(stock), "rows ×", ncol(stock), "columns\n")
cat("Stock column names:", paste(names(stock), collapse = ", "), "\n")
cat("Stock date range:", as.character(min(stock$date)), "to", as.character(max(stock$date)), "\n\n")

# FF factors dataset details
cat("FF factors dataset dimensions:", nrow(ff_factors), "rows ×", ncol(ff_factors), "columns\n")
cat("FF factors column names:", paste(names(ff_factors), collapse = ", "), "\n")
cat("FF factors date range:", as.character(min(ff_factors$date)), "to", as.character(max(ff_factors$date)), "\n\n")

