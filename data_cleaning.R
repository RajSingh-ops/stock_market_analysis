stocks <- c("AAPL", "TSLA", "GOOG", "AMZN")

if (!dir.exists("data")) {
  dir.create("data")
}

keep_cols <- c("Date", "Open", "High", "Low", "Close", "Volume")

for (ticker in stocks) {
  cat("Cleaning", ticker, "...\n")

  input_path <- file.path("data", paste0(ticker, ".csv"))

  if (!file.exists(input_path)) {
    cat("File not found:", input_path, "- skipping.\n")
    next
  }

  df <- read.csv(input_path, stringsAsFactors = FALSE)

  df$Date <- as.Date(df$Date)

  available <- intersect(keep_cols, colnames(df))
  missing   <- setdiff(keep_cols, colnames(df))

  if (length(missing) > 0) {
    cat("  Warning: missing columns in", ticker, ":", paste(missing, collapse = ", "), "\n")
  }

  df <- df[, available, drop = FALSE]

  na_count_before <- sum(is.na(df))
  if (na_count_before > 0) {
    cat("  Found", na_count_before, "NA values in", ticker, "- removing affected rows.\n")
    df <- df[complete.cases(df), ]
  }

  dup_count <- sum(duplicated(df$Date))
  if (dup_count > 0) {
    cat("  Found", dup_count, "duplicate date rows - keeping first occurrence.\n")
    df <- df[!duplicated(df$Date), ]
  }

  df <- df[order(df$Date), ]

  numeric_cols <- intersect(c("Open", "High", "Low", "Close", "Volume"), colnames(df))
  df[numeric_cols] <- lapply(df[numeric_cols], as.numeric)

  output_path <- file.path("data", paste0(ticker, "_clean.csv"))
  write.csv(df, file = output_path, row.names = FALSE)

  cat("  Rows after cleaning:", nrow(df), "\n")
  cat("  Saved:", output_path, "\n")
}

cat("\nData cleaning complete. Cleaned files saved to 'data/' folder.\n")
