if (!requireNamespace("quantmod", quietly = TRUE)) {
  install.packages("quantmod")
}

library(quantmod)

stocks     <- c("AAPL", "TSLA", "GOOG", "AMZN")
start_date <- "2022-01-01"
end_date   <- Sys.Date()

if (!dir.exists("data")) {
  dir.create("data")
}

for (ticker in stocks) {
  cat("Downloading", ticker, "...\n")

  tryCatch({
    getSymbols(
      Symbols = ticker,
      src      = "yahoo",
      from     = start_date,
      to       = end_date,
      auto.assign = TRUE
    )

    stock_xts <- get(ticker)

    stock_df <- as.data.frame(stock_xts)
    stock_df$Date <- index(stock_xts)

    col_names <- colnames(stock_df)
    col_names <- gsub(paste0(ticker, "\\."), "", col_names)
    colnames(stock_df) <- col_names

    stock_df <- stock_df[, c("Date", setdiff(names(stock_df), "Date"))]

    output_path <- file.path("data", paste0(ticker, ".csv"))
    write.csv(stock_df, file = output_path, row.names = FALSE)
    cat("Saved:", output_path, "\n")

  }, error = function(e) {
    cat("Error downloading", ticker, ":", conditionMessage(e), "\n")
  })
}

cat("\nAll stock data downloaded and saved to the 'data/' folder.\n")
