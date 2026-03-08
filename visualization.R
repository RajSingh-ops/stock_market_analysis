for (pkg in c("ggplot2", "dplyr")) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
}

library(ggplot2)
library(dplyr)

stocks <- c("AAPL", "TSLA", "GOOG", "AMZN")

load_clean <- function(ticker) {
  path <- file.path("data", paste0(ticker, "_clean.csv"))
  if (!file.exists(path)) {
    stop("Cleaned file not found: ", path, ". Run data_cleaning.R first.")
  }
  df <- read.csv(path, stringsAsFactors = FALSE)
  df$Date   <- as.Date(df$Date)
  df$Ticker <- ticker
  df
}

all_stocks <- bind_rows(lapply(stocks, load_clean))

stock_colors <- c(
  AAPL = "#1f77b4",
  TSLA = "#d62728",
  GOOG = "#2ca02c",
  AMZN = "#ff7f0e"
)

if (!dir.exists("plots")) dir.create("plots")

for (ticker in stocks) {
  df_ticker <- filter(all_stocks, Ticker == ticker)

  p <- ggplot(df_ticker, aes(x = Date, y = Close)) +
    geom_line(color = stock_colors[ticker], linewidth = 0.8) +
    geom_smooth(method = "loess", se = FALSE, color = "grey40",
                linetype = "dashed", linewidth = 0.5) +
    scale_x_date(date_labels = "%b %Y", date_breaks = "3 months") +
    labs(
      title   = paste(ticker, "- Closing Price Over Time"),
      x       = "Date",
      y       = "Closing Price (USD)",
      caption = "Source: Yahoo Finance via quantmod"
    ) +
    theme_minimal(base_size = 13) +
    theme(
      plot.title       = element_text(face = "bold", size = 15),
      axis.text.x      = element_text(angle = 45, hjust = 1),
      panel.grid.minor = element_blank()
    )

  out_file <- file.path("plots", paste0(ticker, "_closing_price.png"))
  ggsave(out_file, plot = p, width = 10, height = 5, dpi = 150)
  cat("Saved:", out_file, "\n")
}

p_combined <- ggplot(all_stocks, aes(x = Date, y = Close, color = Ticker)) +
  geom_line(linewidth = 0.75, alpha = 0.9) +
  scale_color_manual(values = stock_colors) +
  scale_x_date(date_labels = "%b %Y", date_breaks = "3 months") +
  labs(
    title   = "Closing Price Comparison – AAPL, TSLA, GOOG, AMZN",
    x       = "Date",
    y       = "Closing Price (USD)",
    color   = "Stock",
    caption = "Source: Yahoo Finance via quantmod"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title       = element_text(face = "bold", size = 15),
    axis.text.x      = element_text(angle = 45, hjust = 1),
    panel.grid.minor = element_blank(),
    legend.position  = "top"
  )

combined_out <- file.path("plots", "all_stocks_closing_price.png")
ggsave(combined_out, plot = p_combined, width = 12, height = 6, dpi = 150)
cat("Saved:", combined_out, "\n")

cat("\nAll plots saved to the 'plots/' folder.\n")
