# Usman Cheema | BDA400 | Assignment 5
# Load stock prices using the Assignment 1 data loader and make one data frame per symbol.
# The technical indicator functions in scripts 01-09 use base R only.

source("01_load_stock_data_from_Assignment1.R")

stock_data <- load_stock_data("portfolio.txt")

stock_data_frames <- list()

for (symbol in names(stock_data)) {
  stock_table <- data.frame(
    Date = as.Date(index(stock_data[[symbol]])),
    Open = as.numeric(quantmod::Op(stock_data[[symbol]])),
    High = as.numeric(quantmod::Hi(stock_data[[symbol]])),
    Low = as.numeric(quantmod::Lo(stock_data[[symbol]])),
    Close = as.numeric(quantmod::Cl(stock_data[[symbol]])),
    Volume = as.numeric(quantmod::Vo(stock_data[[symbol]]))
  )

  stock_data_frames[[symbol]] <- stock_table
  write.csv(stock_table, paste0(symbol, "_stock_data.csv"), row.names = FALSE)
}

print(names(stock_data_frames))
print(head(stock_data_frames[[1]]))
