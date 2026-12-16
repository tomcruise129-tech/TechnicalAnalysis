library(quantmod)

load_stock_data <- function(file = "portfolio.txt",
                            from = Sys.Date() - 365,
                            to = Sys.Date()) {
  symbols <- readLines(file, warn = FALSE)
  symbols <- trimws(symbols)
  symbols <- symbols[nzchar(symbols)]
  stock_data <- list()

  for (symbol in symbols) {
    data <- tryCatch(
      getSymbols(symbol, src = "yahoo", from = from, to = to,
                 auto.assign = FALSE),
      error = function(e) {
        message("Could not download ", symbol, ": ", e$message)
        NULL
      }
    )
    if (!is.null(data)) stock_data[[symbol]] <- data
  }
  stock_data
}
