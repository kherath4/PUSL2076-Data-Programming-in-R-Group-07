if (!exists("universe")) source("01_setup.R")

aapl <- tq_get("AAPL", get = "stock.prices", from = start_date, to = end_date)

head(aapl)         
tail(aapl)        
str(aapl)         
nrow(aapl)         
summary(aapl$adjusted)

#'adjusted' fixes past prices for splits AND dividends.
plot(aapl$date, aapl$close, type = "l", col = "red",
     main = "AAPL: raw close (red) vs adjusted (blue)",
     xlab = "Date", ylab = "Price (USD)")
lines(aapl$date, aapl$adjusted, col = "blue")

download_one <- function(ticker) {
  
  x <- tryCatch(
    tq_get(ticker, get = "stock.prices", from = start_date, to = end_date),
    error = function(e) NULL
  )
  
  if (is.null(x) || !is.data.frame(x) || nrow(x) == 0) {
    return(FALSE)               
  }
  
  out <- data.frame(date = as.character(x$date),
                    adjusted = x$adjusted,
                    stringsAsFactors = FALSE)
  
  write.csv(out, paste0("data/raw/", ticker, ".csv"), row.names = FALSE)
  return(TRUE)                  
}

download_one("MSFT")
list.files("data/raw")
head(read.csv("data/raw/MSFT.csv"))
