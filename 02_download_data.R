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