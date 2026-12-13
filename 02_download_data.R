if (!exists("universe")) source("01_setup.R")

aapl <- tq_get("AAPL", get = "stock.prices", from = start_date, to = end_date)

head(aapl)         
tail(aapl)        
str(aapl)         
nrow(aapl)         
summary(aapl$adjusted)
