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

all_tickers <- c(universe$ticker, market_symbol)
length(all_tickers)              

failed <- c()                   

for (tk in all_tickers) {
  file_path <- paste0("data/raw/", tk, ".csv")
  
  if (file.exists(file_path)) {
    next                        
  }
  
  cat("Downloading", tk, "...\n")
  ok <- download_one(tk)
  
  if (ok == FALSE) {
    cat("   FAILED:", tk, "\n")
    failed <- c(failed, tk)   
  }
  
  Sys.sleep(1)                  
}

cat("\nFinished. Failed tickers:", failed, "\n")
length(list.files("data/raw")) 

log_table <- data.frame(ticker = all_tickers, n_rows = NA,
                        first_date = NA, last_date = NA,
                        stringsAsFactors = FALSE)

for (i in 1:nrow(log_table)) {
  f <- paste0("data/raw/", log_table$ticker[i], ".csv")
  if (file.exists(f)) {
    d <- read.csv(f, stringsAsFactors = FALSE)
    log_table$n_rows[i]     <- nrow(d)
    log_table$first_date[i] <- d$date[1]
    log_table$last_date[i]  <- d$date[nrow(d)]
  }
}

View(log_table)
write.csv(log_table, "outputs/tables/download_log.csv", row.names = FALSE)

#quality checks
log_table[is.na(log_table$n_rows), ]            
log_table[log_table$first_date > "2004-01-15", ] 
summary(log_table$n_rows)
