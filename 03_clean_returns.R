if (!exists("universe")) source("01_setup.R")



# read SPY and make the calendar
spy <- read.csv("data/raw/SPY.csv", stringsAsFactors = FALSE)
head(spy)
str(spy)                                  

spy <- spy[!duplicated(spy$date), ]       
spy <- spy[order(spy$date), ]         


prices <- data.frame(date = spy$date, stringsAsFactors = FALSE)
nrow(prices)                            

all_tickers <- c(universe$ticker, market_symbol)
dup_count   <- c()                       

for (tk in all_tickers) {
  d <- read.csv(paste0("data/raw/", tk, ".csv"), stringsAsFactors = FALSE)
  
  dup_count[tk] <- sum(duplicated(d$date))     
  d <- d[!duplicated(d$date), ]                 
  
  prices[[tk]] <- d$adjusted[match(prices$date, d$date)]   
}

dim(prices)                             
prices[1:5, 1:6]                          
prices[nrow(prices), 1:6]           



price_cols <- colnames(prices)[-1]        

n_missing    <- colSums(is.na(prices[, price_cols]))      
pct_missing  <- round(100 * n_missing / nrow(prices), 2)
n_nonpos     <- colSums(prices[, price_cols] <= 0, na.rm = TRUE)  


first_date <- c()
for (tk in price_cols) {
  first_date[tk] <- prices$date[min(which(!is.na(prices[[tk]])))]
}

quality <- data.frame(ticker = price_cols,
                      first_date = first_date,
                      n_missing = n_missing,
                      pct_missing = pct_missing,
                      dup_dates = as.integer(dup_count[price_cols]),
                      nonpositive_prices = n_nonpos,
                      stringsAsFactors = FALSE)

View(quality)
quality[quality$n_missing > 0, ]          
quality[quality$dup_dates > 0, ]          
quality[quality$nonpositive_prices > 0, ] 
quality[quality$first_date > "2004-01-15", ]  

write.csv(quality, "outputs/tables/data_quality.csv", row.names = FALSE)



for (tk in price_cols) {
  prices[[tk]] <- na.locf(prices[[tk]], maxgap = 5, na.rm = FALSE)
}


left_over <- colSums(is.na(prices[, price_cols]))
left_over[left_over > 0]                  



# Prices  ->  Daily log returns

price_matrix <- as.matrix(prices[, price_cols])      
rownames(price_matrix) <- prices$date                

returns <- diff(log(price_matrix))                
dim(returns)
returns[1:3, 1:4]                                   
rownames(returns)[c(1, nrow(returns))]          

# split: the market column vs the 66 stocks
market_ret <- returns[, market_symbol]               
stock_ret  <- returns[, colnames(returns) != market_symbol]
dim(stock_ret)                                    



# Outliers

big <- which(abs(stock_ret) > 0.15, arr.ind = TRUE)
nrow(big)                                            

outliers <- data.frame(date   = rownames(stock_ret)[big[, "row"]],
                       ticker = colnames(stock_ret)[big[, "col"]],
                       log_return = stock_ret[big],
                       stringsAsFactors = FALSE)
outliers <- outliers[order(outliers$date), ]
View(outliers)


head(sort(table(outliers$date), decreasing = TRUE), 10)



# Stale prices check
zero_share <- colMeans(stock_ret == 0, na.rm = TRUE)               
round(head(sort(zero_share, decreasing = TRUE), 5), 3)   




# Reuturns (summary)

# annualised volatility = daily standard deviation x sqrt(252)
vol_annual <- apply(stock_ret, 2, sd, na.rm = TRUE) * sqrt(trading_days)
summary(vol_annual)
round(sort(vol_annual, decreasing = TRUE)[1:5], 3) # most volatile stocks
round(sort(vol_annual)[1:5], 3) # calmest stocks


# market's daily returns over time : volatility clusters in crises
plot(as.Date(names(market_ret)), market_ret, type = "l", col = "steelblue",
     main = "SPY daily log returns, 2004-2024",
     xlab = "Date", ylab = "Daily log return")

# histogram of market returns 
hist(market_ret, breaks = 100, freq = FALSE, col = "grey80",
     main = "Distribution of SPY daily returns", xlab = "Daily log return")
curve(dnorm(x, mean(market_ret), sd(market_ret)), add = TRUE, col = "red", lwd = 2)
# taller middle and fatter tails = extreme days happen more often than a normal curve predicts.

# volatility of the 66 stocks
hist(vol_annual, breaks = 20, col = "lightgreen",
     main = "Annualised volatility of the 66 stocks", xlab = "Volatility")



write.csv(prices,     "data/processed/prices_clean.csv",   row.names = FALSE)
write.csv(stock_ret,  "data/processed/stock_returns.csv",  row.names = TRUE)
write.csv(market_ret, "data/processed/market_returns.csv", row.names = TRUE)


png("outputs/figures/spy_return_histogram.png", width = 900, height = 600)
hist(market_ret, breaks = 100, freq = FALSE, col = "grey80",
     main = "Distribution of SPY daily returns", xlab = "Daily log return")
curve(dnorm(x, mean(market_ret), sd(market_ret)), add = TRUE, col = "red", lwd = 2)
dev.off()

cat("Clean data saved:", nrow(stock_ret), "days x", ncol(stock_ret), "stocks\n")
