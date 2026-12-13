if (!exists("universe")) source("01_setup.R")

# load the clean returns

stock_ret  <- as.matrix(read.csv("data/processed/stock_returns.csv",  row.names = 1))
market_ret <- read.csv("data/processed/market_returns.csv", row.names = 1)[, 1]
names(market_ret) <- rownames(stock_ret)      # label each market return with its date


if (!all(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", rownames(stock_ret)))) {
  stop("Row names are not in YYYY-MM-DD format. Re-create the CSV with Step 7 of File 3.")
}

dim(stock_ret)                                
stock_ret[1:3, 1:4]
sum(is.na(stock_ret))                       

# Put the columns in sector order
stock_ret <- stock_ret[, universe$ticker]
colnames(stock_ret)[1:8]                    



# cut out the train and test windows for each event
ev <- events[2, ]
ev

keep_train <- rownames(stock_ret) >= ev$train_start & rownames(stock_ret) <= ev$train_end
sum(keep_train)                           

covid_train <- stock_ret[keep_train, ]
covid_test  <- stock_ret[rownames(stock_ret) >= ev$test_start &
                           rownames(stock_ret) <= ev$test_end, ]
dim(covid_train)                            
dim(covid_test)                           

C_train <- cor(covid_train)                   
dim(C_train)
round(C_train[1:4, 1:4], 2)                 


mean(C_train[upper.tri(C_train)])
mean(cor(covid_test)[upper.tri(cor(covid_test))])



# heatmaps
draw_heatmap <- function(M, plot_title) {
  
  C <- cor(M)
  n <- ncol(C)
  
  corrplot(C, method = "color",
           col = colorRampPalette(c("navy", "white", "yellow", "red", "darkred"))(200),
           order = "original",                
           tl.cex = 0.45, tl.col = "black",   
           title = plot_title, mar = c(0, 0, 2, 0))
  
  
  for (s in 1:11) {
    first <- (s - 1) * 6 + 1                
    last  <- s * 6                      
    rect(first - 0.5, n - last + 0.5, last + 0.5, n - first + 1.5,
         border = "black", lwd = 1.5)
  }
}

# COVID calm period, then on the COVID crash:
draw_heatmap(covid_train, "COVID 2020 - CALM period (2015-2019)")
draw_heatmap(covid_test,  "COVID 2020 - CRASH period (Feb-Apr 2020)")



for (i in 1:nrow(events)) {
  
  ev <- events[i, ]
  tr <- stock_ret[rownames(stock_ret) >= ev$train_start & rownames(stock_ret) <= ev$train_end, ]
  te <- stock_ret[rownames(stock_ret) >= ev$test_start  & rownames(stock_ret) <= ev$test_end, ]
  name <- gsub(" ", "_", ev$event)      
  
  draw_heatmap(tr, paste(ev$event, "- calm (training) period"))
  png(paste0("outputs/figures/heatmap_", name, "_calm.png"), width = 1100, height = 1100, res = 130)
  draw_heatmap(tr, paste(ev$event, "- calm (training) period"))
  dev.off()
  
  draw_heatmap(te, paste(ev$event, "- crash (test) period"))
  png(paste0("outputs/figures/heatmap_", name, "_crash.png"), width = 1100, height = 1100, res = 130)
  draw_heatmap(te, paste(ev$event, "- crash (test) period"))
  dev.off()
}
list.files("outputs/figures")



sec <- universe$sector                      
same_sector <- outer(sec, sec, "==")
same_sector[1:7, 1:7]                       

within_between <- function(M) {
  C <- cor(M)
  upper <- upper.tri(C)                       
  within  <- mean(C[same_sector & upper])
  between <- mean(C[!same_sector & upper])
  return(c(within = within, between = between))
}

wb <- data.frame()                          
for (i in 1:nrow(events)) {
  ev <- events[i, ]
  tr <- stock_ret[rownames(stock_ret) >= ev$train_start & rownames(stock_ret) <= ev$train_end, ]
  te <- stock_ret[rownames(stock_ret) >= ev$test_start  & rownames(stock_ret) <= ev$test_end, ]
  a <- within_between(tr)
  b <- within_between(te)
  wb <- rbind(wb,
              data.frame(event = ev$event, window = "Calm (train)",  pairs = "within sector",  rho = a["within"]),
              data.frame(event = ev$event, window = "Calm (train)",  pairs = "between sectors", rho = a["between"]),
              data.frame(event = ev$event, window = "Crash (test)",  pairs = "within sector",  rho = b["within"]),
              data.frame(event = ev$event, window = "Crash (test)",  pairs = "between sectors", rho = b["between"]))
}
rownames(wb) <- NULL
wb$rho <- round(wb$rho, 3)
View(wb)
write.csv(wb, "outputs/tables/within_between_sector_corr.csv", row.names = FALSE)

# Bar chart 
p1 <- ggplot(wb, aes(x = window, y = rho, fill = pairs)) +
  geom_col(position = "dodge") +
  geom_text(aes(label = rho), position = position_dodge(width = 0.9), vjust = -0.3, size = 3) +
  facet_wrap(~ event) +
  labs(title = "Average correlation: same-sector pairs vs different-sector pairs",
       subtitle = "The gap between the bars shows how much information the sector label carries",
       x = "", y = "Average pairwise correlation", fill = "Stock pairs")
p1
ggsave("outputs/figures/within_vs_between.png", p1, width = 10, height = 5)



# rolling average correlation
window_size <- 60
ends <- seq(window_size, nrow(stock_ret), by = 5) 
length(ends)

roll_cor <- c()                                     
for (j in 1:length(ends)) {
  e <- ends[j]
  chunk <- stock_ret[(e - window_size + 1):e, ]     
  chunk <- chunk[, colSums(is.na(chunk)) == 0]    
  C <- cor(chunk)
  roll_cor[j] <- mean(C[upper.tri(C)])
}

roll_df <- data.frame(date = as.Date(rownames(stock_ret)[ends]), avg_cor = roll_cor)
head(roll_df)


shade <- data.frame(xmin = as.Date(events$test_start), xmax = as.Date(events$test_end),
                    label = events$event)

p2 <- ggplot(roll_df, aes(x = date, y = avg_cor)) +
  geom_rect(data = shade, aes(xmin = xmin, xmax = xmax, ymin = 0, ymax = 1),
            inherit.aes = FALSE, fill = "red", alpha = 0.2) +
  geom_line(colour = "darkblue") +
  coord_cartesian(ylim = c(0, max(roll_df$avg_cor) * 1.05)) +
  labs(title = "Average pairwise correlation of the 66 stocks (rolling 60 days)",
       subtitle = "Red = crash windows. Correlations jump when diversification is needed most.",
       x = "", y = "Average correlation")
p2
ggsave("outputs/figures/rolling_correlation.png", p2, width = 10, height = 5)



# volatility by sector 
vol_annual <- apply(stock_ret, 2, sd, na.rm = TRUE) * sqrt(trading_days)
vol_df <- data.frame(ticker = names(vol_annual),
                     sector = universe$sector,
                     volatility = as.numeric(vol_annual))
vol_df$sector <- factor(vol_df$sector, levels = sector_names)   

p3 <- ggplot(vol_df, aes(x = sector, y = volatility, fill = sector)) +
  geom_boxplot(show.legend = FALSE) +
  geom_jitter(width = 0.1, size = 1) +
  labs(title = "Annualised volatility by sector (2004-2024)", x = "", y = "Volatility") +
  theme(axis.text.x = element_text(angle = 40, hjust = 1))
p3
ggsave("outputs/figures/volatility_by_sector.png", p3, width = 9, height = 5.5)


round(sort(tapply(vol_df$volatility, vol_df$sector, mean)), 3)



# market with the crash windows marked
mk <- data.frame(date = as.Date(names(market_ret)),
                 level = 100 * exp(cumsum(market_ret)))

p4 <- ggplot(mk, aes(x = date, y = level)) +
  geom_rect(data = shade, aes(xmin = xmin, xmax = xmax, ymin = min(mk$level), ymax = max(mk$level)),
            inherit.aes = FALSE, fill = "red", alpha = 0.2) +
  geom_line() +
  scale_y_log10() +
  labs(title = "S&P 500 (SPY) with the three crash test windows",
       x = "", y = "Index level (start = 100, log scale)")
p4
ggsave("outputs/figures/market_with_crashes.png", p4, width = 10, height = 5)

cat("EDA finished. Figures saved in outputs/figures\n")
