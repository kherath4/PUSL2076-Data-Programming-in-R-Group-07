if (!exists("universe")) source("01_setup.R")



stock_ret  <- as.matrix(read.csv("data/processed/stock_returns.csv",  row.names = 1))
market_ret <- read.csv("data/processed/market_returns.csv", row.names = 1)[, 1]
names(market_ret) <- rownames(stock_ret)
stock_ret  <- stock_ret[, universe$ticker]            # sector order


if (!all(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", rownames(stock_ret)))) {
  stop("Row names are not YYYY-MM-DD. Re-create the CSV with Step 7 of File 3.")
}



# Beta = how strongly a stock moves when the market moves.

ev <- events[2, ]                                     
train <- stock_ret[rownames(stock_ret) >= ev$train_start &
                     rownames(stock_ret) <= ev$train_end, ]
mkt_train <- market_ret[rownames(train)]               

fit <- lm(train[, "AAPL"] ~ mkt_train)                
summary(fit)                                           
coef(fit)                                              


plot(mkt_train, train[, "AAPL"], pch = 16, cex = 0.5, col = "grey40",
     main = "AAPL vs market, daily returns 2015-2019",
     xlab = "Market (SPY) return", ylab = "AAPL return")
abline(fit, col = "red", lwd = 2)


# downside beta
down <- mkt_train < 0                                 
sum(down)                                              
coef(lm(train[down, "AAPL"] ~ mkt_train[down]))[2]     
coef(fit)[2]                                    



# all functions live in helpers.R

source("helpers.R")

ed <- get_event_data(stock_ret, market_ret, events[2, ])    
names(ed)                                              
dim(ed$train); dim(ed$test)                         

feat <- make_features(ed$train, ed$mkt_train)
View(feat)
head(feat)
summary(feat)


feat[feat$ticker == "AAPL", ]



#build the full dataset for all 3 events

all_feat <- data.frame()                               

for (i in 1:nrow(events)) {
  ed   <- get_event_data(stock_ret, market_ret, events[i, ])
  feat <- make_features(ed$train, ed$mkt_train)
  
  feat$sector     <- universe$sector[match(feat$ticker, universe$ticker)]
  feat$crisis_ret <- as.numeric(exp(colSums(ed$test)) - 1)   
  feat$event      <- events$event[i]
  
  all_feat <- rbind(all_feat, feat)               
}

all_feat$sector <- factor(all_feat$sector, levels = sector_names)
dim(all_feat)                                       
table(all_feat$event)
View(all_feat)

write.csv(all_feat, "outputs/tables/features_all_events.csv", row.names = FALSE)

# how bad was each crash on average
tapply(all_feat$crisis_ret, all_feat$event, mean)      
covid <- all_feat[all_feat$event == "COVID 2020", ]
head(covid[order(covid$crisis_ret), c("ticker", "sector", "beta", "crisis_ret")], 5)   
tail(covid[order(covid$crisis_ret), c("ticker", "sector", "beta", "crisis_ret")], 5)   



# (scatter plots + correlations)

sector_colours <- rainbow(11)[as.numeric(all_feat$sector)]   

par(mfrow = c(1, 3))                                   
for (e in events$event) {
  d <- all_feat[all_feat$event == e, ]
  plot(d$beta, d$crisis_ret, pch = 16, col = rainbow(11)[as.numeric(d$sector)],
       main = e, xlab = "Beta before the crash", ylab = "Return during the crash")
  abline(lm(crisis_ret ~ beta, data = d), lwd = 2)     
}
par(mfrow = c(1, 1))                                   

png("outputs/figures/regression_beta_vs_crash_return.png", width = 1500, height = 500, res = 120)
par(mfrow = c(1, 3))
for (e in events$event) {
  d <- all_feat[all_feat$event == e, ]
  plot(d$beta, d$crisis_ret, pch = 16, col = rainbow(11)[as.numeric(d$sector)],
       main = e, xlab = "Beta before the crash", ylab = "Return during the crash")
  abline(lm(crisis_ret ~ beta, data = d), lwd = 2)
}
dev.off()
par(mfrow = c(1, 1))


round(cor(covid[, c("vol", "mean_ret", "beta", "down_beta", "avg_cor")]), 2)



# regression models

# 4 models:
#   m1 : beta only
#   m2 : beta + down_beta + vol + avg_cor (behaviour)
#   m3 : sector only (official label)
#   m4 : sector + beta
# R-squared = share of the differences between stocks the model explains (0 = nothing, 1 = everything).
# AIC: lower = better model.
# ---------------------------------------------------------------------
covid <- all_feat[all_feat$event == "COVID 2020", ]

m1 <- lm(crisis_ret ~ beta, data = covid)
summary(m1)                      

m2 <- lm(crisis_ret ~ beta + down_beta + vol + avg_cor, data = covid)
summary(m2)

m3 <- lm(crisis_ret ~ sector, data = covid)      
summary(m3)

m4 <- lm(crisis_ret ~ sector + beta, data = covid)
summary(m4)

# Model diagnostics
par(mfrow = c(2, 2))
plot(m2)
par(mfrow = c(1, 1))




#repeat for all three events and compare

model_table <- data.frame()

for (e in events$event) {
  d  <- all_feat[all_feat$event == e, ]
  ms <- list(lm(crisis_ret ~ beta, data = d),
             lm(crisis_ret ~ beta + down_beta + vol + avg_cor, data = d),
             lm(crisis_ret ~ sector, data = d),
             lm(crisis_ret ~ sector + beta, data = d))
  model_table <- rbind(model_table, data.frame(
    event  = e,
    model  = c("beta only", "beta+downbeta+vol+avgcor", "sector only", "sector + beta"),
    adj_r2 = sapply(ms, function(m) summary(m)$adj.r.squared),
    AIC    = sapply(ms, AIC)))
}
model_table$adj_r2 <- round(model_table$adj_r2, 3)
model_table$AIC    <- round(model_table$AIC, 1)
View(model_table)
write.csv(model_table, "outputs/tables/regression_model_comparison.csv", row.names = FALSE)

p <- ggplot(model_table, aes(x = model, y = adj_r2, fill = model)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = adj_r2), vjust = -0.3, size = 3) +
  facet_wrap(~ event) +
  labs(title = "How much of the crash losses can we explain?",
       subtitle = "Behaviour measured BEFORE the crash vs the official sector label",
       x = "", y = "Adjusted R-squared") +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))
p
ggsave("outputs/figures/regression_model_comparison.png", p, width = 11, height = 5)



# Train the models on the 2008 crash only, then use predict() to forecast how every stock does in COVID 2020, using the stocks' COVID-era features. Compare with what really happened.
# Spearman correlation (1 = ranks all stocks perfectly, 0 = no skill).

gfc <- all_feat[all_feat$event == "GFC 2008", ]

m_behaviour <- lm(crisis_ret ~ beta + down_beta, data = gfc)    
m_sector    <- lm(crisis_ret ~ sector,           data = gfc)  

pred_behaviour <- predict(m_behaviour, newdata = covid)         
pred_sector    <- predict(m_sector,    newdata = covid)

cor(pred_behaviour, covid$crisis_ret, method = "spearman")      
cor(pred_sector,    covid$crisis_ret, method = "spearman")    



cat("File 5 finished.\n")
