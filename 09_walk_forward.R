

if (!exists("universe")) source("01_setup.R")
source("helpers.R")



stock_ret  <- as.matrix(read.csv("data/processed/stock_returns.csv",  row.names = 1))
market_ret <- read.csv("data/processed/market_returns.csv", row.names = 1)[, 1]
names(market_ret) <- rownames(stock_ret)
stock_ret  <- stock_ret[, universe$ticker]
if (!all(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", rownames(stock_ret)))) stop("Fix the dates (see File 4)")

set.seed(2026)
n_wf <- 300 # portfolios per strategy per year 
K    <- k_default



# one year by hand (2020), 
Y <- 2020
ev <- data.frame(event       = paste("WF", Y),
                 train_start = paste0(Y - 3, "-01-01"),   
                 train_end   = paste0(Y - 1, "-12-31"),   
                 test_start  = paste0(Y, "-01-01"),
                 test_end    = paste0(Y, "-12-31"),
                 stringsAsFactors = FALSE)
ev

ed <- get_event_data(stock_ret, market_ret, ev)
dim(ed$train)                 
dim(ed$test)              

s <- run_sims(ed, "corr_hc", K, n_wf)
aggregate(maxdd ~ strategy, data = s, FUN = mean) 
max_dd(exp(ed$mkt_test) - 1)          


# (2008 to 2024, both clustering methods)
# For every year: build the event, simulate, keep the average drawdown of
# each strategy and the market's drawdown (to know if it was a bad year).
wf <- data.frame()

for (Y in 2008:2024) {
  
  ev <- data.frame(event       = paste("WF", Y),
                   train_start = paste0(Y - 3, "-01-01"),
                   train_end   = paste0(Y - 1, "-12-31"),
                   test_start  = paste0(Y, "-01-01"),
                   test_end    = paste0(Y, "-12-31"),
                   stringsAsFactors = FALSE)
  
  ed <- get_event_data(stock_ret, market_ret, ev)
  
  
  if (length(ed$stocks) < 30 || nrow(ed$test) < 100) {
    cat("Skipping", Y, "\n")
    next
  }
  cat("Walk-forward year", Y, "with", length(ed$stocks), "stocks\n")
  
  mkt_dd <- max_dd(exp(ed$mkt_test) - 1)
  
  for (method in c("corr_hc", "feat_km")) {
    s <- run_sims(ed, method, K, n_wf)
    avg <- aggregate(cbind(maxdd, avg_cor) ~ strategy, data = s, FUN = mean)
    avg$year   <- Y
    avg$method <- ifelse(method == "corr_hc", "Correlation clusters", "Feature clusters")
    avg$mkt_dd <- mkt_dd
    wf <- rbind(wf, avg)
  }
}

dim(wf)
head(wf)
write.csv(wf, "outputs/tables/walk_forward_results.csv", row.names = FALSE)



# one row per yar method :  cluster minus sector
# reshape(): turns the 3 strategy rows of each year into 3 columns.
# diff < 0 means the cluster portfolios had a SMALLER drawdown that year.
wide <- reshape(wf[, c("year", "method", "strategy", "maxdd", "mkt_dd")],
                idvar = c("year", "method", "mkt_dd"), timevar = "strategy", direction = "wide")
names(wide) <- sub("maxdd.", "", names(wide))        # columns: cluster, random, sector
wide$diff_pp <- (wide$cluster - wide$sector) * 100   # percentage points
wide <- wide[order(wide$method, wide$year), ]
View(wide)

# A "bad year" = the market itself fell more than 10% from a peak
wide$bad_year <- wide$mkt_dd > 0.10
table(wide$bad_year, wide$method)



verdict <- data.frame()
for (m in unique(wide$method)) {
  w <- wide[wide$method == m, ]
  verdict <- rbind(verdict, data.frame(
    method               = m,
    years                = nrow(w),
    years_cluster_better = sum(w$diff_pp < 0),                      
    mean_diff_pp         = round(mean(w$diff_pp), 3),
    mean_diff_bad_years  = round(mean(w$diff_pp[w$bad_year]), 3),
    mean_diff_calm_years = round(mean(w$diff_pp[!w$bad_year]), 3),
    sign_test_p          = round(binom.test(sum(w$diff_pp < 0), nrow(w), p = 0.5)$p.value, 3)))
}
View(verdict)
write.csv(verdict, "outputs/tables/walk_forward_verdict.csv", row.names = FALSE)




strategy_colours <- c(sector = "orange", cluster = "darkgreen", random = "purple")

p1 <- ggplot(wf, aes(x = year, y = maxdd * 100, colour = strategy)) +
  geom_line(linewidth = 0.9) + geom_point() +
  facet_wrap(~ method, ncol = 1) +
  scale_colour_manual(values = strategy_colours) +
  labs(title = "Walk-forward: average maximum drawdown in the year AFTER clustering",
       x = "Test year", y = "Average max drawdown (%)", colour = "")
p1
ggsave("outputs/figures/walk_forward_drawdown.png", p1, width = 10, height = 7)

p2 <- ggplot(wide, aes(x = year, y = diff_pp, fill = diff_pp < 0)) +
  geom_col(show.legend = FALSE) +
  geom_hline(yintercept = 0) +
  facet_wrap(~ method, ncol = 1) +
  scale_fill_manual(values = c("TRUE" = "darkgreen", "FALSE" = "orange")) +
  labs(title = "Cluster minus sector: average max drawdown, year by year",
       subtitle = "Green (below zero) = clusters protected better that year",
       x = "Test year", y = "Difference (percentage points)")
p2
ggsave("outputs/figures/walk_forward_difference.png", p2, width = 10, height = 7)

cat("File 9 finished. The coding part of the project is complete!\n")
