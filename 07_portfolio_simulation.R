

if (!exists("universe")) source("01_setup.R")
source("helpers.R") # re-run this line after replacing helpers



stock_ret  <- as.matrix(read.csv("data/processed/stock_returns.csv",  row.names = 1))
market_ret <- read.csv("data/processed/market_returns.csv", row.names = 1)[, 1]
names(market_ret) <- rownames(stock_ret)
stock_ret  <- stock_ret[, universe$ticker]
if (!all(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", rownames(stock_ret)))) stop("Fix the dates (see File 4)")

set.seed(2026)                 
ed <- get_event_data(stock_ret, market_ret, events[2, ]) # COVID 2020 to start
K  <- k_default



#one portfolio by hand
first_of_each <- universe$ticker[seq(1, 66, by = 6)]  
first_of_each

test_s <- exp(ed$test) - 1                  

r <- rowMeans(test_s[, first_of_each])      
head(r)                                     

value <- cumprod(1 + r)               
plot(as.Date(names(r)), value, type = "l", lwd = 2, col = "darkblue",
     main = "One sector portfolio during COVID 2020", xlab = "", ylab = "Value of $1")

dd <- dd_path(r)                        
plot(as.Date(names(r)), -dd * 100, type = "l", lwd = 2, col = "red",
     main = "Drawdown of the same portfolio", xlab = "", ylab = "Drawdown (%)")

max_dd(r)                                   
port_metrics(test_s, first_of_each)     
# maxdd = worst loss | vol = bumpiness | avg_cor = do holdings fall together? | total_ret




sec <- universe$sector[match(ed$stocks, universe$ticker)]
names(sec) <- ed$stocks                 

draw_portfolio("group", sec, ed$stocks)   
draw_portfolio("group", sec, ed$stocks)   
max_dd(rowMeans(test_s[, draw_portfolio("group", sec, ed$stocks)]))
max_dd(rowMeans(test_s[, draw_portfolio("group", sec, ed$stocks)]))
max_dd(rowMeans(test_s[, draw_portfolio("group", sec, ed$stocks)]))




# cluster portfolio (clusters learned before the crash)
cl <- get_clusters(ed, "corr_hc", K)  # function from helpers
table(cl)
cl_portfolio <- draw_portfolio("group", cl, ed$stocks)
cl_portfolio                              
sec[cl_portfolio]                       



#mote carlo 

n_loops <- 1000
dd_sector <- numeric(n_loops)               
dd_cluster <- numeric(n_loops)
dd_random  <- numeric(n_loops)

for (s in 1:n_loops) {
  dd_sector[s]  <- max_dd(rowMeans(test_s[, draw_portfolio("group", sec, ed$stocks)]))
  dd_cluster[s] <- max_dd(rowMeans(test_s[, draw_portfolio("group", cl,  ed$stocks)]))
  dd_random[s]  <- max_dd(rowMeans(test_s[, draw_portfolio("random", NULL, ed$stocks, 11)]))
}

summary(dd_sector)
summary(dd_cluster)
summary(dd_random)


boxplot(dd_sector, dd_cluster, dd_random, names = c("sector", "cluster", "random"),
        col = c("orange", "darkgreen", "grey"),
        main = "COVID 2020: max drawdown of 1,000 portfolios each (lower = better)",
        ylab = "Maximum drawdown")

mean(dd_cluster) - mean(dd_sector) # negative = clusters protect better

mean(sample(dd_cluster, 10000, replace = TRUE) < sample(dd_sector, 10000, replace = TRUE))



all_sims <- data.frame()

for (i in 1:nrow(events)) {
  ed <- get_event_data(stock_ret, market_ret, events[i, ])
  for (method in c("corr_hc", "feat_km")) {
    cat("Running", events$event[i], "/", method, "...\n")
    s <- run_sims(ed, method, k = K, n_sim = n_sim)     # n_sim = 1000 (from File 1)
    s$event  <- events$event[i]
    s$method <- ifelse(method == "corr_hc", "Correlation clusters", "Feature clusters")
    all_sims <- rbind(all_sims, s)
  }
}

all_sims$strategy <- factor(all_sims$strategy, levels = c("sector", "cluster", "random"))
dim(all_sims)                                         
head(all_sims)
write.csv(all_sims, "data/processed/simulations.csv", row.names = FALSE) # File 8 uses this


# Summary table  (aggregate() = group-wise averages)
summary_table <- aggregate(cbind(maxdd, vol, avg_cor, total_ret) ~ event + method + strategy,
                           data = all_sims, FUN = mean)
summary_table[, 4:7] <- round(summary_table[, 4:7], 4)
View(summary_table)
write.csv(summary_table, "outputs/tables/simulation_summary.csv", row.names = FALSE)




strategy_colours <- c(sector = "orange", cluster = "darkgreen", random = "grey60")

# (a) distribution of max drawdown: further LEFT = more crash resistant
p1 <- ggplot(all_sims, aes(x = maxdd * 100, fill = strategy)) +
  geom_density(alpha = 0.5) +
  facet_grid(method ~ event, scales = "free") +
  scale_fill_manual(values = strategy_colours) +
  labs(title = "Maximum drawdown in the crash: 1,000 portfolios per strategy",
       subtitle = "Further LEFT = more crash-resistant", x = "Maximum drawdown (%)", y = "Density")
p1
ggsave("outputs/figures/sim_maxdd_density.png", p1, width = 12, height = 6)

# (b) how much do the holdings fall together in the crash?
p2 <- ggplot(all_sims, aes(x = strategy, y = avg_cor, fill = strategy)) +
  geom_boxplot(show.legend = FALSE) +
  facet_grid(method ~ event) +
  scale_fill_manual(values = strategy_colours) +
  labs(title = "Average pairwise correlation of the holdings DURING the crash",
       subtitle = "Lower = holdings fall less together = better diversification",
       x = "", y = "Average correlation")
p2
ggsave("outputs/figures/sim_avg_correlation.png", p2, width = 12, height = 6)

# (c) volatility
p3 <- ggplot(all_sims, aes(x = strategy, y = vol, fill = strategy)) +
  geom_violin(show.legend = FALSE) +
  facet_grid(method ~ event, scales = "free_y") +
  scale_fill_manual(values = strategy_colours) +
  labs(title = "Annualised portfolio volatility during the crash", x = "", y = "Volatility")
p3
ggsave("outputs/figures/sim_volatility.png", p3, width = 12, height = 6)

# (d) average drawdown curves through time 
curves <- data.frame()
for (i in 1:nrow(events)) {
  ed <- get_event_data(stock_ret, market_ret, events[i, ])
  cl <- get_clusters(ed, "corr_hc", K)
  sec <- universe$sector[match(ed$stocks, universe$ticker)]; names(sec) <- ed$stocks
  test_s <- exp(ed$test) - 1
  dates  <- as.Date(rownames(test_s))
  
  for (st in c("sector", "cluster", "random")) {
    mat <- matrix(NA, nrow = nrow(test_s), ncol = 200)  # 200 portfolios per strategy
    for (s in 1:200) {
      if (st == "sector")  tk <- draw_portfolio("group", sec, ed$stocks)
      if (st == "cluster") tk <- draw_portfolio("group", cl,  ed$stocks)
      if (st == "random")  tk <- draw_portfolio("random", NULL, ed$stocks, K)
      mat[, s] <- dd_path(rowMeans(test_s[, tk]))
    }
    curves <- rbind(curves, data.frame(event = events$event[i], strategy = st,
                                       date = dates, dd = rowMeans(mat)))   # average over the 200
  }
  curves <- rbind(curves, data.frame(event = events$event[i], strategy = "market (SPY)",
                                     date = dates, dd = dd_path(exp(ed$mkt_test) - 1)))
}

p4 <- ggplot(curves, aes(x = date, y = -dd * 100, colour = strategy)) +
  geom_line(linewidth = 0.8) +
  facet_wrap(~ event, scales = "free_x") +
  scale_colour_manual(values = c(strategy_colours, "market (SPY)" = "black")) +
  labs(title = "Average drawdown through the crash (200 portfolios per strategy)",
       subtitle = "Higher line = smaller loss", x = "", y = "Drawdown (%)", colour = "")
p4
ggsave("outputs/figures/sim_drawdown_curves.png", p4, width = 13, height = 4.5)

cat("File 7 finished.\n")
