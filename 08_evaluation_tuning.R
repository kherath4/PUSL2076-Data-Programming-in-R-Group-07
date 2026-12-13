

if (!exists("universe")) source("01_setup.R")
source("helpers.R")


stock_ret  <- as.matrix(read.csv("data/processed/stock_returns.csv",  row.names = 1))
market_ret <- read.csv("data/processed/market_returns.csv", row.names = 1)[, 1]
names(market_ret) <- rownames(stock_ret)
stock_ret  <- stock_ret[, universe$ticker]
if (!all(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", rownames(stock_ret)))) stop("Fix the dates (see File 4)")

sims <- read.csv("data/processed/simulations.csv", stringsAsFactors = FALSE)
dim(sims)
table(sims$event, sims$strategy)# 1000 portfolios per cell for each method
set.seed(2026)



# statistics -  is "cluster beats sector" real or just luck?


compare_groups <- function(d, a, b, metric, B = 2000) {
  x <- d[d$strategy == a, metric]
  y <- d[d$strategy == b, metric]
  
  boot <- numeric(B)
  for (i in 1:B) {
    boot[i] <- mean(sample(x, replace = TRUE)) - mean(sample(y, replace = TRUE))
  }
  
  data.frame(a = a, b = b, metric = metric,
             mean_a = mean(x), mean_b = mean(y), mean_diff = mean(x) - mean(y),
             ci_low  = unname(quantile(boot, 0.025)),
             ci_high = unname(quantile(boot, 0.975)),
             wilcox_p = wilcox.test(x, y)$p.value,
             prob_a_better = mean(outer(x, y, "<")) + 0.5 * mean(outer(x, y, "==")))
}

# Try it on COVID, correlation clusters, max drawdown
d <- sims[sims$event == "COVID 2020" & sims$method == "Correlation clusters", ]
compare_groups(d, "cluster", "sector", "maxdd")
compare_groups(d, "cluster", "random", "maxdd")



# run all comparisons  (3 events x 2 methods x 3 metrics x 3 pairs)

stats_table <- data.frame()

for (e in events$event) {
  for (m in unique(sims$method)) {
    d <- sims[sims$event == e & sims$method == m, ]
    for (metric in c("maxdd", "vol", "avg_cor")) {
      res <- rbind(compare_groups(d, "cluster", "sector", metric),
                   compare_groups(d, "cluster", "random", metric),
                   compare_groups(d, "sector",  "random", metric))
      res$event  <- e
      res$method <- m
      stats_table <- rbind(stats_table, res)
    }
  }
}
rownames(stats_table) <- NULL
stats_table[, c("mean_a", "mean_b", "mean_diff", "ci_low", "ci_high", "prob_a_better")] <-
  round(stats_table[, c("mean_a", "mean_b", "mean_diff", "ci_low", "ci_high", "prob_a_better")], 4)

key <- stats_table[stats_table$metric == "maxdd", ]
View(key)
write.csv(stats_table, "outputs/tables/stats_comparisons.csv", row.names = FALSE)


# Forest plot: cluster minus sector, max drawdown, with 95% interval
f <- key[key$a == "cluster" & key$b == "sector", ]
f$label <- paste(f$event, "|", f$method)

p1 <- ggplot(f, aes(x = mean_diff * 100, y = label)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_pointrange(aes(xmin = ci_low * 100, xmax = ci_high * 100)) +
  labs(title = "Cluster portfolios minus sector portfolios: maximum drawdown",
       subtitle = "Left of zero = clusters lose LESS in the crash. Bars = 95% bootstrap interval",
       x = "Difference in maximum drawdown (percentage points)", y = "")
p1
ggsave("outputs/figures/stats_forest_cluster_vs_sector.png", p1, width = 10, height = 5)



# tuning

# k         number of clusters (= number of holdings): 5, 8, 11, 15
# lookback  how many years of pre-crash data we use to cluster: 1, 2, 3, 5
# linkage   how hclust joins groups: average / complete / ward.D2
# features  which features kmeans uses: all five, or only the risk ones

feature_sets <- list(full = feature_vars,
                     risk = c("vol", "beta", "down_beta"))

grid <- rbind(
  expand.grid(method = "corr_hc", linkage = c("average", "complete", "ward.D2"), varset = "full",
              k = c(5, 8, 11, 15), lookback = c(1, 2, 3, 5), stringsAsFactors = FALSE),
  expand.grid(method = "feat_km", linkage = "average", varset = c("full", "risk"),
              k = c(5, 8, 11, 15), lookback = c(1, 2, 3, 5), stringsAsFactors = FALSE))
nrow(grid)                            
head(grid)

n_tune <- 200    



# For each setting we measure the GAIN OVER RANDOM:
# gain = (average max drawdown of random portfolios of the same size) - (average max drawdown of cluster portfolios), in percentage points
# gain > 0 : the clusters did better than picking blindly.
# compare with RANDOM (same number of holdings) because k = 5 or 15
# holdings cannot be compared fairly with the 11-holding sector portfolio.
tune <- data.frame()

for (g in 1:nrow(grid)) {
  p <- grid[g, ]
  if (g %% 10 == 0) cat("setting", g, "of", nrow(grid), "\n")      
  
  for (i in 1:nrow(events)) {
    ed <- get_event_data(stock_ret, market_ret, events[i, ], lookback_years = p$lookback)
    s  <- run_sims(ed, p$method, k = p$k, n_sim = n_tune, linkage = p$linkage,
                   vars = feature_sets[[p$varset]], include_sector = FALSE)
    
    tune <- rbind(tune, data.frame(
      setting = g, event = events$event[i], method = p$method, linkage = p$linkage,
      varset = p$varset, k = p$k, lookback = p$lookback,
      dd_cluster = mean(s$maxdd[s$strategy == "cluster"]),
      dd_random  = mean(s$maxdd[s$strategy == "random"])))
  }
}

tune$gain <- (tune$dd_random - tune$dd_cluster) * 100       
write.csv(tune, "outputs/tables/tuning_results.csv", row.names = FALSE)
head(tune)




#picking best setting using only the validation events (2008 and 2020; 2022 is not looked at)

val_rows <- tune[tune$event %in% c("GFC 2008", "COVID 2020"), ]

val <- aggregate(gain ~ setting + method + linkage + varset + k + lookback,
                 data = val_rows, FUN = mean)
val <- val[order(val$gain, decreasing = TRUE), ]
names(val)[names(val) == "gain"] <- "validation_gain"
head(val, 10)                             
View(val)

best <- val[1, ]
best                                    

# heatmap: which (k, lookback) combinations work, by method?
heat <- aggregate(validation_gain ~ method + k + lookback, data = val, FUN = mean)
p2 <- ggplot(heat, aes(x = factor(k), y = factor(lookback), fill = validation_gain)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = round(validation_gain, 1)), size = 3) +
  facet_wrap(~ method) +
  scale_fill_gradient2(low = "red", mid = "white", high = "darkgreen", midpoint = 0,
                       name = "Gain over\nrandom (pp)") +
  labs(title = "Tuning: how much better than random picks? (2008 and 2020 only)",
       subtitle = "Green = clusters beat random. Averaged over linkage / feature options.",
       x = "k (number of clusters = holdings)", y = "Years of training data")
p2
ggsave("outputs/figures/tuning_heatmap.png", p2, width = 11, height = 4.5)

# reference: how much did sector portfolios beat random (default simulation)?
ref <- sims[sims$method == "Correlation clusters", ]
for (e in events$event) {
  dd_s <- mean(ref$maxdd[ref$event == e & ref$strategy == "sector"])
  dd_r <- mean(ref$maxdd[ref$event == e & ref$strategy == "random"])
  cat(e, ": sector gain over random =", round((dd_r - dd_s) * 100, 2), "pp\n")
}



#held out test (2022)

ev22 <- events[events$event == "Bear 2022", ]

evaluate_setting <- function(label, method, k, lookback, linkage, varset) {
  ed <- get_event_data(stock_ret, market_ret, ev22, lookback_years = lookback)
  s  <- run_sims(ed, method, k = k, n_sim = n_sim, linkage = linkage,
                 vars = feature_sets[[varset]], include_sector = TRUE)
  out <- rbind(compare_groups(s, "cluster", "sector", "maxdd"),
               compare_groups(s, "cluster", "random", "maxdd"))
  out$setting <- label
  return(out)
}

held_out <- rbind(
  evaluate_setting("default: hierarchical, k=11, 5y",  "corr_hc", 11, 5, "average", "full"),
  evaluate_setting("default: k-means, k=11, 5y",       "feat_km", 11, 5, "average", "full"),
  evaluate_setting(paste0("TUNED: ", best$method, ", k=", best$k, ", ", best$lookback, "y, ",
                          best$linkage, ", ", best$varset),
                   best$method, best$k, best$lookback, best$linkage, best$varset))

held_out[, c("mean_a", "mean_b", "mean_diff", "ci_low", "ci_high", "prob_a_better")] <-
  round(held_out[, c("mean_a", "mean_b", "mean_diff", "ci_low", "ci_high", "prob_a_better")], 4)
View(held_out)
write.csv(held_out, "outputs/tables/heldout_2022_results.csv", row.names = FALSE)



cat("File 8 finished.\n")
