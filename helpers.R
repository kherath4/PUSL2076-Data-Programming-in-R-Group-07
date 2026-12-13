# slice_rows : keep only the rows (days) between two dates.
# M = a matrix whose row names are dates "YYYY-MM-DD"
slice_rows <- function(M, start, end) {
  M[rownames(M) >= start & rownames(M) <= end, , drop = FALSE]
}

# get_event_data : bundles everything for ONE crisis event:
#   $train / $test         = returns in the calm window / crash window
#   $mkt_train / $mkt_test = market returns in the same windows
#   $stocks                = tickers that have complete data in BOTH windows
# lookback_years shortens the training window (used for tuning later)
get_event_data <- function(stock_ret, market_ret, ev, lookback_years = NULL) {
  
  train_start <- ev$train_start
  if (!is.null(lookback_years)) {
    train_start <- as.character(as.Date(ev$train_end) - round(365.25 * lookback_years))
  }
  
  train <- slice_rows(stock_ret, train_start,    ev$train_end)
  test  <- slice_rows(stock_ret, ev$test_start,  ev$test_end)
  
  # keep only stocks with NO missing values in either window
  ok <- colSums(is.na(train)) == 0 & colSums(is.na(test)) == 0
  train <- train[, ok, drop = FALSE]
  test  <- test[,  ok, drop = FALSE]
  
  list(event     = ev$event,
       train     = train,
       test      = test,
       mkt_train = market_ret[rownames(train)],
       mkt_test  = market_ret[rownames(test)],
       stocks    = colnames(train))
}

# make_features : describes every stock by a few numbers, using TRAINING data only
# vol  = annualised volatility (how bumpy)
# mean_ret = annualised average return
# beta  = sensitivity to the market (slope of lm(stock ~ market))
# down_beta = beta on days the market FELL (how it behaves in bad times)
# avg_cor = average correlation with the other stocks
make_features <- function(train, mkt_train) {
  
  n    <- ncol(train)
  down <- mkt_train < 0                 
  beta <- numeric(n)                    
  down_beta <- numeric(n)
  
  for (j in 1:n) {
    beta[j]      <- as.numeric(coef(lm(train[, j] ~ mkt_train))[2])
    down_beta[j] <- as.numeric(coef(lm(train[down, j] ~ mkt_train[down]))[2])
  }
  
  C <- cor(train)
  data.frame(ticker    = colnames(train),
             vol       = as.numeric(apply(train, 2, sd) * sqrt(trading_days)),
             mean_ret  = as.numeric(colMeans(train) * trading_days),
             beta      = beta,
             down_beta = down_beta,
             avg_cor   = (colSums(C) - 1) / (n - 1),  
             stringsAsFactors = FALSE)
}




# corr_dist : turns correlations into DISTANCES between stocks
# d = sqrt( 2 * (1 - correlation) )
# correlation 1 -> distance 0  (identical movers are "at the same spot")
# correlation 0 -> distance 1.41
# correlation -1 -> distance 2
corr_dist <- function(M) {
  C  <- cor(M)
  D2 <- 2 * (1 - C)
  D2[D2 < 0] <- 0           
  as.dist(sqrt(D2))         
}


feature_vars <- c("vol", "beta", "down_beta", "mean_ret", "avg_cor")

# get_clusters : function that clusters the stocks of an event
#  method  = "corr_hc"  hierarchical clustering on correlation distance
#           = "feat_km"  k-means on the scaled behaviour features
#  k  = number of clusters wanted
# linkage = how hclust measures distance between groups ("average", "complete", "ward.D2")
#  vars    = which features kmeans uses
# returns a NAMED vector: names = tickers, values = cluster number 1..k
get_clusters <- function(ed, method, k, linkage = "average", vars = feature_vars, nstart = 50) {
  
  if (method == "corr_hc") {
    hc <- hclust(corr_dist(ed$train), method = linkage)
    cl <- cutree(hc, k)
    names(cl) <- colnames(ed$train)
    
  } else {
    feat <- make_features(ed$train, ed$mkt_train)
    X <- scale(feat[, vars])                      
    km <- kmeans(X, centers = k, nstart = nstart, iter.max = 100)
    cl <- km$cluster
    names(cl) <- feat$ticker
  }
  return(cl)
}


# dd_path : the DRAWDOWN on every day = how far below its previous peak the portfolio is (0 = at a new high, 0.3 = 30% below the peak).
# r = vector of daily simple returns of the portfolio
dd_path <- function(r) {
  value <- cumprod(1 + r)   # growth of 1 dollar invested
  peak  <- cummax(c(1, value))[-1] # highest value so far (starting from the initial 1)
  1 - value / peak
}

# max_dd : the WORST drawdown = largest peak-to-trough loss (0.35 = lost 35%)
max_dd <- function(r) max(dd_path(r))

# port_metrics : risk numbers of an EQUAL-WEIGHT portfolio during the crash window
# test_s  = matrix of SIMPLE daily returns (crash window), one column per stock
# tickers = which stocks are in the portfolio
port_metrics <- function(test_s, tickers) {
  X <- test_s[, tickers, drop = FALSE]
  r <- rowMeans(X)                        
  C <- cor(X)
  c(maxdd     = max_dd(r),    # worst peak-to-trough loss
    vol       = sd(r) * sqrt(trading_days),    # annualised volatility
    avg_cor   = mean(C[upper.tri(C)]),   # how much holdings fall together
    total_ret = prod(1 + r) - 1) # total return over the crash window
}

# draw_portfolio : picks the stocks of ONE random portfolio
# strategy "group"  : one random stock from EVERY group (sector or cluster)
# strategy "random" : n_hold stocks completely at random
# groups = named vector (names = tickers, values = group id)
draw_portfolio <- function(strategy, groups, stocks, n_hold = NULL) {
  if (strategy == "random") {
    return(sample(stocks, n_hold))
  }
  picks <- c()
  for (g in unique(groups)) {
    members <- names(groups)[groups == g]       
    picks <- c(picks, sample(members, 1))          
  }
  return(picks)
}

# run_sims : the Monte Carlo experiment for 1 event
# builds n_sim random portfolios of each type and records their risk numbers
# returns a table: strategy, maxdd, vol, avg_cor, total_ret  (one row per portfolio)
run_sims <- function(ed, method, k = k_default, n_sim = 1000, linkage = "average",
                     vars = feature_vars, include_sector = TRUE) {
  
  cl  <- get_clusters(ed, method, k, linkage, vars)     
  sec <- universe$sector[match(ed$stocks, universe$ticker)]
  names(sec) <- ed$stocks                                    
  test_s <- exp(ed$test) - 1                                 
  n_hold <- length(unique(cl))                          
  
  out_cluster <- matrix(NA, nrow = n_sim, ncol = 4)         
  out_random  <- matrix(NA, nrow = n_sim, ncol = 4)
  out_sector  <- matrix(NA, nrow = n_sim, ncol = 4)
  
  for (s in 1:n_sim) {
    out_cluster[s, ] <- port_metrics(test_s, draw_portfolio("group",  cl,  ed$stocks))
    out_random[s, ]  <- port_metrics(test_s, draw_portfolio("random", NULL, ed$stocks, n_hold))
    if (include_sector) {
      out_sector[s, ] <- port_metrics(test_s, draw_portfolio("group", sec, ed$stocks))
    }
  }
  
  nm <- c("maxdd", "vol", "avg_cor", "total_ret")
  res <- rbind(data.frame(strategy = "cluster", setNames(as.data.frame(out_cluster), nm)),
               data.frame(strategy = "random",  setNames(as.data.frame(out_random),  nm)))
  if (include_sector) {
    res <- rbind(res, data.frame(strategy = "sector", setNames(as.data.frame(out_sector), nm)))
  }
  return(res)
}
