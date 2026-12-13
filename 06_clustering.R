

if (!exists("universe")) source("01_setup.R")
source("helpers.R")


#pick one event to explore( COVID 2020)
stock_ret  <- as.matrix(read.csv("data/processed/stock_returns.csv",  row.names = 1))
market_ret <- read.csv("data/processed/market_returns.csv", row.names = 1)[, 1]
names(market_ret) <- rownames(stock_ret)
stock_ret  <- stock_ret[, universe$ticker]
if (!all(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", rownames(stock_ret)))) stop("Fix the dates (see File 4)")

set.seed(2026)                      
ed  <- get_event_data(stock_ret, market_ret, events[2, ])
sec <- universe$sector[match(ed$stocks, universe$ticker)] 
K   <- k_default                
dim(ed$train)



#hierarchical clustering on correlation distance
D <- corr_dist(ed$train)        #(see helpers.R)
round(as.matrix(D)[1:4, 1:4], 2)     

hc <- hclust(D, method = "average")  # "average" = group distance is the average pair distance
hc

# Dendrogram: stocks that join low on the tree are very similar.
sec_short <- substr(sec, 1, 4)                          
plot(hc, labels = paste0(hc$labels, "-", sec_short), cex = 0.6, xlab = "", sub = "",
     main = "COVID 2020: stocks clustered on correlation (calm period 2015-2019)")
rect.hclust(hc, k = K, border = "red")                 

cl_hc <- cutree(hc, k = K)          
cl_hc[1:12]
table(cl_hc)                        

# table : clusters (rows) vs official sectors (columns).

table(cluster = cl_hc, sector = sec)


for (c in 1:K) {
  cat("Cluster", c, ":", names(cl_hc)[cl_hc == c], "\n")
}



# heatmap ordered by cluster instead of by sector
draw_cluster_heatmap <- function(M, hc, cl, plot_title) {
  ord <- hc$order
  C   <- cor(M)[ord, ord]
  n   <- ncol(C)
  corrplot(C, method = "color",
           col = colorRampPalette(c("navy", "white", "yellow", "red", "darkred"))(200),
           order = "original", tl.cex = 0.45, tl.col = "black",
           title = plot_title, mar = c(0, 0, 2, 0))
  sizes <- rle(as.numeric(cl[ord]))$lengths          
  ends  <- cumsum(sizes)
  starts <- ends - sizes + 1
  for (s in 1:length(sizes)) {
    rect(starts[s] - 0.5, n - ends[s] + 0.5, ends[s] + 0.5, n - starts[s] + 1.5,
         border = "black", lwd = 1.5)
  }
}
draw_cluster_heatmap(ed$train, hc, cl_hc, "COVID 2020 - stocks ordered by CLUSTER (calm period)")

png("outputs/figures/cluster_heatmap_COVID_2020.png", width = 1100, height = 1100, res = 130)
draw_cluster_heatmap(ed$train, hc, cl_hc, "COVID 2020 - stocks ordered by CLUSTER (calm period)")
dev.off()



#K -means behaviour features

feat <- make_features(ed$train, ed$mkt_train)
head(feat)

X <- scale(feat[, feature_vars])          
rownames(X) <- feat$ticker
round(colMeans(X), 3)                     
round(apply(X, 2, sd), 3)               

km <- kmeans(X, centers = K, nstart = 50) 
cl_km <- km$cluster
table(cl_km)
table(cluster = cl_km, sector = sec)      


profile <- aggregate(feat[, feature_vars], by = list(cluster = cl_km), FUN = mean)
profile$n_stocks <- as.numeric(table(cl_km))
round(profile, 2)
View(profile)



pc <- prcomp(X)
plot(pc$x[, 1], pc$x[, 2], col = rainbow(K)[cl_km], pch = 16, cex = 1.3,
     xlab = "PC1", ylab = "PC2", main = "k-means clusters (features squashed to 2D)")
text(pc$x[, 1], pc$x[, 2], labels = feat$ticker, cex = 0.55, pos = 3)



# (elbow + silhouette)

k_values <- 2:20
wss <- c(); sil_hc <- c(); sil_km <- c()
DX  <- dist(X)                              

for (i in 1:length(k_values)) {
  k <- k_values[i]
  wss[i]    <- kmeans(X, centers = k, nstart = 25)$tot.withinss
  sil_hc[i] <- mean(silhouette(cutree(hc, k), D)[, 3])
  sil_km[i] <- mean(silhouette(kmeans(X, centers = k, nstart = 25)$cluster, DX)[, 3])
}

par(mfrow = c(1, 2))
plot(k_values, wss, type = "b", pch = 16, xlab = "Number of clusters k",
     ylab = "Total within-cluster SS", main = "Elbow plot (k-means)")
abline(v = K, lty = 2)
plot(k_values, sil_hc, type = "b", pch = 16, col = "blue", ylim = range(c(sil_hc, sil_km)),
     xlab = "Number of clusters k", ylab = "Average silhouette width", main = "Silhouette")
lines(k_values, sil_km, type = "b", pch = 16, col = "red")
abline(v = K, lty = 2)
legend("topright", legend = c("hierarchical (correlation)", "k-means (features)"),
       col = c("blue", "red"), pch = 16, cex = 0.8)
par(mfrow = c(1, 1))

k_values[which.max(sil_hc)]                             
k_values[which.max(sil_km)]                             




# (adjusted Rand index)
# ARI compares two ways of grouping the same items:
#   1 = identical groupings,   ~0 = unrelated (what chance gives)
# If clusters ~ sectors (ARI near 1), there is little to find. If ARI is low, the data disagrees with the official labels.

sec_int <- as.integer(factor(sec))                      

adjustedRandIndex(cl_hc, sec_int)                     
adjustedRandIndex(cl_km, sec_int)                 
adjustedRandIndex(cl_hc, cl_km)                     

# Silhouette of the SECTOR labels themselves (measured on the same distances):
mean(silhouette(sec_int, D)[, 3])                   
mean(silhouette(cl_hc,   D)[, 3])               




#(stability)

n <- length(ed$stocks)
stab_hc <- c()
for (r in 1:100) {
  idx <- sample(1:n, size = round(0.8 * n))           
  cl_sub <- cutree(hclust(corr_dist(ed$train[, idx]), "average"), K)
  stab_hc[r] <- adjustedRandIndex(cl_sub, cl_hc[idx])
}
summary(stab_hc)
boxplot(stab_hc, main = "Stability of hierarchical clusters (100 resamples)",
        ylab = "ARI vs full-sample clusters")





#do train period clusters describe the clash?

D_crash <- corr_dist(ed$test)

mean(silhouette(cl_hc,   D_crash)[, 3]) # clusters in the crash
mean(silhouette(sec_int, D_crash)[, 3]) # sectors in the crash
# Higher = that grouping describes crash-time behaviour better.

# Average correlation inside groups during the crash
within_corr <- function(M, groups) {
  C <- cor(M)
  same <- outer(groups, groups, "==")
  mean(C[same & upper.tri(C)])
}
within_corr(ed$test, cl_hc)                             
within_corr(ed$test, sec_int)                         



#repeat everything for all three events
metrics <- data.frame()
assignments <- data.frame()
sel_table <- data.frame()

for (i in 1:nrow(events)) {
  
  ed  <- get_event_data(stock_ret, market_ret, events[i, ])
  sec <- universe$sector[match(ed$stocks, universe$ticker)]
  sec_int <- as.integer(factor(sec))
  name <- gsub(" ", "_", events$event[i])
  cat("\n=====", events$event[i], "=====\n")
  
  D     <- corr_dist(ed$train)
  hc    <- hclust(D, "average")
  cl_hc <- cutree(hc, K)
  cl_km <- get_clusters(ed, "feat_km", K)           
  D_crash <- corr_dist(ed$test)
  
  # choosing k (silhouette for hierarchical; k-means via helper)
  feat <- make_features(ed$train, ed$mkt_train)
  Xs   <- scale(feat[, feature_vars]); DXs <- dist(Xs)
  s_hc <- c(); s_km <- c()
  for (j in 1:length(k_values)) {
    s_hc[j] <- mean(silhouette(cutree(hc, k_values[j]), D)[, 3])
    s_km[j] <- mean(silhouette(kmeans(Xs, k_values[j], nstart = 25)$cluster, DXs)[, 3])
  }
  sel_table <- rbind(sel_table,
                     data.frame(event = events$event[i], k = k_values, method = "hierarchical", silhouette = s_hc),
                     data.frame(event = events$event[i], k = k_values, method = "k-means",      silhouette = s_km))
  
  # stability (hierarchical: 100 resamples, k-means: 30 resamples)
  nn <- length(ed$stocks); st_h <- c(); st_k <- c()
  for (r in 1:100) {
    idx <- sample(1:nn, round(0.8 * nn))
    st_h[r] <- adjustedRandIndex(cutree(hclust(corr_dist(ed$train[, idx]), "average"), K), cl_hc[idx])
  }
  for (r in 1:30) {
    idx <- sample(1:nn, round(0.8 * nn))
    f2  <- make_features(ed$train[, idx], ed$mkt_train)
    st_k[r] <- adjustedRandIndex(kmeans(scale(f2[, feature_vars]), K, nstart = 10)$cluster, cl_km[idx])
  }
  
  cl_crash <- cutree(hclust(D_crash, "average"), K)    # clusters found INSIDE the crash
  
  row <- data.frame(
    event = events$event[i], n_stocks = nn, k = K,
    ARI_hc_vs_sector = adjustedRandIndex(cl_hc, sec_int),
    ARI_km_vs_sector = adjustedRandIndex(cl_km, sec_int),
    ARI_hc_vs_km     = adjustedRandIndex(cl_hc, cl_km),
    best_k_hc = k_values[which.max(s_hc)], best_k_km = k_values[which.max(s_km)],
    sil_cluster_train = mean(silhouette(cl_hc,   D)[, 3]),
    sil_sector_train  = mean(silhouette(sec_int, D)[, 3]),
    sil_cluster_crash = mean(silhouette(cl_hc,   D_crash)[, 3]),
    sil_sector_crash  = mean(silhouette(sec_int, D_crash)[, 3]),
    within_corr_cluster_crash = within_corr(ed$test, cl_hc),
    within_corr_sector_crash  = within_corr(ed$test, sec_int),
    ARI_persist_cluster = adjustedRandIndex(cl_hc,   cl_crash),
    ARI_persist_sector  = adjustedRandIndex(sec_int, cl_crash),
    stability_hc = mean(st_h), stability_km = mean(st_k))
  metrics <- rbind(metrics, row)
  
  assignments <- rbind(assignments,
                       data.frame(event = events$event[i], ticker = ed$stocks, sector = sec,
                                  hc_cluster = as.integer(cl_hc), km_cluster = as.integer(cl_km),
                                  stringsAsFactors = FALSE))
  
  
  png(paste0("outputs/figures/dendrogram_", name, ".png"), width = 1800, height = 800, res = 120)
  plot(hc, labels = paste0(hc$labels, "-", substr(sec, 1, 4)),
       cex = 0.6, xlab = "", sub = "",
       main = paste(events$event[i], ": hierarchical clustering on correlation (training window)"))
  rect.hclust(hc, k = K, border = "red")
  dev.off()
  
  tab <- as.data.frame(table(cluster = cl_hc, sector = factor(sec, levels = sector_names)))
  p <- ggplot(tab, aes(x = sector, y = factor(cluster), fill = Freq)) +
    geom_tile(colour = "white") +
    geom_text(aes(label = ifelse(Freq > 0, Freq, ""))) +
    scale_fill_gradient(low = "white", high = "darkgreen", guide = "none") +
    labs(title = paste(events$event[i], ": behaviour clusters vs official sectors"),
         subtitle = paste("Adjusted Rand index =", round(adjustedRandIndex(cl_hc, sec_int), 2),
                          "(1 = identical, 0 = unrelated)"),
         x = "Official sector", y = "Correlation cluster") +
    theme(axis.text.x = element_text(angle = 40, hjust = 1))
  print(p)
  ggsave(paste0("outputs/figures/cluster_vs_sector_", name, ".png"), p, width = 9, height = 6)
}

metrics[, -1] <- round(metrics[, -1], 3)
View(t(metrics))                                        # t() flips it so events are columns
write.csv(metrics,     "outputs/tables/clustering_metrics.csv",    row.names = FALSE)
write.csv(assignments, "outputs/tables/cluster_assignments.csv",   row.names = FALSE)
write.csv(sel_table,   "outputs/tables/choose_k_silhouette.csv",   row.names = FALSE)

# silhouette-vs-k chart 
p <- ggplot(sel_table, aes(x = k, y = silhouette, colour = method)) +
  geom_line() + geom_point() + geom_vline(xintercept = K, linetype = "dashed") +
  facet_wrap(~ event) +
  labs(title = "Choosing the number of clusters: average silhouette width",
       subtitle = "Dashed line = k = 11 (number of sectors)", x = "k", y = "Silhouette")
p
ggsave("outputs/figures/choose_k_silhouette.png", p, width = 11, height = 4.5)

# Do clusters or sectors fit the crash better?
fit_df <- data.frame(event = rep(metrics$event, 2),
                     grouping = rep(c("Clusters (learned before crash)", "Official sectors"), each = nrow(metrics)),
                     silhouette = c(metrics$sil_cluster_crash, metrics$sil_sector_crash))
p <- ggplot(fit_df, aes(x = event, y = silhouette, fill = grouping)) +
  geom_col(position = "dodge") +
  labs(title = "Which grouping describes behaviour DURING the crash better?",
       subtitle = "Silhouette on crash-window correlation distances (higher = better)",
       x = "", y = "Average silhouette", fill = "")
p
ggsave("outputs/figures/grouping_fit_in_crash.png", p, width = 9, height = 5)

cat("File 6 finished.\n")
