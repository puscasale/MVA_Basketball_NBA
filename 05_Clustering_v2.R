df_clean <- readRDS("df_clean.rds")

# 4. Cluster Analysis
library(cluster)
library(FactoMineR)
library(factoextra)

fa_vars <- c("MP", "PTS", "AST", "TRB", "STL", "BLK", "TOV", "3PA", "FTA")

nba_clust <- as.data.frame(df_clean[, fa_vars])
rownames(nba_clust) <- df_clean$Player

# Scale variables
nba_clust_scaled <- as.data.frame(scale(nba_clust))

#We test all hierarchical linkage methods and pick the best one for our case

d <- dist(nba_clust_scaled, method = "euclidean")

fit_single   <- hclust(d, method = "single")
plot(fit_single, labels = FALSE, hang = -1, main = "Dendrogram of Single Linkage")

fit_complete <- hclust(d, method = "complete")
plot(fit_complete, labels = FALSE, hang = -1, main = "Dendrogram of Complete Linkage")

fit_average  <- hclust(d, method = "average")
plot(fit_average, labels = FALSE, hang = -1, main = "Dendrogram of Average Linkage")

fit_ward     <- hclust(d, method = "ward.D2")
plot(fit_ward, labels = FALSE, hang = -1, main = "Dendrogram of Ward Method")

fit_centroid <- hclust(d, method = "centroid")
plot(fit_centroid, labels = FALSE, hang = -1, main = "Dendrogram of Centroid Method")

#Ward method seems the best to apply and from the first initial view k=4 seems the best
plot(fit_ward, labels = FALSE, hang = -1, main = "Dendrogram of Ward Method (k = 4)")
groups <- cutree(fit_ward, k = 4)
rect.hclust(fit_ward, k = 4, border = "orange")

#Now we test what the best number of clusters is 

#TWSS Elbow Graph
set.seed(123)
aux <- c()
for (i in 2:10) {
  k <- kmeans(nba_clust_scaled, centers = i, nstart = 25)
  aux[i - 1] <- k$tot.withinss
}
plot(2:10, aux, xlab = "Number of Clusters", ylab = "TWSS",
     type = "b", pch = 19, main = "TWSS vs. number of clusters")

#Pseudo-F Index
set.seed(123)
aux <- c()
for (i in 2:10) {
  k <- kmeans(nba_clust_scaled, centers = i, nstart = 25)
  aux[i - 1] <- ((k$betweenss) * (nrow(nba_clust_scaled) - i)) /
    ((k$tot.withinss) * (i - 1))
}
plot(2:10, aux, xlab = "Number of Clusters", ylab = "Pseudo-F",
     type = "b", pch = 19, main = "Pseudo F Index")
which.max(aux)

#Also plot the Silhouette curve
set.seed(123)
fviz_nbclust(nba_clust_scaled, FUNcluster = kmeans, k.max = 10, nstart = 25)

#Based on the above we conclude that k=4 is the best option

set.seed(123)
k4 <- kmeans(nba_clust_scaled, centers = 4, nstart = 25)
table(k4$cluster)

#Check the sum of squares
k4$withinss
k4$totss
k4$tot.withinss
k4$betweenss + k4$tot.withinss
k4$betweenss / k4$totss

#Based on the results we see that our k=4 model explains roughly 66% of variance and how players are split between clusters

#Silhouette Index for k4
si <- silhouette(k4$cluster, d)
fviz_silhouette(si)

#K-Means Factor Map for k4
fviz_cluster(k4, data = nba_clust_scaled, geom = "point",
             main = "K-Means Factor Map (k = 4)")

#Cluster Profiling

df_clean$Cluster_KMeans <- factor(k4$cluster)
df_clean$Pos_Main <- factor(sub("-.*", "", df_clean$Pos))

# Group means on unscaled variables
cluster_means <- aggregate(nba_clust, by = list(Cluster = k4$cluster), FUN = mean)
cluster_means[, -1] <- round(cluster_means[, -1], 2)
print(cluster_means)

# Domain profiling: Position, Age, Top Scorers
print(table(Cluster = df_clean$Cluster_KMeans, Position = df_clean$Pos_Main))
print(aggregate(Age ~ Cluster_KMeans, data = df_clean, FUN = mean))

for (c_id in 1:4) {
  cat("Top Scorers in Cluster", c_id)
  sub <- df_clean[df_clean$Cluster_KMeans == c_id,
                  c("Player", "Pos_Main", "MP", "PTS", "TRB", "AST", "BLK", "3PA")]
  print(head(sub[order(-sub$PTS), ], 5))
}

saveRDS(df_clean, "df_clean_clustered.rds")
