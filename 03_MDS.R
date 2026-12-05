
# MVA Project - NBA Player Statistics 2023/2024
# Multidimensional Scaling (MDS)

library(MASS)
library(cluster)

source("01_Data_Exploration_and_Preprocessing.R")


# Data preparation

# Selected variables represent scoring, playmaking, rebounding,
#defensive contributions and playing time
mds_vars <- c("PTS", "AST", "TRB", "STL", "BLK", "MP")
mds_scaled <- scale(df_clean[, mds_vars])
mds_dist <- dist(mds_scaled)


# Verify standardization
colMeans(mds_scaled)
apply(mds_scaled, 2, sd)

# Inspect the first Euclidean distances
as.matrix(mds_dist)[1:5, 1:5]


mds_pos <- df_clean$Pos
mds_pos[grepl("-", mds_pos)] <- "Hybrid"
mds_pos <- factor(mds_pos)

position_colors <- c(
  "C" = "orange",
  "PF" = "purple",
  "PG" = "blue",
  "SF" = "green",
  "SG" = "red",
  "Hybrid" = "black"
)


# Classical MDS

mds_result <- cmdscale(mds_dist, k = 2, eig = TRUE)

mds_result$GOF
head(mds_result$eig)
cor(mds_result$points, mds_scaled)

plot(mds_result$points,
     main = "Classical MDS by Player Position",
     xlab = "Dimension 1",
     ylab = "Dimension 2",
     col = position_colors[as.character(mds_pos)],
     pch = 19, cex = 0.6)

legend("topleft",
       legend = levels(mds_pos),
       col = position_colors[levels(mds_pos)],
       pch = 19, cex = 0.8)

aggregate(mds_result$points,
          by = list(Position = mds_pos),
          FUN = mean)

# Identify players at the positive extreme of Dimension 1
top_players <- order(mds_result$points[, 1], decreasing = TRUE)[1:5]

df_clean[top_players,
         c("Player", "Pos", "PTS", "AST", "TRB", "STL", "BLK", "MP")]



# Classical MDS without minutes played

mds_scaled_B <- scale(df_clean[, c("PTS", "AST", "TRB", "STL", "BLK")])
mds_dist_B <- dist(mds_scaled_B)
mds_result_B <- cmdscale(mds_dist_B, k = 2, eig = TRUE)

mds_result_B$GOF
cor(mds_result_B$points, mds_scaled_B)

# Visualize the sensitivity analysis without minutes played
plot(mds_result_B$points,
     main = "Classical MDS by Position (Without MP)",
     xlab = "Dimension 1",
     ylab = "Dimension 2",
     col = position_colors[as.character(mds_pos)],
     pch = 19, cex = 0.6)

legend("topright",
       legend = levels(mds_pos),
       col = position_colors[levels(mds_pos)],
       pch = 19, cex = 0.8)

# Identify players at the negative extreme of Dimension 1
extreme_players <- order(mds_result_B$points[, 1])[1:5]

df_clean[extreme_players,
         c("Player", "Pos", "PTS", "AST", "TRB", "STL", "BLK")]



# Original vs. MDS distances

mds_dist_2d <- dist(mds_result$points)

plot(mds_dist, mds_dist_2d,
     main = "Original vs. MDS Distances",
     xlab = "Original Euclidean Distance",
     ylab = "2D MDS Distance",
     col = "darkorange", pch = ".")
abline(a = 0, b = 1, col = "black", lwd = 2)

cor(mds_dist, mds_dist_2d)^2


# Unique profiles for non-metric MDS

# Check identical profiles (zero Euclidean distances)
sum(duplicated(as.data.frame(mds_scaled)))

# Inspect an example of two players with identical statistics
df_clean[c(43, 87),
         c("Player", "Pos", "PTS", "AST", "TRB", "STL", "BLK", "MP")]

as.matrix(mds_dist)[43, 87]

# Keep one observation per profile because isoMDS requires positive distances
unique_rows <- !duplicated(as.data.frame(mds_scaled))

mds_unique <- mds_scaled[unique_rows, ]
mds_dist_unique <- dist(mds_unique)
mds_pos_unique <- mds_pos[unique_rows]

# Verify the reduced dataset
dim(mds_unique)
min(mds_dist_unique)



# Non-metric MDS

mds_2d <- isoMDS(mds_dist_unique, k = 2, trace = FALSE)
mds_3d <- isoMDS(mds_dist_unique, k = 3, trace = FALSE)
mds_4d <- isoMDS(mds_dist_unique, k = 4, trace = FALSE)

stress_values <- c(
  "2D" = mds_2d$stress,
  "3D" = mds_3d$stress,
  "4D" = mds_4d$stress
)

stress_values

plot(c(2, 3, 4), stress_values,
     type = "b",
     col = "darkorange",
     pch = 19,
     xlab = "Number of Dimensions",
     ylab = "Stress (%)",
     main = "Non-metric MDS: Stress vs. Dimensions")


# Shepard plot

mds_shepard <- Shepard(mds_dist_unique, mds_2d$points)

plot(mds_shepard,
     pch = ".",
     xlab = "Original Dissimilarities",
     ylab = "MDS Distances",
     main = "Shepard Plot - NBA Players")

lines(mds_shepard$x, mds_shepard$yf,
      type = "S", col = "darkorange", lwd = 2)


# Sammon mapping

sammon_2d <- sammon(mds_dist_unique, k = 2, trace = FALSE)
sammon_3d <- sammon(mds_dist_unique, k = 3, trace = FALSE)
sammon_4d <- sammon(mds_dist_unique, k = 4, trace = FALSE)

sammon_stress <- c(
  "2D" = sammon_2d$stress,
  "3D" = sammon_3d$stress,
  "4D" = sammon_4d$stress
)

sammon_stress

plot(sammon_2d$points,
     main = "Sammon Mapping by Player Position",
     xlab = "Dimension 1",
     ylab = "Dimension 2",
     col = position_colors[as.character(mds_pos_unique)],
     pch = 19, cex = 0.6)

legend("topleft",
       legend = levels(mds_pos),
       col = position_colors[levels(mds_pos)],
       pch = 19, cex = 0.8)

plot(c(2, 3, 4), sammon_stress,
     type = "b",
     col = "darkorange",
     pch = 19,
     xlab = "Number of Dimensions",
     ylab = "Sammon Stress",
     main = "Sammon Mapping: Stress vs. Dimensions")

# Interpret Sammon dimensions using correlations
cor(sammon_2d$points, mds_unique)


# Gower distance with numerical and categorical variables

gower_data <- df_clean[, c(mds_vars, "Pos")]
gower_data$Pos <- mds_pos

gower_dist <- daisy(gower_data, metric = "gower")
as.matrix(gower_dist)[1:5, 1:5]
mds_gower <- cmdscale(gower_dist, k = 2, eig = TRUE)

mds_gower$GOF
sum(mds_gower$eig < -1e-8)
min(mds_gower$eig)

plot(mds_gower$points,
     main = "Classical MDS Using Gower Distance",
     xlab = "Dimension 1",
     ylab = "Dimension 2",
     col = position_colors[as.character(mds_pos)],
     pch = 19, cex = 0.6)

legend("topright",
       legend = levels(mds_pos),
       col = position_colors[levels(mds_pos)],
       pch = 19, cex = 0.8)


# Gower distance with numerical variables only

gower_numeric <- daisy(gower_data[, mds_vars], metric = "gower")
mds_gower_numeric <- cmdscale(gower_numeric, k = 2, eig = TRUE)

mds_gower_numeric$GOF

sum(mds_gower_numeric$eig < -1e-8)
min(mds_gower_numeric$eig)

plot(mds_gower_numeric$points,
     main = "Classical MDS - Gower (Numerical Variables)",
     xlab = "Dimension 1",
     ylab = "Dimension 2",
     col = position_colors[as.character(mds_pos)],
     pch = 19, cex = 0.6)

legend("topleft",
       legend = levels(mds_pos),
       col = position_colors[levels(mds_pos)],
       pch = 19, cex = 0.8)

# Interpret Gower numerical MDS dimensions
cor(mds_gower_numeric$points,
    gower_data[, mds_vars])

# Three-dimensional non-metric MDS

pairs(mds_3d$points,
      col = position_colors[as.character(mds_pos_unique)],
      pch = 19, cex = 0.5,
      main = "Non-metric MDS - Three Dimensions")

cor(mds_3d$points, mds_unique)

