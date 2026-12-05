library(MASS)
library(cluster)

source("01_Data_Exploration_and_Preprocessing.R")


#DATA PREPARATION 

# Selected variables represent scoring, playmaking, rebounding,
#defensive contributions and playing time
mds_vars <- c("PTS", "AST", "TRB", "STL", "BLK", "MP")
mds_scaled <- scale(df_clean[, mds_vars])
mds_dist <- dist(mds_scaled)

# Verify standardization
colMeans(mds_scaled)
apply(mds_scaled, 2, sd)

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


#CLASSICAL MDS

mds_result <- cmdscale(mds_dist, k = 2, eig = TRUE)

mds_result$GOF

# Compare goodness of fit for different dimensions
dimensions <- 1:6

eig_values <- mds_result$eig

gof_euclidean <- data.frame(
  Dimensions = dimensions,
  GOF1 = cumsum(eig_values[dimensions]) / sum(abs(eig_values)),
  GOF2 = cumsum(eig_values[dimensions]) /
    sum(eig_values[eig_values > 0])
)

round(gof_euclidean, 4)

# Interpret the dimensions using correlations
cor(mds_result$points, mds_scaled)

# Identify players at the extremes of Dimension 1
top_dim1 <- order(mds_result$points[, 1], decreasing = TRUE)[1:5]
bottom_dim1 <- order(mds_result$points[, 1])[1:5]

df_clean[top_dim1, c("Player", "Pos", mds_vars)]
df_clean[bottom_dim1, c("Player", "Pos", mds_vars)]

# Identify players at the extremes of Dimension 2
top_dim2 <- order(mds_result$points[, 2], decreasing = TRUE)[1:5]
bottom_dim2 <- order(mds_result$points[, 2])[1:5]

df_clean[top_dim2, c("Player", "Pos", mds_vars)]
df_clean[bottom_dim2, c("Player", "Pos", mds_vars)]

# Select representative players for visualization
selected_players <- unique(c(
  top_dim1[1:2],
  bottom_dim1[1],
  top_dim2[1:2],
  bottom_dim2[1:2]
))

plot(mds_result$points,
     main = "Classical MDS by Player Position",
     xlab = "Dimension 1",
     ylab = "Dimension 2",
     col = position_colors[as.character(mds_pos)],
     pch = 19, cex = 0.6,
     asp = 1)

legend("topleft",
       legend = levels(mds_pos),
       col = position_colors[levels(mds_pos)],
       pch = 19, cex = 0.8)

text(mds_result$points[selected_players, ],
     labels = df_clean$Player[selected_players],
     pos = 3,
     cex = 0.7)


#CLASSICAL MDS WITHOUT MINUTES PLAYED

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


#ORIGINAL VS. MDS DISTANCES

mds_dist_2d <- dist(mds_result$points)

plot(mds_dist, mds_dist_2d,
     main = "Original vs. MDS Distances",
     xlab = "Original Euclidean Distance",
     ylab = "2D MDS Distance",
     col = "darkorange", pch = ".")
abline(a = 0, b = 1, col = "black", lwd = 2)

cor(mds_dist, mds_dist_2d)^2


#UNIQUE NUMERICAL PROFILES

# Check identical profiles (zero Euclidean distances)
sum(duplicated(as.data.frame(mds_scaled)))

# Keep one observation per profile because isoMDS requires positive distances
unique_rows <- !duplicated(as.data.frame(mds_scaled))

mds_unique <- mds_scaled[unique_rows, ]
mds_dist_unique <- dist(mds_unique)
mds_pos_unique <- mds_pos[unique_rows]

# Verify the reduced dataset
dim(mds_unique)
min(mds_dist_unique)


#NON-METRIC MDS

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

# Two-dimensional non-metric MDS representation
plot(mds_2d$points,
     main = "Non-metric MDS by Player Position",
     xlab = "Dimension 1",
     ylab = "Dimension 2",
     col = position_colors[as.character(mds_pos_unique)],
     pch = 19, cex = 0.6,
     asp = 1)

legend("topleft",
       legend = levels(mds_pos),
       col = position_colors[levels(mds_pos)],
       pch = 19, cex = 0.8)

# Interpret the dimensions using numerical variables
round(cor(mds_2d$points, mds_unique), 3)


#SHEPARD PLOT

mds_shepard <- Shepard(mds_dist_unique, mds_2d$points)

plot(mds_shepard,
     pch = ".",
     xlab = "Original Dissimilarities",
     ylab = "MDS Distances",
     main = "Shepard Plot - NBA Players")

lines(mds_shepard$x, mds_shepard$yf,
      type = "S", col = "darkorange", lwd = 2)


# THREE-DIMENSIONAL NON-METRIC MDS

pairs(mds_3d$points,
      col = position_colors[as.character(mds_pos_unique)],
      pch = 19, cex = 0.5,
      main = "Non-metric MDS - Three Dimensions")

cor(mds_3d$points, mds_unique)


#SAMMON MAPPING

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


#GOWER DISTANCE WITH MIXED VARIABLES

gower_data <- df_clean[, c(mds_vars, "Pos")]
gower_data$Pos <- mds_pos

gower_dist <- daisy(gower_data, metric = "gower")
mds_gower <- cmdscale(gower_dist, k = 2, eig = TRUE)

mds_gower$GOF
sum(mds_gower$eig < -1e-8)
min(mds_gower$eig)

# Compare GOF for different dimensions using mixed Gower
eig_gower <- mds_gower$eig

gof_gower <- data.frame(
  Dimensions = dimensions,
  GOF1 = cumsum(eig_gower[dimensions]) /
    sum(abs(eig_gower)),
  GOF2 = cumsum(eig_gower[dimensions]) /
    sum(eig_gower[eig_gower > 0])
)

round(gof_gower, 4)

# Interpret the MDS dimensions using numerical variables
round(cor(mds_gower$points, gower_data[, mds_vars]), 3)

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



#GOWER DISTANCE WITH NUMERICAL VARIABLES

gower_numeric <- daisy(gower_data[, mds_vars], metric = "gower")
mds_gower_numeric <- cmdscale(gower_numeric, k = 2, eig = TRUE)

mds_gower_numeric$GOF

sum(mds_gower_numeric$eig < -1e-8)
min(mds_gower_numeric$eig)

# Compare GOF for different dimensions using numerical Gower
eig_gower_num <- mds_gower_numeric$eig

gof_gower_numeric <- data.frame(
  Dimensions = dimensions,
  GOF1 = cumsum(eig_gower_num[dimensions]) /
    sum(abs(eig_gower_num)),
  GOF2 = cumsum(eig_gower_num[dimensions]) /
    sum(eig_gower_num[eig_gower_num > 0])
)

round(gof_gower_numeric, 4)



round(cor(mds_gower_numeric$points, gower_data[, mds_vars]), 3)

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


#GOF COMPARISON
plot(dimensions, gof_euclidean$GOF1,
     type = "b",
     pch = 19,
     col = "steelblue",
     ylim = c(0, 1),
     xlab = "Number of Dimensions",
     ylab = "Goodness of Fit",
     main = "Classical MDS: GOF Comparison")

lines(dimensions, gof_gower_numeric$GOF1,
      type = "b",
      pch = 19,
      col = "darkorange")

lines(dimensions, gof_gower$GOF1,
      type = "b",
      pch = 19,
      col = "seagreen")

legend("bottomright",
       legend = c("Euclidean",
                  "Numerical Gower",
                  "Mixed Gower"),
       col = c("steelblue", "darkorange", "seagreen"),
       pch = 19,
       lty = 1,
       cex = 0.8)

