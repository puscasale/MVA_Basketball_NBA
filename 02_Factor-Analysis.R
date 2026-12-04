df_clean <- readRDS("df_clean.rds")

# FACTOR ANALYSIS

library(psych)
library(corrplot)
library(FactoMineR)

# We select the core numerical metrics that capture player performance
fa_vars <- c("MP", "PTS", "AST", "TRB", "STL", "BLK", "TOV", "3PA", "FTA")
nba_fa <- as.data.frame(df_clean[, fa_vars])
rownames(nba_fa) <- df_clean$Player

# Scale the data
nba_fa_scaled <- scale(nba_fa)

# Check the correlation matrix
cor_matrix_fa <- cor(nba_fa_scaled, use = "complete.obs")
corrplot(cor_matrix_fa, method = "color", type = "upper", addCoef.col = "orange",
         tl.col = "blue", tl.srt = 45, number.cex = 0.7,
         title = "Correlation Matrix for PCA / Factor Analysis", mar = c(0, 0, 1, 0))

# Test suitability (Bartlett's p < 0.05 and KMO > 0.70)
cortest.bartlett(cor_matrix_fa, n = nrow(nba_fa_scaled))
KMO(cor_matrix_fa)

# Run PCA
nba_fa_results <- PCA(nba_fa, scale.unit = TRUE, graph = FALSE)

# We check the eigenvalues and variance explained
print(nba_fa_results$eig)

# Scree Plot
plot(nba_fa_results$eig[, 1], type = "o", main = "Scree Plot",
     xlab = "Component", ylab = "Eigenvalue", col = "black", pch = 19)
abline(h = 1, col = "orange", lty = 2) # Kaiser criterion reference line

# Variables Factor Map
plot(nba_fa_results, choix = "var", title = "Variables Factor Map")

# Factor loadings 
print(nba_fa_results$var$cor[, 1:3])

# Individual player coordinates
player_scores <- nba_fa_results$ind$coord
head(player_scores[, 1:2])

# Communalities (cos2) and Contributions on Dim 1 & 2
print(nba_fa_results$var$cos2[, 1:2])
apply(nba_fa_results$var$cos2[, 1:2], 1, sum)

print(nba_fa_results$var$contrib[, 1:2])
apply(nba_fa_results$var$contrib[, 1:2], 2, sum)

# Plot individuals
plot(nba_fa_results, choix = "ind", select = "contrib 15",
     title = "Player Factor Map (Top 15 Contributors)")

# Performance Index based on Dim.1
df_clean$Performance_Index <- nba_fa_results$ind$coord[, 1]

# Top 10 players with names and stats
df_clean[order(-df_clean$Performance_Index),
         c("Player", "Pos", "MP", "PTS", "TRB", "AST", "Performance_Index")][1:10, ]


# Adding Supplementary Variables - Primary Pos and Age
df_clean$Pos_Main <- factor(sub("-.*", "", df_clean$Pos))

fa_vars_extended <- c("Pos_Main", "Age", "MP", "PTS", "AST", "TRB", "STL", "BLK", "TOV", "3PA", "FTA")
nba_fa_ext <- as.data.frame(df_clean[, fa_vars_extended])
rownames(nba_fa_ext) <- df_clean$Player

# Run PCA with Position (quali.sup = 1) and Age (quanti.sup = 2)
nba_fa_final <- PCA(nba_fa_ext, scale.unit = TRUE,
                    quali.sup = 1, quanti.sup = 2,
                    graph = FALSE)

# Plot variables map with Age
plot(nba_fa_final, choix = "var", title = "Variables Factor Map (with Age)")

# Plot player map color-coded by the 5 primary positions
plot(nba_fa_final, choix = "ind", habillage = 1, label = "none",
     title = "Player Factor Map by Position")
