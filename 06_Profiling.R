library(FactoMineR)

df_clean <- readRDS("df_clean_clustered.rds")

str(df_clean)

summary(df_clean)

table(df_clean$Cluster_KMeans)

# Variables used in the clustering analysis
clustering_vars <- c("MP", "PTS", "AST", "TRB",
                     "STL", "BLK", "TOV", "3PA", "FTA")

# Additional variables for cluster characterization
profiling_vars <- c("Age", "G", "GS","PF", "Pos_Main")

nba_profile <- as.data.frame(
  df_clean[, c(clustering_vars, profiling_vars, "Cluster_KMeans")]
)

rownames(nba_profile) <- df_clean$Player

View(nba_profile)
str(nba_profile)

res_profile <- catdes(nba_profile, num.var = 15, proba = 0.05)

names(res_profile)

# H0: The mean is equal across all four clusters.
# H1: At least one cluster mean is different.
res_profile$quanti.var

# All 13 quantitative variables have a p-value below 0.05.
# Therefore, we reject H0 for all variables.

# MP and PTS have the highest Eta2 values (0.8225 and 0.8126),
# meaning that they best differentiate the four clusters.
# They are followed by TOV and FTA.

# Additional variables such as GS, PF and G also have
# relatively high Eta2 values, even though they were not
# directly used in the clustering process.

# Age is statistically significant (p-value = 0.0017),
# but its Eta2 value is very low (0.0282).
# Therefore, age does not strongly differentiate the clusters.


# H0: The mean of the variable in the cluster
# is equal to the overall mean.
# H1: The mean of the variable in the cluster
# is different from the overall mean.
res_profile$quanti

# Cluster 1
# Players in this cluster have significantly higher
# BLK and TRB values, but lower 3PA values.
# They seem to be mainly interior-oriented players
# with an important contribution to rebounds
# and rim protection.

# Cluster 2
# Players in this cluster play more games and minutes
# than the overall average.
# They also have higher STL and 3PA values.
# They seem to be regular rotation players.

# Cluster 3
# All 13 quantitative variables are significantly
# above the overall mean.
# PTS, FTA, TOV and AST have the highest v-test values.
# These players have high offensive involvement
# and play an important role in their teams.

# Cluster 4
# All 13 quantitative variables are significantly
# below the overall mean.
# These players have limited playing time and
# rarely start games.


# Global association between position and cluster
res_profile$test.chi2

# The p-value (4.537e-23) is below 0.05.
# Therefore, we reject H0.
# There is a significant association between player position
# and cluster membership.


res_profile$category

# H0: The proportion of a position in the cluster
# is equal to its overall proportion.
# H1: The proportions are different.

# Cluster 1
# Centers are strongly overrepresented (83.33% compared
# to 17.82% in the overall dataset).
# SF, PG and SG are underrepresented.
# This supports the interior-oriented player profile.

# Cluster 2
# Small forwards are overrepresented, while centers
# are underrepresented.
# This is consistent with the regular rotation player profile.

# Cluster 3
# Point guards are overrepresented, while small forwards
# and centers are underrepresented.
# This supports the high offensive involvement profile.

# Cluster 4
# No position is significantly overrepresented
# or underrepresented.
# The cluster is mainly characterized by limited playing
# time rather than a specific player position.


# Visualization of the Eta-squared values
barplot(
  rev(res_profile$quanti.var[, "Eta2"]),
  names.arg = rev(rownames(res_profile$quanti.var)),
  horiz = TRUE,
  las = 1,
  col = "steelblue",
  xlim = c(0, 1),
  xlab = "Eta-squared",
  main = "Quantitative Variable Characterization"
)
# MP and PTS have the highest Eta-squared values,
# indicating that they best differentiate the clusters.
# Age has the lowest value, showing that it has
# a much weaker association with cluster membership.
