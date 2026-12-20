###############################################################
# MVA Project - NBA 2023/2024
# Part 6: Multiple Correspondence Analysis (MCA)
# Requires df_clean (Part 1: 533 players, duplicates removed).
#
# Outputs used in the report:
#   Main text  - Figure 1: categories on planes 1-2 (a), 2-3 (b), 1-3 (c)
#   Appendix C - Table C1  PTS x AST block of the Burt matrix
#                Figure C2 % of inertia of the 16 dimensions (scree plot)
#                Table C3  eigenvalues, indicator vs Burt
#                Table C4a top 5 category contributions (Dim 1-3)
#                Table C4b top 5 variable contributions (Dim 1-3)
#                Table C5  supplementary categories: coordinates + v.test
#                Figure C6 players on Dim 1-3 by position
#                Figure C7 correlation circle of MP and Age
#                Figure C8 cloud of variables (eta2)
#                Figure C9 players on Dim 1-2 by position
###############################################################

library(FactoMineR)
library(ggplot2)
# install.packages("gridExtra")   # only the first time
library(gridExtra)


# ------------------------------------------------------------
# 0. Supplementary variables: primary position and age group
# ------------------------------------------------------------
# Combined positions (SG-PG, C-PF, ...) have 1-3 players each: rare
# categories inflate inertia, so only the primary position is kept.
df_clean$Pos_Main <- factor(sub("-.*", "", df_clean$Pos),
                            levels = c("PG", "SG", "SF", "PF", "C"))
table(df_clean$Pos_Main)

df_clean$Age_Group <- cut(df_clean$Age, c(17, 22, 29, 40),
                          labels = c("Young", "Prime", "Veteran"),
                          include.lowest = TRUE)
table(df_clean$Age_Group)


# ------------------------------------------------------------
# 1. Active variables: 8 PCA performance variables in terciles
#    (MP is kept as a quantitative supplementary variable)
# ------------------------------------------------------------
to_terciles <- function(x, name) {
  br <- unique(quantile(x, c(0, 1/3, 2/3, 1), na.rm = TRUE))
  cut(x, br, labels = paste(name, c("Low", "Med", "High")[seq_len(length(br) - 1)],
                            sep = "_"),
      include.lowest = TRUE)
}

act_vars <- c(PTS = "PTS", AST = "AST", TRB = "TRB", STL = "STL",
              BLK = "BLK", TOV = "TOV", "3PA" = "3PA", FTA = "FTA")

mca_df <- as.data.frame(lapply(names(act_vars), function(v)
  to_terciles(df_clean[[act_vars[v]]], v)))
names(mca_df) <- c("PTS", "AST", "TRB", "STL", "BLK", "TOV", "TPA", "FTA")

mca_df$Pos_Main  <- df_clean$Pos_Main     # qualitative supplementary
mca_df$Age_Group <- df_clean$Age_Group    # qualitative supplementary
mca_df$MP        <- df_clean$MP           # quantitative supplementary
mca_df$Age       <- df_clean$Age          # quantitative supplementary
rownames(mca_df) <- df_clean$Player

sapply(mca_df[, 1:8], table)              # category sizes (164-194 players)


# ------------------------------------------------------------
# 2. Burt matrix  ->  TABLE C1 (PTS x AST block)
# ------------------------------------------------------------
Z <- tab.disjonctif(mca_df[, 1:8])        # indicator matrix
B <- t(Z) %*% Z                           # Burt matrix
B[1:6, 1:6]                               # TABLE C1

# Row percentages quoted in the text (78% of low scorers have few assists...)
round(100 * prop.table(B[1:3, 4:6], 1), 1)


# ------------------------------------------------------------
# 3. MCA
# ------------------------------------------------------------
J <- 8                                        # active variables
K <- sum(sapply(mca_df[, 1:8], nlevels))      # active categories (24)
c(dimensions = K - J,                         # 16
  total_inertia = (K - J) / J,                # 2
  avg_eigenvalue = 1 / J,                     # 0.125
  avg_pct = 100 / (K - J))                    # 6.25 %

res.mca <- MCA(mca_df,
               quali.sup  = 9:10,     # Pos_Main, Age_Group
               quanti.sup = 11:12,    # MP, Age
               ncp = K - J,
               graph = FALSE)


# ------------------------------------------------------------
# 4. Number of dimensions  ->  FIGURE C2 and TABLE C3
# ------------------------------------------------------------
eig <- res.mca$eig
which(eig[, 1] > 1 / J)                       # eigenvalue above average

# FIGURE C2: % of inertia, red line = average
barplot(eig[, 2], names.arg = 1:nrow(eig), col = "grey70", border = NA,
        xlab = "Dimension", ylab = "% of inertia", las = 1)
abline(h = 100 / (K - J), col = "red", lty = 2)

# TABLE C3: indicator vs Burt (lambda_Burt = lambda_indicator^2)
lam_burt <- eig[, 1]^2
tabC3 <- data.frame(Indicator_eig = round(eig[, 1], 3),
                    Indicator_pct = round(eig[, 2], 2),
                    Indicator_cum = round(eig[, 3], 2),
                    Burt_eig      = round(lam_burt, 3),
                    Burt_pct      = round(100 * lam_burt / sum(lam_burt), 2))
tabC3[1:5, ]


# ------------------------------------------------------------
# 5. Interpretation  ->  TABLES C4a, C4b, C5
# ------------------------------------------------------------
dimdesc(res.mca, axes = 1:3)

# TABLE C4a: top 5 category contributions per dimension
top5 <- function(x) {
  x <- sort(x, decreasing = TRUE)[1:5]
  paste0(names(x), " (", sprintf("%.2f", x), ")")
}
tabC4a <- sapply(1:3, function(d) top5(res.mca$var$contrib[, d]))
dimnames(tabC4a) <- list(1:5, paste0("Dim.", 1:3))
tabC4a

# TABLE C4b: variable contribution = sum of its 3 categories (average 12.5%)
var_of_cat <- sub("_.*", "", rownames(res.mca$var$contrib))
contrib_var <- rowsum(res.mca$var$contrib[, 1:3], var_of_cat)
tabC4b <- sapply(1:3, function(d) top5(contrib_var[, d]))
dimnames(tabC4b) <- list(1:5, paste0("Dim.", 1:3))
tabC4b

# Association variable-axis (eta2) and quality of representation
round(res.mca$var$eta2[, 1:3], 3)
round(res.mca$var$cos2[, 1:3], 2)

# TABLE C5: supplementary categories (|v.test| > 2 -> significant)
tabC5 <- cbind(round(res.mca$quali.sup$coord[, 1:3], 3),
               round(res.mca$quali.sup$v.test[, 1:3], 2))
tabC5 <- tabC5[, c(1, 4, 2, 5, 3, 6)]
colnames(tabC5) <- c("Dim.1", "v.test", "Dim.2", "v.test", "Dim.3", "v.test")
tabC5

# Share of each dimension explained by the supplementary factors
# (Age_Group explains 1.4% of Dim 1)
round(res.mca$quali.sup$eta2[, 1:3], 3)

# Correlation of MP and Age with the dimensions (MP-Dim 1 = 0.94)
round(res.mca$quanti.sup$coord[, 1:3], 2)


# ------------------------------------------------------------
# 6. Graphs
# ------------------------------------------------------------

## FIGURE 1 (main text): categories on the three planes
p12 <- plot(res.mca, invisible = "ind", axes = c(1, 2), graph.type = "ggplot",
            autoLab = "yes", cex = 0.7, title = "(a) Dim 1 vs Dim 2")
p23 <- plot(res.mca, invisible = "ind", axes = c(2, 3), graph.type = "ggplot",
            autoLab = "yes", cex = 0.7, title = "(b) Dim 2 vs Dim 3")
p13 <- plot(res.mca, invisible = "ind", axes = c(1, 3), graph.type = "ggplot",
            autoLab = "yes", cex = 0.7, title = "(c) Dim 1 vs Dim 3")
fig1 <- grid.arrange(p12, p23, p13, ncol = 3)
# ggsave("mca_categories_3planes.png", fig1, width = 16, height = 5.5, dpi = 300)

## FIGURE C6: players on Dim 1 vs Dim 3, coloured by position
plot(res.mca, choix = "ind", label = "none", axes = c(1, 3),
     invisible = c("var", "quali.sup"), habillage = "Pos_Main",
     title = "Players by position, Dim 1 vs Dim 3")

## FIGURE C7: correlation circle of MP and Age
plot(res.mca, choix = "quanti.sup", title = "MP and Age")

## FIGURE C8: cloud of variables (eta2)
plot(res.mca, choix = "var", title = "Cloud of variables")

## FIGURE C9: players on Dim 1 vs Dim 2 (Guttman parabola)
plot(res.mca, choix = "ind", label = "none", axes = c(1, 2),
     invisible = c("var", "quali.sup"), habillage = "Pos_Main",
     title = "Players by position, Dim 1 vs Dim 2")
