###############################################################
# MVA Project - NBA 2023/2024
# Part 6: Multiple Correspondence Analysis (MCA)
###############################################################

library(FactoMineR); library(ggplot2); library(gridExtra)

# ---- Data ----
df_clean$Pos_Main <- factor(sub("-.*", "", df_clean$Pos),
                            levels = c("PG", "SG", "SF", "PF", "C"))
df_clean$Age_Group <- cut(df_clean$Age, c(17, 22, 29, 40),
                          labels = c("Young", "Prime", "Veteran"), include.lowest = TRUE)

to_terciles <- function(x, name)
  cut(x, quantile(x, c(0, 1/3, 2/3, 1)), include.lowest = TRUE,
      labels = paste(name, c("Low", "Med", "High"), sep = "_"))

vars <- c(PTS = "PTS", AST = "AST", TRB = "TRB", STL = "STL",
          BLK = "BLK", TOV = "TOV", TPA = "3PA", FTA = "FTA")
mca_df <- as.data.frame(lapply(names(vars), function(v) to_terciles(df_clean[[vars[v]]], v)))
names(mca_df) <- names(vars)
mca_df$Pos_Main  <- df_clean$Pos_Main
mca_df$Age_Group <- df_clean$Age_Group
mca_df$MP        <- df_clean$MP
mca_df$Age       <- df_clean$Age
rownames(mca_df) <- df_clean$Player
sapply(mca_df[, 1:8], table)

# ---- Burt matrix (Table C1) ----
Z <- tab.disjonctif(mca_df[, 1:8])
B <- t(Z) %*% Z
B[1:6, 1:6]
round(100 * prop.table(B[1:3, 4:6], 1), 1)

# ---- MCA ----
res.mca <- MCA(mca_df, quali.sup = 9:10, quanti.sup = 11:12, ncp = 16, graph = FALSE)

# ---- Number of dimensions (Figure C2, Table C3) ----
eig <- res.mca$eig
which(eig[, 1] > 1/8)
barplot(eig[, 2], names.arg = 1:16, col = "grey70", border = NA,
        xlab = "Dimension", ylab = "% of inertia")
abline(h = 100/16, col = "red", lty = 2)

lam_burt <- eig[, 1]^2
round(cbind(eig[, 1:3], Burt_eig = lam_burt, Burt_pct = 100 * lam_burt / sum(lam_burt))[1:5, ], 3)

# ---- Interpretation (Tables C4a, C4b, C5) ----
top5 <- function(x) { x <- sort(x, decreasing = TRUE)[1:5]
  paste0(names(x), " (", round(x, 2), ")") }
sapply(1:3, function(d) top5(res.mca$var$contrib[, d]))                      # Table C4a
contrib_var <- rowsum(res.mca$var$contrib[, 1:3], sub("_.*", "", rownames(res.mca$var$contrib)))
sapply(1:3, function(d) top5(contrib_var[, d]))                              # Table C4b

round(cbind(res.mca$quali.sup$coord[, 1:3], res.mca$quali.sup$v.test[, 1:3]), 2)  # Table C5
round(res.mca$quali.sup$eta2[, 1:3], 3)
round(res.mca$quanti.sup$coord[, 1:3], 2)

# ---- Graphs ----
# Figure 6.1: categories on the three planes
p12 <- plot(res.mca, invisible = "ind", axes = c(1, 2), graph.type = "ggplot", title = "(a) Dim 1 vs Dim 2")
p23 <- plot(res.mca, invisible = "ind", axes = c(2, 3), graph.type = "ggplot", title = "(b) Dim 2 vs Dim 3")
p13 <- plot(res.mca, invisible = "ind", axes = c(1, 3), graph.type = "ggplot", title = "(c) Dim 1 vs Dim 3")
grid.arrange(p12, p23, p13, ncol = 3)

# Figure C6: players on Dim 1-3, with the players quoted in the text
plot(res.mca, choix = "ind", axes = c(1, 3), invisible = c("var", "quali.sup"),
     habillage = "Pos_Main", select = c("Rudy Gobert", "Victor Wembanyama",
                                        "Trae Young", "Tyrese Haliburton"))

# Figure C7: MP and Age
plot(res.mca, choix = "quanti.sup")

# Figure C8: cloud of variables
plot(res.mca, choix = "var")

# Figure C9: players on Dim 1-2 (Guttman parabola)
plot(res.mca, choix = "ind", label = "none", axes = c(1, 2),
     invisible = c("var", "quali.sup"), habillage = "Pos_Main")
