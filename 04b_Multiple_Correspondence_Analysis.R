# MVA Project - NBA Player Statistics 2023/2024
# Part 3b: Multiple Correspondence Analysis (MCA)

library(FactoMineR)
library(factoextra)


#Chi-square tests for the simple CA

df_clean$Pos_Main <- factor(sub("-.*", "", df_clean$Pos))
df_clean$Age_Group <- cut(df_clean$Age, c(17, 22, 29, 40),
                          c("Young", "Prime", "Veteran"), include.lowest = TRUE)

chisq.test(table(df_clean$Pos_Main, df_clean$Age_Group))
chisq.test(table(df_clean$Tm, df_clean$Age_Group))


#Categorical variables

#Players with at least 10 games
mca_df <- as.data.frame(df_clean[df_clean$G >= 10, ])

mca_df$Role <- cut(mca_df$MP, c(0, 15, 27, 50),
                   c("Bench", "Rotation", "Starter"))
mca_df$Scoring <- cut(mca_df$PTS, c(-1, 5, 12, 50),
                      c("LowPTS", "MidPTS", "HighPTS"))

#Per 36 minutes
mca_df$Shooter <- cut(mca_df$`3PA` / mca_df$MP * 36, c(-1, 3, 6.5, 99),
                      c("Low3PA", "Mid3PA", "High3PA"))
mca_df$Rebounder <- cut(mca_df$TRB / mca_df$MP * 36, c(-1, 6, 9, 99),
                        c("LowREB", "MidREB", "HighREB"))
mca_df$Passer <- cut(mca_df$AST / mca_df$MP * 36, c(-1, 2.5, 5, 99),
                     c("LowAST", "MidAST", "HighAST"))

mca_vars <- c("Pos_Main", "Role", "Scoring", "Shooter", "Rebounder", "Passer",
              "Age_Group")
nba_mca <- mca_df[, mca_vars]
rownames(nba_mca) <- mca_df$Player

lapply(nba_mca, table)


#MCA (Age_Group as supplementary)

res.mca <- MCA(nba_mca, quali.sup = 7, graph = FALSE)

res.mca$eig
fviz_screeplot(res.mca, addlabels = TRUE)

#Benzecri's corrected inertia
J <- 6
lambda <- res.mca$eig[, 1]
lambda <- lambda[lambda > 1 / J]
benz <- ((J / (J - 1)) * (lambda - 1 / J))^2
round(100 * benz / sum(benz), 1)


#Dimensions

fviz_mca_var(res.mca, choice = "mca.cor", repel = TRUE)

round(res.mca$var$coord[, 1:2], 2)
round(res.mca$var$contrib[, 1:2], 2)
round(res.mca$var$cos2[, 1:2], 2)

fviz_contrib(res.mca, choice = "var", axes = 1, top = 15)
fviz_contrib(res.mca, choice = "var", axes = 2, top = 15)

dimdesc(res.mca, axes = 1:2)


# 4. Maps

fviz_mca_var(res.mca, repel = TRUE, col.var = "black", col.quali.sup = "orange",
             title = "MCA - Categories")

fviz_mca_ind(res.mca, label = "none", habillage = "Pos_Main",
             addEllipses = TRUE, ellipse.type = "confidence",
             title = "MCA - Players by position")

fviz_mca_ind(res.mca, label = "none", habillage = "Age_Group",
             addEllipses = TRUE, ellipse.type = "confidence",
             title = "MCA - Players by age group")

fviz_mca_biplot(res.mca, label = "var", repel = TRUE, col.ind = "grey70",
                title = "MCA - Biplot")


#Supplementary variable: Age_Group

res.mca$quali.sup$coord[, 1:2]
res.mca$quali.sup$v.test[, 1:2]
