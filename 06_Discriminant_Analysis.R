
# Part 6: Discriminant Analysis

# Question: can a player's statistics predict his position?
# Requires: df_clean_clustered.rds (created in 04_Clustering_v2.R)

# libraries
library(MASS)      
library(biotools)  
library(klaR)     

df_clean <- readRDS("df_clean_clustered.rds")


# 1. DATA PREPARATION ------------------------------------------------

# Per-game averages of players with few games/minutes are very noisy
# (a player with 2 games of 3 minutes has no reliable profile).
dd <- as.data.frame(df_clean[df_clean$G >= 10 & df_clean$MP >= 10, ])
nrow(dd)   # ~366 players


dd$PTS36 <- dd$PTS   / dd$MP * 36
dd$AST36 <- dd$AST   / dd$MP * 36
dd$TRB36 <- dd$TRB   / dd$MP * 36
dd$ORB36 <- dd$ORB   / dd$MP * 36
dd$STL36 <- dd$STL   / dd$MP * 36
dd$BLK36 <- dd$BLK   / dd$MP * 36
dd$TOV36 <- dd$TOV   / dd$MP * 36
dd$P3A36 <- dd$`3PA` / dd$MP * 36   # name without a leading digit to avoid problems
dd$FTA36 <- dd$FTA   / dd$MP * 36

da_vars <- c("PTS36", "AST36", "TRB36", "ORB36", "STL36",
             "BLK36", "TOV36", "P3A36", "FTA36")

# Group variable: 3 positions (Guard / Forward / Center)
dd$Pos3 <- factor(ifelse(dd$Pos_Main %in% c("PG", "SG"), "Guard",
                  ifelse(dd$Pos_Main %in% c("SF", "PF"), "Forward", "Center")),
                  levels = c("Guard", "Forward", "Center"))
table(dd$Pos3)

nba_da <- dd[, c("Pos3", da_vars)]
rownames(nba_da) <- dd$Player


# 2. ASSUMPTIONS ---------------------------------------------------------------

## 2.1 Normality (within each group, which is what the model assumes)
for (v in da_vars) {
  for (g in levels(nba_da$Pos3)) {
    p <- shapiro.test(nba_da[nba_da$Pos3 == g, v])$p.value
    cat(v, "-", g, ": p =", signif(p, 3), "\n")
  }
}
par(mfrow = c(3, 3))
for (v in da_vars) { qqnorm(nba_da[, v], main = v); qqline(nba_da[, v]) }
par(mfrow = c(1, 1))
# Expected: normality is rejected for many variables (right skew).
# With large n, LDA is fairly robust to moderate departures: report it as a limitation.

## 2.2 Homogeneity of covariance matrices
boxM(nba_da[, da_vars], nba_da$Pos3)
# If p < 0.05 -> unequal covariances -> justifies comparing with QDA (section 5).

## 2.3 Correlations (multicollinearity)
round(cor(nba_da[, da_vars]), 2)
# TRB36 and ORB36, or PTS36 and FTA36, may be highly correlated:
# this does not affect classification, but it does affect coefficient interpretation.


# 3. MULTIGROUP LDA (3 positions) ---------------------------------------------

pos_lda <- lda(Pos3 ~ ., data = nba_da)
pos_lda

pos_lda$prior     # prior probabilities (sample proportions)
pos_lda$scaling   # coefficients of discriminant functions LD1, LD2

# Share of separation explained by each function (eigenvalues of W^-1 B)
prop_trace <- pos_lda$svd^2 / sum(pos_lda$svd^2)
prop_trace

# Interpreting the functions: correlation of each variable with LD1 and LD2
pos_pred <- predict(pos_lda)
round(cor(nba_da[, da_vars], pos_pred$x), 2)

# Players in the discriminant space
plot(pos_pred$x[, 1], pos_pred$x[, 2],
     col = c("blue", "darkgreen", "orange")[nba_da$Pos3], pch = 19,
     xlab = "LD1", ylab = "LD2", main = "Players in the discriminant space")
legend("topright", legend = levels(nba_da$Pos3),
       col = c("blue", "darkgreen", "orange"), pch = 19)
plot(pos_lda)


# 4. CLASSIFICATION AND EVALUATION ---------------------------------------------------

## 4.1 On the same sample (resubstitution) - optimistic
tab_lda <- table(Observed = nba_da$Pos3, Predicted = pos_pred$class)
tab_lda
ccr_lda <- sum(diag(tab_lda)) / sum(tab_lda)
ccr_lda
diag(prop.table(tab_lda, 1))   # CCR per group

## 4.2 Leave-one-out cross-validation (more honest)
pos_lda_cv <- lda(Pos3 ~ ., data = nba_da, CV = TRUE)
tab_lda_cv <- table(Observed = nba_da$Pos3, Predicted = pos_lda_cv$class)
tab_lda_cv
ccr_lda_cv <- sum(diag(tab_lda_cv)) / sum(tab_lda_cv)
ccr_lda_cv

## 4.3 Comparison with chance (proportional chance criterion, sum p_k^2)
pa <- sum(pos_lda$prior^2)
pa
# The model is useful if CCR is clearly above pa.

## 4.4 Press's Q (importance of the discriminant function, slide 35)
n  <- nrow(nba_da)
k  <- nlevels(nba_da$Pos3)
nc <- sum(diag(tab_lda_cv))
Q  <- (n - nc * k)^2 / (n * (k - 1))
Q
qchisq(0.95, df = k - 1)
# If Q > critical value -> discrimination is significantly better than chance.

## 4.5 Misclassified players (useful for the discussion)
mal <- nba_da$Pos3 != pos_lda_cv$class
head(data.frame(Player = rownames(nba_da)[mal],
                Observed = nba_da$Pos3[mal],
                Predicted = pos_lda_cv$class[mal],
                round(pos_lda_cv$posterior[mal, ], 2)), 15)


# 5. QDA (if Box's M rejects equal covariances) --------------------

pos_qda <- qda(Pos3 ~ ., data = nba_da)
pos_qda_cv <- qda(Pos3 ~ ., data = nba_da, CV = TRUE)
tab_qda_cv <- table(Observed = nba_da$Pos3, Predicted = pos_qda_cv$class)
tab_qda_cv
ccr_qda_cv <- sum(diag(tab_qda_cv)) / sum(tab_qda_cv)

# Final comparison (cross-validated)
data.frame(Model = c("LDA", "QDA"),
           CCR_CV = round(c(ccr_lda_cv, ccr_qda_cv), 3),
           Chance = round(pa, 3))


# 6. VARIABLE SELECTION (stepwise) ---------------------------------------

set.seed(123)
pos_step <- stepclass(nba_da[, da_vars], nba_da$Pos3,
                      method = "lda", direction = "backward", criterion = "CR")
pos_step
pos_step$process
pos_step$model
# A model with fewer variables and similar CCR is preferable (simpler).


# 7. PARTITION PLOTS LDA vs QDA ----------------------------------------------

partimat(Pos3 ~ AST36 + TRB36 + BLK36 + P3A36, data = nba_da, method = "lda")
partimat(Pos3 ~ AST36 + TRB36 + BLK36 + P3A36, data = nba_da, method = "qda")


# 8. (OPTIONAL) 5 POSITIONS ----------------------------------------------------

nba_da5 <- dd[, c("Pos_Main", da_vars)]
nba_da5$Pos_Main <- droplevels(factor(nba_da5$Pos_Main))
lda5_cv <- lda(Pos_Main ~ ., data = nba_da5, CV = TRUE)
tab5 <- table(Observed = nba_da5$Pos_Main, Predicted = lda5_cv$class)
tab5
sum(diag(tab5)) / sum(tab5)
# Errors concentrate between neighbouring positions (PG-SG, SF-PF, PF-C):
# adjacent positions have similar statistical profiles.


# 9. (OPTIONAL) VALIDATING THE K-MEANS CLUSTERS --------------------------------
# Caution: the clusters were built from these same (per-game) variables,
# so a high CCR is expected and is NOT independent evidence. It only shows
# which variables separate the clusters most.

clu_vars <- c("MP", "PTS", "AST", "TRB", "STL", "BLK", "TOV", "3PA", "FTA")
nba_clu <- as.data.frame(df_clean[, c("Cluster_KMeans", clu_vars)])
names(nba_clu) <- make.names(names(nba_clu))   # 3PA -> X3PA
clu_lda_cv <- lda(Cluster_KMeans ~ ., data = nba_clu, CV = TRUE)
tab_clu <- table(nba_clu$Cluster_KMeans, clu_lda_cv$class)
tab_clu
sum(diag(tab_clu)) / sum(tab_clu)
