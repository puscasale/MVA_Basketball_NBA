###############################################################
# MVA Project - NBA 2023/2024
# Part 8: Discriminant Analysis
# Question: can a player's statistics predict his position?
# Requires df_clean (Part 1: 533 players, duplicates removed).
#
# 4 variables per 36 minutes (AST36, P3A36, ORB36, BLK36), 3 groups, LDA.
#
# Outputs used in the report (section 8 and Appendix E):
#   Main text  - Figure 1  within-group Q-Q plots and boxplots, original vs transformed
#                Figure 2  players in the discriminant space (LD1 vs LD2)
#                Table 1   cross-classification table (leave-one-out CV)
#   Appendix E - Table E1  Shapiro-Wilk p-values, original vs transformed
#                Figure E1 Box-Cox profile log-likelihood
#                Table E2  SD ratio to Guards and log-determinants
#                Figure E2 misclassified players in the discriminant space
###############################################################

library(MASS)       # lda, boxcox
library(biotools)   # boxM
library(klaR)       # stepclass


# ------------------------------------------------------------
# 0. Primary position (same criterion as in the MCA)
# ------------------------------------------------------------
# FALSE = first listed position (SG-PG -> SG), used for the results in the
# report. If the MCA uses assign_by_games <- TRUE, set it to TRUE here too
# and update the numbers of the report.
assign_by_games <- FALSE

if (!exists("df")) {
  library(readr)
  df <- read_csv("NBA_2024_per_game(26-01-2024).csv")
}
if (!exists("df_clean")) {
  df_clean <- df[df$Tm == "TOT" |
                   !(duplicated(df$Player) | duplicated(df$Player, fromLast = TRUE)), ]
}

pos <- as.character(df_clean$Pos)
if (assign_by_games) {
  for (i in which(grepl("-", pos))) {
    rows <- df[df$Player == df_clean$Player[i] & df$Tm != "TOT", ]
    if (nrow(rows) > 0) pos[i] <- as.character(rows$Pos[which.max(rows$G)])
  }
}
df_clean$Pos_Main <- factor(sub("-.*", "", pos),
                            levels = c("PG", "SG", "SF", "PF", "C"))


# ------------------------------------------------------------
# 1. DATA
# ------------------------------------------------------------
# Players with reliable per-game averages: at least 10 games and 10 minutes
dd <- as.data.frame(df_clean[df_clean$G >= 10 & df_clean$MP >= 10, ])
nrow(dd)                                         # 366

# Per-36-minute statistics (removes the effect of playing time)
dd$AST36 <- dd$AST   / dd$MP * 36
dd$P3A36 <- dd$`3PA` / dd$MP * 36
dd$ORB36 <- dd$ORB   / dd$MP * 36
dd$BLK36 <- dd$BLK   / dd$MP * 36
vars4 <- c("AST36", "P3A36", "ORB36", "BLK36")

# 3 groups
dd$Pos3 <- factor(ifelse(dd$Pos_Main %in% c("PG", "SG"), "Guard",
                  ifelse(dd$Pos_Main %in% c("SF", "PF"), "Forward", "Centre")),
                  levels = c("Guard", "Forward", "Centre"))
table(dd$Pos3)                                   # 147 / 150 / 69

nba4_orig <- dd[, c("Pos3", vars4)]              # original scale
rownames(nba4_orig) <- dd$Player
grp <- levels(nba4_orig$Pos3)

# Group means quoted in the text (Centres 3.50 ORB36, 1.63 BLK36;
# Guards 4.95 AST36, 6.17 P3A36)
round(aggregate(. ~ Pos3, data = nba4_orig, FUN = mean)[, -1], 2)


# ------------------------------------------------------------
# 2. ASSUMPTIONS
# ------------------------------------------------------------

## 2.1 Normality of the original variables (Shapiro-Wilk per group)
shap_test <- function(dat) sapply(grp, function(g) sapply(vars4, function(v)
  shapiro.test(dat[dat$Pos3 == g, v])$p.value))
shap_orig <- shap_test(nba4_orig)
sum(shap_orig < 0.05)                            # 10 of 12 rejected

## 2.2 Box-Cox: which transformation? (CI contains 0 -> log)
bc_one <- function(v) {
  d <- data.frame(y = nba4_orig[[v]] + 1, Pos3 = nba4_orig$Pos3)
  b <- boxcox(y ~ Pos3, data = d, lambda = seq(-2, 2, 0.01), plotit = FALSE)
  ci <- range(b$x[b$y > max(b$y) - qchisq(0.95, 1) / 2])
  round(c(lambda = b$x[which.max(b$y)], CI_low = ci[1], CI_high = ci[2]), 2)
}
t(sapply(vars4, bc_one))                         # lambda between -0.8 and -0.2
# P3A36 (lambda ~ 0.8) is not transformed: already normal for Guards and
# Forwards, and the many Centres with zero attempts cannot be normalised.

## 2.3 log(x + 1) transformation and Shapiro-Wilk again
log_vars <- c("AST36", "ORB36", "BLK36")
nba4 <- nba4_orig
nba4[, log_vars] <- log1p(nba4[, log_vars])
shap4 <- shap_test(nba4)
sum(shap4 < 0.05)                                # 6 of 12 rejected

## 2.4 Homogeneity of covariance matrices
bm <- boxM(nba4[, vars4], nba4$Pos3)
bm                                               # chi2 = 59.71, df = 20, p < 0.001
sd_tab <- sapply(grp, function(g) apply(nba4[nba4$Pos3 == g, vars4], 2, sd))


# ------------------------------------------------------------
# FIGURE 1: within-group Q-Q plots (rows 1-2) and boxplots (rows 3-4),
#           original vs transformed variables
# ------------------------------------------------------------
labs <- c(AST36 = "log(AST36+1)", P3A36 = "P3A36 (not transformed)",
          ORB36 = "log(ORB36+1)", BLK36 = "log(BLK36+1)")
std_in_group <- function(dat, v)
  ave(dat[[v]], dat$Pos3, FUN = function(x) (x - mean(x)) / sd(x))

op <- par(mfrow = c(4, 4), mar = c(2.5, 3, 1.5, 0.5), mgp = c(1.6, 0.5, 0),
          las = 1, oma = c(0, 2, 0, 0))
for (v in vars4) {                               # row 1: Q-Q original
  z <- std_in_group(nba4_orig, v)
  qqnorm(z, main = v, pch = 16, cex = 0.4, col = "grey40",
         xlab = "", ylab = "Sample", cex.main = 0.9)
  qqline(z, lwd = 1.5)
}
for (v in vars4) {                               # row 2: Q-Q transformed
  z <- std_in_group(nba4, v)
  qqnorm(z, main = labs[v], pch = 16, cex = 0.4, col = "grey40",
         xlab = "", ylab = "Sample", cex.main = 0.9)
  qqline(z, lwd = 1.5)
}
for (v in vars4)                                 # row 3: boxplots original
  boxplot(nba4_orig[[v]] ~ nba4_orig$Pos3, col = "grey85", xlab = "",
          ylab = v, names = c("G", "F", "C"))
for (v in vars4)                                 # row 4: boxplots transformed
  boxplot(nba4[[v]] ~ nba4$Pos3, col = "grey85", xlab = "",
          ylab = labs[v], names = c("G", "F", "C"))
mtext(c("Box. transf.", "Box. original", "Q-Q transf.", "Q-Q original"),
      side = 2, outer = TRUE, at = c(0.125, 0.375, 0.625, 0.875),
      font = 2, las = 0, cex = 0.8)
par(op)


# ------------------------------------------------------------
# 3. LDA (4 variables -> 2 discriminant functions)
# ------------------------------------------------------------
lda4 <- lda(Pos3 ~ ., data = nba4)
round(lda4$prior, 3)

# Share of separation (eigenvalues of W^-1 B): 89.6 % / 10.4 %
prop <- lda4$svd^2 / sum(lda4$svd^2)
round(prop, 3)

# Interpretation: correlation of each variable with LD1 and LD2
pred <- predict(lda4)
round(cor(nba4[, vars4], pred$x), 2)

# Group centroids
cent <- aggregate(pred$x, by = list(Pos3 = nba4$Pos3), FUN = mean)
cent


# ------------------------------------------------------------
# FIGURE 2: players in the discriminant space (crosses = centroids)
# ------------------------------------------------------------
cols <- c(Guard = "#1f77b4", Forward = "#2ca02c", Centre = "#ff7f0e")
pch3 <- c(Guard = 16, Forward = 17, Centre = 15)

op <- par(mar = c(3, 3, 0.5, 0.5), mgp = c(1.7, 0.5, 0), las = 1)
plot(pred$x[, 1], pred$x[, 2], pch = pch3[nba4$Pos3],
     col = adjustcolor(cols[nba4$Pos3], 0.6), cex = 0.7,
     xlab = sprintf("LD1 (%.1f%%)", 100 * prop[1]),
     ylab = sprintf("LD2 (%.1f%%)", 100 * prop[2]))
abline(h = 0, v = 0, col = "grey85", lty = 2)
points(cent$LD1, cent$LD2, pch = 4, cex = 2.2, lwd = 3,
       col = cols[as.character(cent$Pos3)])
text(cent$LD1, cent$LD2, grp, pos = 3, font = 2, cex = 0.8)
legend("topright", grp, pch = pch3, col = cols, bty = "n", cex = 0.8)
par(op)


# ------------------------------------------------------------
# 4. CLASSIFICATION
# ------------------------------------------------------------
# Leave-one-out cross-validation
lda4_cv <- lda(Pos3 ~ ., data = nba4, CV = TRUE)
tab_cv  <- table(Observed = nba4$Pos3, Predicted = lda4_cv$class)

# TABLE 1: cross-classification with sensitivity, precision and CCR
sens <- diag(prop.table(tab_cv, 1))
prec <- diag(prop.table(tab_cv, 2))
ccr_cv <- sum(diag(tab_cv)) / sum(tab_cv)
tab1 <- cbind(addmargins(tab_cv), Sensitivity = c(round(100 * sens, 1), NA))
tab1 <- rbind(tab1, Precision = c(round(100 * prec, 1), NA, round(100 * ccr_cv, 1)))
tab1                                             # last cell = CCR (72.4 %)

# Without CV (to check overfitting): 73.8 %
round(100 * mean(pred$class == nba4$Pos3), 1)

# Proportional chance criterion: 36.5 %
round(100 * sum(lda4$prior^2), 1)

# Q statistic (importance of the discriminant function)
n <- nrow(nba4); k <- nlevels(nba4$Pos3); nc <- sum(diag(tab_cv))
Q <- (n - nc * k)^2 / (n * (k - 1))
round(c(Q = Q, critical = qchisq(0.95, k - 1)), 2)   # 251.42 > 5.99

# Most confident misclassifications (hybrid players quoted in the text)
mal  <- nba4$Pos3 != lda4_cv$class
conf <- apply(lda4_cv$posterior, 1, max)
mis  <- data.frame(Observed = nba4$Pos3, Predicted = lda4_cv$class,
                   round(lda4_cv$posterior, 2))[mal, ]
head(mis[order(-conf[mal]), ], 10)


# ------------------------------------------------------------
# 5. FORWARD STEPWISE SELECTION
# ------------------------------------------------------------
# ORB36 alone reaches 67.5 %; no other variable improves the rate by 5 %
set.seed(123)
pos_step <- stepclass(nba4[, vars4], nba4$Pos3, method = "lda",
                      direction = "forward", criterion = "CR")
pos_step


###############################################################
# APPENDIX E
###############################################################

# ------------------------------------------------------------
# TABLE E1: Shapiro-Wilk p-values by position, original vs transformed
# ------------------------------------------------------------
fmt_p <- function(p) ifelse(p < 0.001, "<0.001*",
                     ifelse(p < 0.05, paste0(sprintf("%.3f", p), "*"), sprintf("%.3f", p)))
tabE1 <- data.frame(Variable = vars4,
                    matrix(fmt_p(shap_orig), ncol = 3),
                    matrix(fmt_p(shap4),     ncol = 3))
names(tabE1) <- c("Variable", paste(grp, "(orig.)"), paste(grp, "(transf.)"))
tabE1                                            # * = normality rejected


# ------------------------------------------------------------
# FIGURE E1: Box-Cox profile log-likelihood (red line = lambda 0 = log)
# ------------------------------------------------------------
op <- par(mfrow = c(1, 4), mar = c(3, 3, 3, 0.5), mgp = c(1.6, 0.5, 0))
for (v in vars4) {
  d <- data.frame(y = nba4_orig[[v]] + 1, Pos3 = nba4_orig$Pos3)
  b <- boxcox(y ~ Pos3, data = d, lambda = seq(-2, 2, 0.01))
  title(sprintf("%s (lambda = %.2f)", v, b$x[which.max(b$y)]),
        cex.main = 0.9, line = 1.2)
  abline(v = 0, col = "red", lty = 2)
}
par(op)


# ------------------------------------------------------------
# TABLE E2: SD ratio to Guards and log-determinants (transformed variables)
# ------------------------------------------------------------
tabE2 <- rbind(round(sd_tab / sd_tab[, "Guard"], 2),
               logDet = round(bm$logDet[grp], 2))
tabE2                                            # BLK36 Centres = 1.58


# ------------------------------------------------------------
# FIGURE E2: misclassified players in the discriminant space
#            (coloured by observed position, 8 most confident errors named)
# ------------------------------------------------------------
op <- par(mar = c(3, 3, 0.5, 0.5), mgp = c(1.7, 0.5, 0), las = 1)
plot(pred$x[, 1], pred$x[, 2], col = "grey85", pch = 16, cex = 0.6,
     xlab = sprintf("LD1 (%.1f%%)", 100 * prop[1]),
     ylab = sprintf("LD2 (%.1f%%)", 100 * prop[2]))
points(pred$x[mal, 1], pred$x[mal, 2], col = cols[nba4$Pos3[mal]],
       pch = pch3[nba4$Pos3[mal]], cex = 0.8)
top <- which(mal)[order(-conf[mal])][1:8]
text(pred$x[top, 1], pred$x[top, 2], rownames(nba4)[top], pos = 3, cex = 0.65)
legend("topright", c(grp, "Correct"), col = c(cols, "grey85"),
       pch = c(pch3, 16), bty = "n", cex = 0.8)
par(op)
