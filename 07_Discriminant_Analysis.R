###############################################################
# MVA Project - NBA 2023/2024
# Part 8: Discriminant Analysis
###############################################################

library(MASS); library(biotools); library(klaR); library(readr)
set.seed(123)

if (!exists("df")) df <- read_csv("NBA_2024_per_game(26-01-2024).csv")
if (!exists("df_clean"))
  df_clean <- df[df$Tm == "TOT" |
                   !(duplicated(df$Player) | duplicated(df$Player, fromLast = TRUE)), ]
df_clean$Pos_Main <- factor(sub("-.*", "", df_clean$Pos),
                            levels = c("PG", "SG", "SF", "PF", "C"))

# ---- Data ----
dd <- as.data.frame(df_clean[df_clean$G >= 10 & df_clean$MP >= 10, ])
dd$AST36 <- dd$AST   / dd$MP * 36
dd$P3A36 <- dd$`3PA` / dd$MP * 36
dd$ORB36 <- dd$ORB   / dd$MP * 36
dd$BLK36 <- dd$BLK   / dd$MP * 36
vars4 <- c("AST36", "P3A36", "ORB36", "BLK36")
dd$Pos3 <- factor(ifelse(dd$Pos_Main %in% c("PG", "SG"), "Guard",
                  ifelse(dd$Pos_Main %in% c("SF", "PF"), "Forward", "Centre")),
                  levels = c("Guard", "Forward", "Centre"))
table(dd$Pos3)

nba4_orig <- dd[, c("Pos3", vars4)]
rownames(nba4_orig) <- dd$Player
grp  <- levels(nba4_orig$Pos3)
cols <- c(Guard = "#1f77b4", Forward = "#2ca02c", Centre = "#ff7f0e")
aggregate(. ~ Pos3, data = nba4_orig, FUN = mean)

# ---- Assumptions ----
shap_test <- function(dat) sapply(grp, function(g) sapply(vars4, function(v)
  shapiro.test(dat[dat$Pos3 == g, v])$p.value))
shap_orig <- shap_test(nba4_orig)

for (v in vars4) {
  b <- boxcox((nba4_orig[[v]] + 1) ~ nba4_orig$Pos3, plotit = FALSE)
  print(c(v, b$x[which.max(b$y)]))
}

nba4 <- nba4_orig
nba4[, c("AST36", "ORB36", "BLK36")] <- log1p(nba4[, c("AST36", "ORB36", "BLK36")])
shap4 <- shap_test(nba4)

bm <- boxM(nba4[, vars4], nba4$Pos3); bm
sd_tab <- sapply(grp, function(g) apply(nba4[nba4$Pos3 == g, vars4], 2, sd))

# Figure 8.1: Q-Q plots and boxplots
par(mfrow = c(4, 4), mar = c(2.5, 3, 1.5, 0.5))
for (dat in list(nba4_orig, nba4)) for (v in vars4) {
  z <- ave(dat[[v]], dat$Pos3, FUN = function(x) (x - mean(x)) / sd(x))
  qqnorm(z, main = v, pch = 16, cex = 0.4); qqline(z)
}
for (dat in list(nba4_orig, nba4)) for (v in vars4)
  boxplot(dat[[v]] ~ dat$Pos3, main = v, xlab = "", names = c("G", "F", "C"))
par(mfrow = c(1, 1))

# ---- LDA ----
lda4 <- lda(Pos3 ~ ., data = nba4)
prop <- lda4$svd^2 / sum(lda4$svd^2); prop
pred <- predict(lda4)
cor(nba4[, vars4], pred$x)
cent <- aggregate(pred$x, by = list(Pos3 = nba4$Pos3), FUN = mean); cent

# Figure 8.2: discriminant space
plot(pred$x, col = cols[nba4$Pos3], pch = 16, cex = 0.7,
     xlab = sprintf("LD1 (%.1f%%)", 100 * prop[1]),
     ylab = sprintf("LD2 (%.1f%%)", 100 * prop[2]))
points(cent$LD1, cent$LD2, pch = 4, cex = 2.5, lwd = 3, col = cols)
legend("topright", grp, col = cols, pch = 16, bty = "n")

# ---- Classification ----
lda4_cv <- lda(Pos3 ~ ., data = nba4, CV = TRUE)
tab_cv  <- table(Observed = nba4$Pos3, Predicted = lda4_cv$class)
addmargins(tab_cv)                                   # Table 8.2
diag(prop.table(tab_cv, 1))                          # sensitivity
diag(prop.table(tab_cv, 2))                          # precision
sum(diag(tab_cv)) / sum(tab_cv)                      # CCR with CV
mean(pred$class == nba4$Pos3)                        # CCR without CV
sum(lda4$prior^2)                                    # proportional chance

n <- nrow(nba4); k <- 3; nc <- sum(diag(tab_cv))
Q <- (n - nc * k)^2 / (n * (k - 1)); c(Q, qchisq(0.95, k - 1))

mal <- nba4$Pos3 != lda4_cv$class
head(data.frame(Observed = nba4$Pos3, Predicted = lda4_cv$class,
                round(lda4_cv$posterior, 2))[mal, ][order(-apply(lda4_cv$posterior[mal, ], 1, max)), ], 10)

# Stepwise
stepclass(nba4[, vars4], nba4$Pos3, method = "lda", direction = "forward", criterion = "CR")

# ---- Appendix E ----
# Figure E1: histograms by position (original and transformed)
par(mfrow = c(2, 4), mar = c(3, 3, 2, 0.5))
for (dat in list(nba4_orig, nba4)) for (v in vars4) {
  br <- pretty(dat[[v]], 20)
  hist(dat[dat$Pos3 == "Guard", v], breaks = br, freq = FALSE, main = v, xlab = "",
       col = adjustcolor(cols[1], 0.4), border = "white")
  for (g in grp[2:3]) hist(dat[dat$Pos3 == g, v], breaks = br, freq = FALSE, add = TRUE,
                           col = adjustcolor(cols[g], 0.4), border = "white")
}
par(mfrow = c(1, 1))

# Table E1: Shapiro-Wilk p-values
round(cbind(shap_orig, shap4), 3)

# Table E2: SD ratio to Guards and log-determinants
rbind(round(sd_tab / sd_tab[, "Guard"], 2), logDet = round(bm$logDet[grp], 2))

# Figure E2: LD1 scores by position
ldahist(pred$x[, 1], g = nba4$Pos3, type = "both")
