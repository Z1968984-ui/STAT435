# ****************************** PROBLEM 5.1 ******************************

# Load the dataset 
collgpa <- read.csv("collgpa.csv")

# --- Part (a): First-order model & studentized residual LOESS plots ---
model_51a <- lm(Gpa ~ Verb + Math, data = collgpa)
summary(model_51a)

stud_res_a <- rstudent(model_51a)

plot(collgpa$Verb, stud_res_a,
     xlab = "Verbal Score (Percentile)",
     ylab = "Studentized Residuals",
     main = "Part (a): Studentized Residuals vs. Verb",
     pch = 16)
abline(h = 0, lty = 2)
lines(lowess(collgpa$Verb, stud_res_a), col = "blue", lwd = 2)

plot(collgpa$Math, stud_res_a,
     xlab = "Math Score (Percentile)",
     ylab = "Studentized Residuals",
     main = "Part (a): Studentized Residuals vs. Math",
     pch = 16)
abline(h = 0, lty = 2)
lines(lowess(collgpa$Math, stud_res_a), col = "red", lwd = 2)


# --- Part (b): Full quadratic model & diagnostics ---
model_51b <- lm(Gpa ~ Verb + Math + Verb:Math + I(Verb^2) + I(Math^2), data = collgpa)
summary(model_51b)

stud_res_b <- rstudent(model_51b)
leverages_b <- hatvalues(model_51b)
cooks_b <- cooks.distance(model_51b)

fitted_b <- fitted(model_51b)
std_fitted_b <- (fitted_b - mean(fitted_b)) / sd(fitted_b)

plot(std_fitted_b, stud_res_b,
     xlab = "Standardized Predicted Values",
     ylab = "Studentized Residuals",
     main = "Part (b): Studentized Residuals vs. Standardized Predicted Values",
     pch = 16)
abline(h = 0, lty = 2)


# --- Part (c): Variance Inflation Factors (VIFs) ---
# Standard formula VIF_j = 1 / (1 - R_j^2) - no extra packages! 
X_51b <- model.matrix(model_51b)[, -1]
vifs_51b <- sapply(1:ncol(X_51b), function(j) {
  1 / (1 - summary(lm(X_51b[, j] ~ X_51b[, -j]))$r.squared)
})
names(vifs_51b) <- colnames(X_51b)
vifs_51b


# --- Part (d): Studentized residuals vs. ID (Outlier check) ---
plot(collgpa$ID, stud_res_b,
     xlab = "Student ID",
     ylab = "Studentized Residuals",
     main = "Part (d): Studentized Residuals vs. ID",
     pch = 16)
abline(h = c(-3, -2, 0, 2, 3), lty = c(3, 2, 1, 2, 3), col = c("red", "blue", "black", "blue", "red"))

# Identify any student with |studentized residual| > 2 or > 3
which(abs(stud_res_b) > 2)


# --- Part (e): Leverages vs. ID (High-leverage check) ---
n <- nrow(collgpa)
k <- 5 # number of predictor terms in model_51b
lev_cutoff_2 <- 2 * (k + 1) / n  # 2*(p)/n = 12/40 = 0.30
lev_cutoff_3 <- 3 * (k + 1) / n  # 3*(p)/n = 18/40 = 0.45

plot(collgpa$ID, leverages_b,
     xlab = "Student ID",
     ylab = "Leverage (h_ii)",
     main = "Part (e): Leverages vs. ID",
     pch = 16)
abline(h = c(lev_cutoff_2, lev_cutoff_3), lty = c(2, 3), col = c("blue", "red"))

# Identify students exceeding leverage cutoffs & refit without highest-leverage student
which(leverages_b > lev_cutoff_2)
which(leverages_b > lev_cutoff_3)

max_lev_id <- which.max(leverages_b)
max_lev_id
leverages_b[max_lev_id]

model_51e_no_lev <- lm(Gpa ~ Verb + Math + Verb:Math + I(Verb^2) + I(Math^2),
                       data = collgpa[-max_lev_id, ])
summary(model_51e_no_lev)

# Compare percentage change in parameter estimates when excluding highest-leverage student
pct_change_lev <- 100 * (coef(model_51e_no_lev) - coef(model_51b)) / abs(coef(model_51b))
pct_change_lev


# --- Part (f): Cook's distances vs. ID (Influential point check) ---
plot(collgpa$ID, cooks_b,
     xlab = "Student ID",
     ylab = "Cook's Distance",
     main = "Part (f): Cook's Distance vs. ID",
     pch = 16)
abline(h = c(4 / n, 0.5), lty = c(2, 3), col = c("blue", "red"))

# Identify student with highest Cook's distance & inspect their studentized residual and leverage
max_cook_id <- which.max(cooks_b)
max_cook_id
cooks_b[max_cook_id]
stud_res_b[max_cook_id]
leverages_b[max_cook_id]

# Refit without highest Cook's distance student (if investigating further)
model_51f_no_cook <- lm(Gpa ~ Verb + Math + Verb:Math + I(Verb^2) + I(Math^2),
                        data = collgpa[-max_cook_id, ])
summary(model_51f_no_cook)



# ****************************** PROBLEM 5.5 ******************************

# Load the dataset (use "ADSALES.csv" if your file name is uppercase)
adsales <- read.csv("adsales.csv")

# Part (a): Scatterplot of Sales vs. Ads
plot(adsales$Ads, adsales$Sales,
     xlab = "Advertising Expenditure (Ads)",
     ylab = "Product Sales (Sales)",
     main = "Sales vs. Advertising Expenditure",
     pch = 16)

# Part (b): Simple linear regression of Sales on Ads & store residuals
model_55b <- lm(Sales ~ Ads, data = adsales)
summary(model_55b)
res_55b <- residuals(model_55b)

# Part (c): Time-series plot of residuals vs. Time connected with lines
plot(adsales$Time, res_55b,
     type = "b", # plots both points and connecting lines
     xlab = "Time Period (Quarter)",
     ylab = "Residuals",
     main = "Residuals vs. Time",
     pch = 16)
abline(h = 0, lty = 2)

# Part (d): Sample first-order autocorrelation of the residuals (r_hat)
n <- length(res_55b)
r_hat <- sum(res_55b[1:(n - 1)] * res_55b[2:n]) / sum(res_55b^2)
r_hat



# ****************************** PROBLEM 5.7 ******************************

# Load the dataset (adjust filename case to "RESCALE.csv" if needed)
rescale <- read.csv("rescale.csv")

# --- Part (a): Quadratic model with uncentered X ---
model_57a <- lm(Y ~ X + I(X^2), data = rescale)
summary(model_57a)

# --- Part (c): VIFs for X and X^2 ---
X_57a <- model.matrix(model_57a)[, -1]
vifs_57a <- sapply(1:ncol(X_57a), function(j) {
  1 / (1 - summary(lm(X_57a[, j] ~ X_57a[, -j]))$r.squared)
})
names(vifs_57a) <- colnames(X_57a)
vifs_57a

# --- Part (d): Standardize X to Z = (X - m_X) / s_X and refit quadratic model ---
rescale$Z <- (rescale$X - mean(rescale$X)) / sd(rescale$X)

# Check that mean of Z is 0 and SD of Z is 1
mean(rescale$Z)
sd(rescale$Z)

model_57d <- lm(Y ~ Z + I(Z^2), data = rescale)
summary(model_57d)

# --- Part (e): VIFs for Z and Z^2 ---
X_57d <- model.matrix(model_57d)[, -1]
vifs_57d <- sapply(1:ncol(X_57d), function(j) {
  1 / (1 - summary(lm(X_57d[, j] ~ X_57d[, -j]))$r.squared)
})
names(vifs_57d) <- colnames(X_57d)
vifs_57d

# --- Part (f): Compare predicted values Y_hat from parts (a) and (d) ---
yhat_57a <- fitted(model_57a)
yhat_57d <- fitted(model_57d)

# Check maximum absolute difference and display first few pairs
max(abs(yhat_57a - yhat_57d))
head(cbind(Y_hat_part_a = yhat_57a, Y_hat_part_d = yhat_57d))



# ****************************** PROBLEM 5.11 ******************************

# Load the dataset (adjust filename case to "UBS.csv" if needed)
ubs <- read.csv("ubs.csv")

# Inspect column names to verify exact capitalization (e.g., D_As vs DAs, Region)
names(ubs)

# --- Part (a): Scatterplot matrix with different plotting symbols by Region ---
ubs$Region_fac <- as.factor(ubs$Region)
pairs(ubs[, c("Wage", "Bread", "Rice", "Vac", "Bigmac")],
      pch = c(15, 16, 17, 18)[ubs$Region_fac],
      col = c("black", "red", "blue", "darkgreen")[ubs$Region_fac],
      main = "Part (a): Scatterplot Matrix by Region")

# --- Part (b): Additive multiple regression model & studentized residual plot ---
# Note: If indicator columns are named D_As, D_Em, D_Sa in your CSV, adjust names below
model_511b <- lm(Bigmac ~ DAs + DEm + DSa + Wage + Bread + Rice + Vac, data = ubs)
summary(model_511b)

stud_res_511b <- rstudent(model_511b)
plot(ubs$Bread, stud_res_511b,
     xlab = "Bread (log minutes)",
     ylab = "Studentized Residuals",
     main = "Part (b): Studentized Residuals vs. Bread",
     pch = 16)
abline(h = 0, lty = 2)
lines(lowess(ubs$Bread, stud_res_511b), col = "blue", lwd = 2)

# --- Part (c): Full interaction model (7 main effects + 12 interactions) ---
model_511c <- lm(Bigmac ~ DAs + DEm + DSa + Wage + Bread + Rice + Vac +
                   DAs:Wage + DAs:Bread + DAs:Rice + DAs:Vac +
                   DEm:Wage + DEm:Bread + DEm:Rice + DEm:Vac +
                   DSa:Wage + DSa:Bread + DSa:Rice + DSa:Vac,
                 data = ubs)
summary(model_511c)

# Sort interaction p-values from largest to smallest to identify top 3
pvals_511c <- summary(model_511c)$coefficients[9:20, 4]
sort(pvals_511c, decreasing = TRUE)

# --- Part (d): Nested F-test removing DEm:Wage, DEm:Rice, and DSa:Wage ---
model_511d_red <- lm(Bigmac ~ DAs + DEm + DSa + Wage + Bread + Rice + Vac +
                       DAs:Wage + DAs:Bread + DAs:Rice + DAs:Vac +
                       DEm:Bread + DEm:Vac +
                       DSa:Bread + DSa:Rice + DSa:Vac,
                     data = ubs)
anova(model_511d_red, model_511c)

# --- Part (e): Nested F-test removing DAs:Wage, DSa:Rice, and DSa:Vac ---
model_511e_red <- lm(Bigmac ~ DAs + DEm + DSa + Wage + Bread + Rice + Vac +
                       DAs:Bread + DAs:Rice + DAs:Vac +
                       DEm:Bread + DEm:Vac +
                       DSa:Bread,
                     data = ubs)
anova(model_511e_red, model_511d_red)

# --- Part (f): Inspect individual t-test in reduced model from part (e) ---
summary(model_511e_red)

# --- Part (g): Final model (removing DEm:Bread) & studentized residual plot ---
model_511g <- lm(Bigmac ~ DAs + DEm + DSa + Wage + Bread + Rice + Vac +
                   DAs:Bread + DAs:Rice + DAs:Vac +
                   DEm:Vac +
                   DSa:Bread,
                 data = ubs)
summary(model_511g)

stud_res_511g <- rstudent(model_511g)
plot(ubs$Bread, stud_res_511g,
     xlab = "Bread (log minutes)",
     ylab = "Studentized Residuals",
     main = "Part (g): Studentized Residuals vs. Bread (Final Model)",
     pch = 16)
abline(h = 0, lty = 2)
lines(lowess(ubs$Bread, stud_res_511g), col = "darkgreen", lwd = 2)

# --- Part (h): Display exact coefficients for the final regression equation ---
coef(model_511g)

# --- Part (j): Predictor effect variable ("Bread effect") & 4-region line graph ---
b <- coef(model_511g)
m_Wage <- mean(ubs$Wage)
m_Rice <- mean(ubs$Rice)
m_Vac  <- mean(ubs$Vac)

ubs$Bread_effect <- b["(Intercept)"] +
  b["DAs"] * ubs$DAs +
  b["DEm"] * ubs$DEm +
  b["DSa"] * ubs$DSa +
  b["Wage"] * m_Wage +
  b["Bread"] * ubs$Bread +
  b["Rice"] * m_Rice +
  b["Vac"] * m_Vac +
  b["DAs:Bread"] * ubs$DAs * ubs$Bread +
  b["DAs:Rice"] * ubs$DAs * m_Rice +
  b["DAs:Vac"] * ubs$DAs * m_Vac +
  b["DEm:Vac"] * ubs$DEm * m_Vac +
  b["DSa:Bread"] * ubs$DSa * ubs$Bread

# Plot Bread effect vs. Bread with four separate lines by Region
regions <- levels(ubs$Region_fac)
cols <- c("black", "red", "blue", "darkgreen")
pchs <- c(15, 16, 17, 18)

plot(ubs$Bread, ubs$Bread_effect,
     type = "n",
     xlab = "Bread (log minutes)",
     ylab = "Bread effect (predicted log Bigmac minutes)",
     main = "Part (j): Predictor Effect Plot for Bread by Region")

for (i in seq_along(regions)) {
  sub_df <- ubs[ubs$Region_fac == regions[i], ]
  sub_df <- sub_df[order(sub_df$Bread), ]
  lines(sub_df$Bread, sub_df$Bread_effect, type = "b", col = cols[i], pch = pchs[i], lwd = 2)
}
legend("topleft", legend = regions, col = cols, pch = pchs, lwd = 2, bty = "n")