# ******** EXERCISE 2.1 ********

setwd("~/OneDrive/Desktop/data")

# 1. Load the dataset
INTERNET <- read.csv("internet.csv")

# 2. Fit the simple linear regression model
model <- lm(Int ~ Gdp, data = INTERNET)
summary(model)

# 3. Predict for GDP = 20 ($20,000)
predict(model, newdata = data.frame(Gdp = 20))

# 4. Plot the scatterplot and regression line
plot(INTERNET$Gdp, INTERNET$Int,
     xlab = "GDP per capita ($1000s)",
     ylab = "Internet Users (%)",
     main = "Internet Users vs. GDP per Capita")
abline(model, col = "red")







# ******** EXERCISE 2.3 ********

# 1. Input the dataset directly
Midterm <- c(95, 90, 85, 85, 80, 75)
Final   <- c(91, 94, 88, 70, 82, 67)
df <- data.frame(Midterm, Final)

# 2. Fit the given simple linear regression model
model_23 <- lm(Final ~ Midterm, data = df)

# Print model summary (coefficients, std errors, etc.)
summary(model_23)

# Part a: Fitted values (y_hat)
y_hat <- fitted(model_23)
cat("(a) Fitted values:\n")
print(y_hat)

# Part b: Residuals (e_hat = y - y_hat)
res <- residuals(model_23)
cat("\n(b) Residuals:\n")
print(res)

# Part c: Residual Sum of Squares (RSS)
RSS <- sum(res^2)
cat("\n(c) Residual Sum of Squares (RSS):", RSS, "\n")

# Part d: Residual Standard Error (s)
df_residual <- df.residual(model_23) # n - 2 = 4
s <- sqrt(RSS / df_residual)
cat("\n(d) Residual Standard Error (s):", s, "\n")

# Part e: Mean Final Score & Differences (y_i - mean(y))
m_Final <- mean(Final)
diff_y <- Final - m_Final
cat("\n(e) Mean Final Score:", m_Final, "\n")
cat("Differences (Final - m_Final):\n")
print(diff_y)

# Part f: Total Sum of Squares (TSS)
TSS <- sum(diff_y^2)
cat("\n(f) Total Sum of Squares (TSS):", TSS, "\n")

# Part g: Coefficient of Determination (R^2)
R2 <- 1 - (RSS / TSS)
cat("\n(g) R-squared (R^2):", R2, "\n")







# ******** EXERCISE 2.7 ********

setwd("~/OneDrive/Desktop/data")
ELECTRICITY <- read.csv("electricity.csv")

# Part a: Variables and Initial Expectation
# Predictor (X): GDP (in billion $)
# Response (Y): ELEC (electricity consumption in billion kWh)
# We expect beta_1 > 0 (positive relationship).

# Part b: Initial Scatterplot and Regression Line (All 30 Countries)
model_full <- lm(Elec ~ Gdp, data = ELECTRICITY)

plot(ELECTRICITY$Gdp, ELECTRICITY$Elec,
     xlab = "GDP (Billion $)",
     ylab = "Electricity Consumption (Billion kWh)",
     main = "Electricity Consumption vs. GDP (Full Data)")
abline(model_full, col = "red", lwd = 2)

# Part c: Identify Top 2 GDP Countries & Fit Model for Remaining 28
# Identify the two highest GDP values (USA and China)
top2_countries <- ELECTRICITY[order(-ELECTRICITY$Gdp), ][1:2, ]
cat("Top 2 GDP countries removed:\n")
print(top2_countries)

# Subset dataset to remove top 2 GDP countries
elec_sub <- subset(ELECTRICITY, Gdp < min(top2_countries$Gdp))

# Scatterplot and fitted line for remaining 28 countries
model_sub <- lm(Elec ~ Gdp, data = elec_sub)

plot(elec_sub$Gdp, elec_sub$Elec,
     xlab = "GDP (Billion $)",
     ylab = "Electricity Consumption (Billion kWh)",
     main = "Electricity Consumption vs. GDP (28 Countries)")
abline(model_sub, col = "blue", lwd = 2)

# Part d: Hypothesis Test for the 28 Countries (H0: beta_1 = 0)
summary(model_sub)

# Part e: Identify Outliers Relative to Dominant Pattern
# Calculate standardized residuals to find high/low consumption outliers
elec_sub$residuals <- residuals(model_sub)
elec_sub$fitted <- fitted(model_sub)

# Display sorted observations by residual size to spot extreme values
head(elec_sub[order(-elec_sub$residuals), c("Country", "Gdp", "Elec", "residuals")], 3) # High
head(elec_sub[order(elec_sub$residuals), c("Country", "Gdp", "Elec", "residuals")], 3)  # Low







# ******** EXERCISE 2.9 ********

# Part a: Create Transformed Response Variable (Cgphm)
CARS2$Cgphm <- 100 / CARS2$Cmpg

# Check sample mean (Homework requirement: mean should be ~ 4.613)
mean(CARS2$Cgphm)

# Part b: Model 1 (Eng) vs. Model 2 (Vol) Comparison
# Fit both simple linear regression models
model_eng <- lm(Cgphm ~ Eng, data = CARS2)
model_vol <- lm(Cgphm ~ Vol, data = CARS2)

# 1. Three Numerical Methods:
# Method 1: Model Summaries (Coefficients, t-stats, p-values)
summary(model_eng)
summary(model_vol)

# Method 2: Coefficient of Determination (R-squared)
cat("R^2 for Eng Model:", summary(model_eng)$r.squared, "\n")
cat("R^2 for Vol Model:", summary(model_vol)$r.squared, "\n\n")

# Method 3: Residual Standard Error (s)
cat("s for Eng Model:", summary(model_eng)$sigma, "\n")
cat("s for Vol Model:", summary(model_vol)$sigma, "\n\n")

# 2. One Graphical Method: Scatterplots with Fitted Regression Lines
par(mfrow = c(1, 2)) # Side-by-side plots

plot(CARS2$Eng, CARS2$Cgphm,
     xlab = "Engine Size in Liters (Eng)",
     ylab = "City GPHM (Cgphm)",
     main = "Cgphm vs. Eng",
     pch = 16, col = "darkblue")
abline(model_eng, col = "red", lwd = 2)

plot(CARS2$Vol, CARS2$Cgphm,
     xlab = "Interior Volume (Vol)",
     ylab = "City GPHM (Cgphm)",
     main = "Cgphm vs. Vol",
     pch = 16, col = "darkgreen")
abline(model_vol, col = "red", lwd = 2)

par(mfrow = c(1, 1)) # Reset plot layout



# Open PNG graphics device
png("~/Desktop/exercise2_9_plots.png", width = 800, height = 400)

# Set side-by-side layout
par(mfrow = c(1, 2))

# Plot 1: Cgphm vs Eng
plot(CARS2$Eng, CARS2$Cgphm,
     xlab = "Engine Size in Liters (Eng)",
     ylab = "City GPHM (Cgphm)",
     main = "Cgphm vs. Eng",
     pch = 16, col = "darkblue")
abline(model_eng, col = "red", lwd = 2)

# Plot 2: Cgphm vs Vol
plot(CARS2$Vol, CARS2$Cgphm,
     xlab = "Interior Volume (Vol)",
     ylab = "City GPHM (Cgphm)",
     main = "Cgphm vs. Vol",
     pch = 16, col = "darkgreen")
abline(model_vol, col = "red", lwd = 2)

# Close and save the device
dev.off()



# Part c: Residual Standard Error (s) & Predictive Ability
# Standard error for the recommended model (Engine Size model)
s_eng <- summary(model_eng)$sigma
cat("Residual Standard Error (s) for Eng Model:", s_eng, "\n")







# ******** EXERCISE 2.17 ********
# CARS2 Data - Model with Eng Predictor

setwd("~/OneDrive/Desktop/data")

CARS2 <- read.csv("cars2.csv")
CARS2$Cgphm <- 100 / CARS2$Cmpg

# Fit model: Cgphm ~ Eng
model_eng <- lm(Cgphm ~ Eng, data = CARS2)
summary_eng <- summary(model_eng)

# Part a: 95% Confidence Interval for Slope (beta_1)
confint(model_eng, "Eng", level = 0.95)

# Parts b and c: R verification using predict()
new_data <- data.frame(Eng = 3)

# Part b: 95% Confidence Interval for mean Cgphm when Eng = 3
predict(model_eng, new_data, interval = "confidence", level = 0.95)

# Part c: 95% Prediction Interval for individual Cgphm when Eng = 3
predict(model_eng, new_data, interval = "prediction", level = 0.95)