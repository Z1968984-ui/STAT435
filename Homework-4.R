# rm(list = ls())

# ****************************** PROBLEM 4.1 ******************************

# Load the data
data <- read.csv("nyjuice.csv")

# Part a: Scatterplot with Quadratic Line
plot(data$Day, data$Cases, main="Orange Juice Demand vs. Day", xlab="Day", ylab="Cases")

# Fit a quadratic model for the line
quad_fit <- lm(Cases ~ Day + I(Day^2), data=data)

model <- lm(Cases ~ Day + I(Day^2), data=data)

# Draw the plot
plot(data$Day, data$Cases, main="Orange Juice Demand", xlab="Day", ylab="Cases")

# Fit the model with a totally new name
juice_model <- lm(Cases ~ Day + I(Day^2), data=data)

# Extract coefficients
beta0 <- coef(juice_model)[1]
beta1 <- coef(juice_model)[2]
beta2 <- coef(juice_model)[3]

# Add the line
curve(beta0 + beta1*x + beta2*x^2, add=TRUE, col="red", lwd=2)

# Add the fitted curve:
lines(sort(data$Day), fitted(quad_fit)[order(data$Day)], col="blue", lwd=2)

# Part b: Simple Linear Regression
linear_model <- lm(Cases ~ Day, data=data)
summary(linear_model)

# Part c: Quadratic Regression Model
quadratic_model <- lm(Cases ~ Day + I(Day^2), data=data)
summary(quadratic_model)

# Save the scatterplot
png("scatterplot.png", width = 800, height = 600)
plot(data$Day, data$Cases, main="Orange Juice Demand vs. Day", xlab="Day", ylab="Cases")
lines(sort(data$Day), fitted(quad_fit)[order(data$Day)], col="blue", lwd=2)
dev.off()



# ****************************** PROBLEM 4.5 ******************************

# Load the INTERNET dataset
internet <- read.csv("internet.csv")

# Generate log-log plot
png("log_log_plot.png", width=600, height=450)
plot(log(internet$Gdp), log(internet$Int),
     xlab = "log(GDP per capita)", ylab = "log(Internet Users %)",
     main = "log(Int) vs log(Gdp)", pch = 16, col = "blue")
abline(lm(log(Int) ~ log(Gdp), data = internet), col = "red", lwd = 2)
dev.off()

# Fit log-log model
model_log <- lm(log(Int) ~ log(Gdp), data = internet)
summary(model_log)



# ****************************** PROBLEM 4.7 ******************************

homes6 = read.csv("homes6.csv")

# Fit full multiple linear regression model:
model_4.7 <- lm(Price ~ Floor + Lot + Bath + Bed + Age + Gar + DAc + DEd + DHa, data = homes6)

# Display model summary
summary(model_4.7)

# ****************************** PROBLEM 4.11 ******************************

# Load dataset and fit full model from 4.7
homes6 <- read.csv("homes6.csv")
model_full <- lm(Price ~ Floor + Lot + Bath + Bed + Age + Gar + DAc + DEd + DHa, data = homes6)

# Parts a & b: Specify & Fit Reduced Model
# Drop non-significant predictors from 4.7: Bath, Bed, Age, Gar
model_reduced <- lm(Price ~ Floor + Lot + DAc + DEd + DHa, data = homes6)

# Part c: Obtain Summary Statistics
# Sample size, R^2, Adjusted R^2, and Residual Standard Error (s)
summary(model_reduced)

# Parts d & e: Partial F-Test (ANOVA)
# Comparing the reduced model against the full model to test H0: beta_Bath = beta_Bed = beta_Age = beta_Gar = 0
anova(model_reduced, model_full)

# *********************** PROBLEM 4.15: Model Diagnostics ***************************

# Generate standard 4-panel diagnostic plots for full model (model_4.7)
png("residual_plots.png", width = 800, height = 600)
par(mfrow = c(2, 2))
plot(model_4.7)
dev.off()

# Reset display settings back to single panel layout
par(mfrow = c(1, 1))
