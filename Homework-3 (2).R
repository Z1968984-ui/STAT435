# ********** HOMEWORK 3 **********

##### PROBLEM 3.1

# Part (a)

setwd("/Users/aakashkarajgikar/Downloads/data")

movies <- read.csv("movies.csv")

# Directory the file is in: "OneDrive/Applied Regression Analysis (STAT-435) Files/arm3edata/movies.csv"

# Fit the multiple linear regression model
model_3.1 <- lm(Box ~ Rate + User + Meta, data = movies)

# View the coefficient estimates and summary output
summary(model_3.1)

# Part (b)

# The work for part (b) is written in LaTeX.

# Part (c)

# Work for part (c) is also written in LaTeX.

##### Problem 3.3

# All done inside of LaTeX 

##### Problem 3.5

model_3.1 <- lm(Box ~ Rate + User + Meta, data = movies)
summary(model_3.1)

confint(model_3.1, level = 0.95)

##### Problem 3.7

movies <- read.csv("movies.csv")
mls_data <- data.frame(
  Attendance = c(31.6, 21.3, 16.0, 14.8, 14.3, 13.9, 13.3, 12.3, 11.2, 10.4, 9.1, 7.8),
  Population = c(9.5, 5.2, 3.8, 4.7, 2.5, 3.1, 2.8, 2.3, 1.8, 2.1, 1.6, 1.2),
  Teams      = c(5, 3, 2, 3, 1, 2, 2, 1, 1, 2, 1, 1),
  Temperature = c(52, 55, 68, 50, 72, 60, 65, 58, 70, 53, 67, 74)
)

# Fit the multiple linear regression model
model_3.7 <- lm(Attendance ~ Population + Teams + Temperature, data = mls_data)
summary(model_3.7)

