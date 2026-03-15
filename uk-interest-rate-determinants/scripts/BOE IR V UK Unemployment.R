# Load necessary packages
install.packages(c("readxl", "knitr", "xtable", "effects", "car", "AER", "broom"))

# Load required libraries
library(readxl)
library(knitr)
library(xtable)
library(effects)
library(car)
library(AER)
library(broom)

# Read the data from Excel file
data <- read_excel("Econ y2 metrics and data/Variables.xlsx")

# Ensure data is in dataframe format
data <- as.data.frame(data)

# Rename columns to remove spaces
colnames(data) <- gsub("\\s+", "_", colnames(data))

# Task 1: Simple Linear Regression Model
# Example: Predict Central Bank Interest Rate using Unemployment Rate
simple_lm <- lm(Central_Bank_Interest_Rate ~ Unemployment_Rate, data = data)

# Summary of the model
summary(simple_lm)

# Plotting the data and the regression line
plot(data$Unemployment_Rate, data$Central_Bank_Interest_Rate, 
     xlab = "Unemployment Rate", ylab = "Central Bank Interest Rate", 
     main = "Simple Linear Regression", col = "blue")
abline(simple_lm, col = "red")
# Additional plot: Residuals vs Fitted
plot(simple_lm, which = 1)

# Histogram of Unemployment Rate
hist(data$Unemployment_Rate, main = "Histogram of Unemployment Rate", xlab = "Unemployment Rate")

# Task 2: Prediction with the Linear Regression Model
# Example: Predict Central Bank Interest Rate for new data
new_data <- data.frame(Unemployment_Rate = c(5.0, 6.0, 7.0)) # New values for Unemployment Rate
predicted_values <- predict(simple_lm, newdata = new_data)
print(predicted_values)

# Task 3: Using Indicator Variables in a Regression
# Example: Creating an indicator variable for GDP Growth > 0
data$GDP_Growth_Positive <- as.integer(data$GDP_Growth > 0)
indicator_lm <- lm(Central_Bank_Interest_Rate ~ Unemployment_Rate + GDP_Growth_Positive, data = data)
summary(indicator_lm)
# Additional plot: Partial Regression Plots
plot(indicator_lm)

# Task 4: Interval Estimation
# Example: Confidence intervals for coefficients in simple linear regression
confint(simple_lm)

# Task 5: Hypothesis Test, P-Value, and Testing Linear Combination of Parameters
# Example: Test if the coefficient of Unemployment Rate is significant
# Null hypothesis: Coefficient of Unemployment Rate = 0
test_result <- summary(simple_lm)$coefficients["Unemployment_Rate", c("t value", "Pr(>|t|)")]
print(test_result)

# Task 6: The p-Value 0
# Example: Coefficient with p-value = 0
# This is not common in practice as p-values are often rounded
# However, if encountered, you may want to consider re-evaluating the model or the hypothesis

# Task 7: Prediction, R-squared, and Modelling
# Example: R-squared value for simple linear regression
rsquared <- summary(simple_lm)$r.squared
print(rsquared)

# Task 8: Linear-Log Models
# Example: Log-linear regression model
log_lm <- lm(log(Central_Bank_Interest_Rate) ~ Unemployment_Rate, data = data)
summary(log_lm)
# Additional plot: Residuals vs Fitted
plot(log_lm, which = 1)

# Histogram of Residuals
hist(residuals(log_lm), main = "Histogram of Residuals", xlab = "Residuals")

# Task 9: Polynomial Models
# Example: Quadratic regression model
poly_lm <- lm(Central_Bank_Interest_Rate ~ poly(Unemployment_Rate, 2), data = data)
summary(poly_lm)
# Additional plot: Residuals vs Fitted
plot(poly_lm, which = 1)

# Create a multi-paneled plot to display all the plots together
par(mfrow = c(2, 2)) # 3 rows and 3 columns of plots

# Plot 1: Scatterplot and Regression Line
plot(data$Unemployment_Rate, data$Central_Bank_Interest_Rate, 
     xlab = "Unemployment Rate", ylab = "Central Bank Interest Rate", 
     main = "Simple Linear Regression", col = "blue")
abline(simple_lm, col = "red")

# Plot 2: Residuals vs Fitted Values
plot(simple_lm, which = 1)

# Plot 3: Histogram of Unemployment Rate
hist(data$Unemployment_Rate, main = "Histogram of Unemployment Rate", xlab = "Unemployment Rate")

# Plot 4: Partial Regression Plots (for indicator_lm)
plot(indicator_lm)

# Plot 5: Residuals vs Fitted Values (for log_lm)
plot(log_lm, which = 1)

# Plot 6: Histogram of Residuals (for log_lm)
hist(residuals(log_lm), main = "Histogram of Residuals log", xlab = "Residuals")

# Plot 7: Residuals vs Fitted Values (for poly_lm)
plot(poly_lm, which = 1)

# Plot 8: Histogram of Residuals (for poly_lm)
hist(residuals(poly_lm), main = "Histogram of Residuals poly", xlab = "Residuals")

# Reset par settings to default
par(mfrow = c(1, 1))

