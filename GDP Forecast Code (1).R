library(readxl)
library(lmtest)
library(whitestrap)
library(car)


excel_file <- "C:/Users/James/Documents/RBS/semester 1/Econometrics/project/GDP_Forecast_Econometrics.xlsx"
data <- read_excel(excel_file)

#model usually, 3 for updated numbers
model <- lm(`GDP (billions)` ~ `Population (thousands)` + 
              `Military Spending (billions)` + `Noncyclical Unemployment Rate`
            + `Government Spending (billions)` + `Fed Funds Rate` 
            + `Inflation (CPI-Level)` + `Oil Price (WTI Crude Spot Price)`
            + `Net Exports (billions)` + `Government Debt (millions)` + 
              `Labor Force Participation Rate (Percentage)` +
              `Net Importer of Oil` + `Presidential Party IS Republican` +
              `Home Ownership Rate` + `At War` + 
              `SP500 Index` + `Foreign Investment Inflow (millions)` +
              `Consumer Sentiment` + `Federal Government Tax Revenue (billions)` +
              `Industrial Index` + `Unified Government` + 
              `Rental Vacancy Rates (Percentage)` + `Total Capital Expenditures (millions)`
            + `US Wealth (millions)`, data = data)

summary(model)

#Now Remove Insignificant Variables
model2 <- lm(`GDP (billions)` ~ `Population (thousands)` + 
              `Military Spending (billions)` + `Noncyclical Unemployment Rate`
            + `Government Spending (billions)`  
            + `Inflation (CPI-Level)` 
            + `Net Exports (billions)` + `Government Debt (millions)` + 
              `Labor Force Participation Rate (Percentage)` +
              `Net Importer of Oil` + `Presidential Party IS Republican` +
              `Home Ownership Rate` +
              `Consumer Sentiment`  + `Total Capital Expenditures (millions)`
            + `US Wealth (millions)`, data = data)

summary(model2)

#Remove 90% significance variables (only 99% confidence variables remain)

model99Only <- lm(`GDP (billions)` ~ `Population (thousands)` + 
               `Military Spending (billions)` + `Noncyclical Unemployment Rate`
             + `Government Spending (billions)`  
             + `Net Exports (billions)` + `Government Debt (millions)` + 
               `Labor Force Participation Rate (Percentage)` +
               `Net Importer of Oil` +
               `Home Ownership Rate` + `Consumer Sentiment`  + 
               `Total Capital Expenditures (millions)`
             + `US Wealth (millions)`, data = data)

summary(model99Only)

# Test for Independence of Residuals
dw_test <- dwtest(model)
print(dw_test)

# Homoscedasticity test
bp_test <- bptest(model)
print(bp_test)

#Heteroscedasticity test
white_test <- white_test(model)
print(white_test)

#Standardized residuals vs. fitted values
std_residuals <- rstandard(model)
plot(model$fitted.values, std_residuals,
     main = "Standardized Residuals vs Fitted Values",
     xlab = "Fitted Values", ylab = "Standardized Residuals")
abline(h = 0, col = "red")

#Normal Probability Plot
qqnorm(resid(model))
qqline(resid(model))

#Extracting residuals and predictors
residuals_model <- resid(model)
predictor_variables <- model$model[, -1]  
num_predictors <- ncol(predictor_variables)

# Creating residual vs variable plots for each predictor variable
par(mfrow = c(3, 3))  

for (i in 1:num_predictors) {
  plot(predictor_variables[, i], residuals_model,
       main = paste("Residual vs", colnames(predictor_variables)[i]),
       xlab = colnames(predictor_variables)[i],
       ylab = "Residuals",
       col = "blue")
}

par(mfrow = c(1, 1))


