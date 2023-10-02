#Load necessary packages
library(stats)
library(WDI)
library(tidyverse)
library(sjPlot)
library(sjmisc)
library(sjlabelled)
library(jtools)
library(dplyr)
library(knitr)
library(car)

# Fetch data using WDI codes
start_year <- 1977  # Adjust as needed
end_year <- 1999    # Adjust as needed
countries <- "all"  # Adjust if you want data for specific countries

data <- WDI(indicator = c("NY.ADJ.NNTY.PC.CD", "FR.INR.RINR", "NE.CON.PRVT.ZS", "NY.ADJ.SVNG.GN.ZS", 
                          "SE.XPD.TOTL.GD.ZS", "SL.UEM.TOTL.ZS", "SP.POP.1564.TO.ZS"), 
            country = countries, start = start_year, end = end_year)

data <- na.omit(data)


#Descriptive statistics

suppressPackageStartupMessages(library(vtable))

df <- subset(data, select = c("NY.ADJ.NNTY.PC.CD", "FR.INR.RINR", "NE.CON.PRVT.ZS", "NY.ADJ.SVNG.GN.ZS", 
                              "SE.XPD.TOTL.GD.ZS", "SL.UEM.TOTL.ZS", "SP.POP.1564.TO.ZS"))
# Renaming table
labs <- c("Adjusted net national income per capita (current US$)", "Real interest rate (%)", "Final consumption expenditure, etc. (% of GDP)", "Adjusted net savings, excluding particulate emission damage (% of GNI)", "Government expenditure on education, total (% of GDP)", "Unemployment, total (% of total labor force) (modeled ILO estimate)", "Population ages 15-64"
) 

# The table
st(df, labels=labs, title = "Descriptive statistics:",
   summ = list(
     c('notNA(x)','mean(x)','sd(x)','min(x)','max(x)'), 
     c('notNA(x)','mean(x)')
   ),
   summ.names = list(
     c('N','Mean','SD','Min','Max'), 
     c('','') 
   ))

# Regression analysis

model <- lm(NE.CON.PRVT.ZS ~ NY.ADJ.NNTY.PC.CD + FR.INR.RINR + NY.ADJ.SVNG.GN.ZS + SE.XPD.TOTL.GD.ZS + SL.UEM.TOTL.ZS + SP.POP.1564.TO.ZS, data = data)

tab_model(model)

# Multi collernarity
vif(model)


alpha <- 0.5  # You can adjust this value
beta <- 0.5  # You can adjust this value
r <- 0.08  # Example interest rate, adjust as needed
y <- 8778.046  # Example income, adjust as needed
b0 <- 7.742  # Initial wealth (meanvalue from the descreptiv table)
beta_val <- 0.92592593  # Discount factor, adjust as needed

consumption_function <- function(adjusted_net_income, real_interest_rate, adjusted_net_savings, govt_expenditure, unemployment, population_15_64) {
  intercept <- 107.32
  coef_adjusted_net_income <- -0.00
  coef_real_interest_rate <- 0.08
  coef_adjusted_net_savings <- -0.48
  coef_govt_expenditure <- -0.58
  coef_unemployment <- 0.37
  coef_population_15_64 <- -0.59
  
  c <- intercept + coef_adjusted_net_income * adjusted_net_income + coef_real_interest_rate * real_interest_rate + coef_adjusted_net_savings * adjusted_net_savings + coef_govt_expenditure * govt_expenditure + coef_unemployment * unemployment + coef_population_15_64 * population_15_64
  return(c)
}

utility_function <- function(params, predictors) {
  c1 <- consumption_function(predictors$adjusted_net_income, predictors$real_interest_rate, predictors$adjusted_net_savings, predictors$govt_expenditure, predictors$unemployment, predictors$population_15_64)
  b1 <- params[1]
  c2 <- consumption_function(predictors$adjusted_net_income, predictors$real_interest_rate, predictors$adjusted_net_savings, predictors$govt_expenditure, predictors$unemployment, predictors$population_15_64)
  b2 <- params[2]
  
  u <- c1^alpha + b1^beta + beta_val * (c2^alpha + b2^beta)
  
  return(-u)  # We return negative because optim() minimizes by default
}

initial_guess <- c(500, 500)  # Initial guesses for b1, b2

# Example predictor values, adjust as needed
predictors <- list(
  adjusted_net_income = 10000,
  real_interest_rate = 0.05,
  adjusted_net_savings = 0.1,
  govt_expenditure = 0.2,
  unemployment = 0.05,
  population_15_64 = 0.6
)

result <- optim(
  par = initial_guess,
  fn = utility_function,
  predictors = predictors,
  method = "L-BFGS-B",  # This method allows for box constraints
  lower = c(0, 0),  # Lower bounds for b1, b2
  upper = c(Inf, Inf)  # Upper bounds for b1, b2
)

print(result$par)  # This will give the optimal values of b1, b2

  
