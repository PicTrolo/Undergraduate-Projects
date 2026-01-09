# Install and load the Packages
if(!("readxl" %in% installed.packages()[,"Package"])) install.packages("readxl")
if(!("dplyr" %in% installed.packages()[,"Package"])) install.packages("dplyr")
if(!("quantmod" %in% installed.packages()[,"Package"])) install.packages("quantmod")
if(!("xts" %in% installed.packages()[,"Package"])) install.packages("xts")
if(!("zoo" %in% installed.packages()[,"Package"])) install.packages("zoo")
if(!("ggplot2" %in% installed.packages()[,"Package"])) install.packages("ggplot2")
if(!("lubridate" %in% installed.packages()[,"Package"])) install.packages("lubridate")
if(!("fGarch" %in% installed.packages()[,"Package"])) install.packages("fGarch")
if(!("dyn" %in% installed.packages()[,"Package"])) install.packages("dyn")
if(!("lmtest" %in% installed.packages()[,"Package"])) install.packages("lmtest")
if(!("tseries" %in% installed.packages()[,"Package"])) install.packages("tseries")
if(!("writexl" %in% installed.packages()[,"Package"])) install.packages("writexl")


library(readxl)
library(dplyr)
library(quantmod)
library(xts)
library(zoo)
library(ggplot2)
library(lubridate)
library(fGarch)
library(dyn)
library(lmtest)
library(tseries)
library(writexl)


Semirara <- read_excel("/Users/carlosconda/School Work/YEAR2_3rd_sem/ECOFMET/12270946/Semirara Mining and Power Corp_04-24.xlsx", 
                       sheet = "Sheet2", col_types = c("numeric", 
                                                       "numeric", "skip", "skip", "skip", 
                                                       "skip", "skip", "skip", "skip", "skip", 
                                                       "skip", "skip", "skip", "skip", "skip", 
                                                       "skip", "skip", "skip", "skip", "skip", 
                                                       "skip"))

  
# Remove missing values
Semirara <- Semirara[!is.na(Semirara$Close), ]

# Assign dates and adjust dates
Semirara$`Exchange Date` <- as.Date(Semirara$`Exchange Date`) - years(70) - days(2)

# Remove rows with NA in Dates
Semirara <- Semirara[!is.na(Semirara$`Exchange Date`) & !is.nan(Semirara$`Exchange Date`) & !is.infinite(Semirara$`Exchange Date`), ]

# Extract the price data
prices <- Semirara$Close

# Transform to xts object
ts <- xts(prices, order.by = Semirara$`Exchange Date`)

# Calculate daily returns
ret.daily <- dailyReturn(ts, type = "log")
returns <- coredata(ret.daily)
Semirara$Returns<-c(NA,diff(log(Semirara$Close)))
Semirara$Returns<-Semirara$Returns

# Plot the density of daily returns
plot(density(ret.daily), main = "Density of Daily Returns")


# save new Excel file
write_xlsx(Semirara, "/Users/carlosconda/Desktop/12270946/Semirara Mining & Power Corp.xl")


  
# Nonparametric estimation
q <- quantile(returns, 0.05)
c(q, mean(returns * (returns < q)), mean(returns < q))

# Computing for VaR and ES
investment.value <- 10000

# Nonparametric VaR
VaR.np <- (-investment.value * q)
# Nonparametric ES
ES.np <- (-investment.value * (mean(returns * (returns < q)) / mean(returns < q)))

cat("Nonparametric VaR (in PHP):", VaR.np, "\n")
cat("Nonparametric ES (in PHP):", ES.np, "\n")


  
# starting values
start <- c(mean(returns), sd(returns))

# MLE optimization for the normal distribution
loglik1 <- function(theta) 
{
  sum(-dnorm(returns, mean = theta[1], sd = theta[2], log = TRUE))
}
mle1 <- optim(start, loglik1, hessian = TRUE)

norm.mean <- mle1$par[1]
norm.sd <- mle1$par[2]

mle1$par
mle1$value
mle1$convergence

# maximized log-likelihood
optim.loglik1 <- (-loglik1(mle1$par))
optim.loglik1

se.norm <- sqrt(diag(solve(mle1$hessian)))
ci.mean1 <- norm.mean + c(-1.96, 1.96) * se.norm[1]
ci.sd1 <- norm.sd + c(-1.96, 1.96) * se.norm[2]

cat("Standard Errors: Mean -", se.norm[1], ", SD -", se.norm[2], "\n")
cat("Confidence Interval for Mean:", ci.mean1, "\n")
cat("Confidence Interval for SD:", ci.sd1, "\n")


  
p.norm <- 2
n <- length(returns)

# Calculate AIC and BIC using the positive log-likelihood
AIC.norm <- (-2 * optim.loglik1) + (2 * p.norm)
BIC.norm <- (-2 * optim.loglik1) + (log(n) * p.norm)

# Print the results for normal distribution
print(paste("AIC for normal distribution:", AIC.norm))
print(paste("BIC for normal distribution:", BIC.norm))



  
# starting values
start <- c(mean(returns), sd(returns), 4) 

# MLE optimization for the t-distribution
loglik2 <- function(theta)
{
  -sum(dstd(returns, mean = theta[1], sd = abs(theta[2]), nu = abs(theta[3]), log = TRUE))
}
mle2 <- optim(start, loglik2, hessian = TRUE)

t.mean <- mle2$par[1]
t.sd <- mle2$par[2]
t.nu <- mle2$par[3]

mle2$value
mle2$par
mle2$convergence

# maximized log-likelihood
optim.loglik2 <- (-loglik2(mle2$par))
optim.loglik2


# Calculate standard errors and confidence intervals
se.t <- sqrt(diag(solve(mle2$hessian)))
ci.mean2 <- t.mean + c(-1.96, 1.96) * se.t[1]
ci.sd2 <- t.sd + c(-1.96, 1.96) * se.t[2]
ci.nu2 <- t.nu + c(-1.96, 1.96) * se.t[3]

cat("Standard Errors: Mean -", se.t[1], ", SD -", se.t[2], ", Nu -", se.t[3], "\n")
cat("Confidence Interval for Mean:", ci.mean2, "\n")
cat("Confidence Interval for SD:", ci.sd2, "\n")
cat("Confidence Interval for Nu:", ci.nu2, "\n")


  
p.tdist <- 3

# Calculate AIC and BIC using the positive log-likelihood
AIC.t <- (-2 * optim.loglik2) + (2 * p.tdist)
BIC.t <- (-2 * optim.loglik2) + (log(n) * p.tdist)

# Print the results for t-distribution
print(paste("AIC for t-distribution:", AIC.t))
print(paste("BIC for t-distribution:", BIC.t))

# Comparison of AIC
if (AIC.t < AIC.norm) {
  print("t-distribution model has a lower AIC.")
} else {
  print("Normal distribution model has a lower AIC.")
}

# Comparison of BIC
if (BIC.t < BIC.norm) {
  print("t-distribution model has a lower BIC.")
} else {
  print("Normal distribution model has a lower BIC.")
}


  
temp.1 <- qnorm(0.05, mean = mle1$par[1], sd = mle1$par[2])
density.norm <- dnorm(temp.1, mean = mle1$par[1], sd = mle1$par[2])
c(temp.1, dnorm(temp.1, mean = mle1$par[1], sd = mle1$par[2]))

# VaR normal distribution
VaR.norm <- (-investment.value * temp.1)

# ES normal distribution
ES.norm <- investment.value * (-norm.mean + norm.sd * (density.norm / 0.05))

cat("Parametric VaR for a normal distribution (in PHP):", VaR.norm, "\n")
cat("Parametric ES for a normal distribution (in PHP):", ES.norm, "\n")


  
temp.2 <- qstd(0.05, mean = mle2$par[1], sd = mle2$par[2], nu = mle2$par[3])
temp.3 <- qt(0.05, df = mle2$par[3])
density.t <- dt(temp.3, df = mle2$par[3])
c(temp.3, dt(temp.3, df = mle2$par[3]))
lambda <- mle2$par[2] * sqrt((mle2$par[3]-2)/mle2$par[3])

# VaR t-distribution
VaR.t <- (-investment.value * temp.2)

# ES t-distribution
ES.t <- investment.value * (-t.mean + lambda * (density.t / 0.05 * ((t.nu + temp.3^2) / (t.nu - 1))))

cat("Parametric VaR for a t-distribution (in PHP):", VaR.t, "\n")
cat("Parametric ES for a t-distribution (in PHP):", ES.t, "\n")


  
# fit and test AR(1) Model
ar1 <- dyn$lm(daily.returns ~ lag(daily.returns, 1), data = ret.daily['2005-02-04/2024-08-02'])

summary(ar1)

# standard error double-check
sqrt(diag(vcov(ar1)))

coeftest(ar1)
bptest(ar1)
adf.test(ret.daily)


  
# Plotting stock prices
plot.stock.prices <- ggplot(Semirara, aes(x = `Exchange Date`, y = Close)) +
geom_line(color = 'blue') +
labs(title = "Stock Prices Over Time",
       x = "Date",
       y = "Stock Price") +
theme_minimal()

print(plot.stock.prices)

# Convert ret.daily to a data frame
ret.daily.df <- data.frame(date = index(ret.daily), daily.returns = coredata(ret.daily))

# Plot the daily returns
plot.daily.returns <- ggplot(ret.daily.df, aes(x = date, y = daily.returns)) +
geom_line(color = 'black') +
labs(title = "Daily Stock Returns Over Time",
       x = "Date",
       y = "Daily Returns (%)") +
theme_minimal()

# Print the plot
print(plot.daily.returns)


  
# TESTING FOR MORE LAGS AND HOW IT AFFECTS BIC (NOT SURE IF CORRECT)
  
# Convert daily returns to a data frame
ret.daily.df <- data.frame(date = index(ret.daily), daily.returns = coredata(ret.daily))

# Create lagged variables
ret.daily.df$lag1 <- lag(ret.daily.df$daily.returns, 1)
ret.daily.df$lag2 <- lag(ret.daily.df$daily.returns, 2)

# Remove rows with NA values (caused by lagging)
ret.daily.df <- na.omit(ret.daily.df)

# Fit AR(2) model using lm
ar2 <- lm(daily.returns ~ lag1 + lag2, data = ret.daily.df)

# Summary of the AR(2) model
summary(ar2)



# Observing the tails of the normal and t-distribution

if(!("car" %in% installed.packages()[,"Package"])) install.packages("car")
library(car)

# Function to create QQ plot with confidence band
qqplot_with_confidence <- function(data, dist = "norm", params, main_title) {
  if (dist == "norm") {
    qqPlot(data, distribution = "norm", mean = params[1], sd = params[2], main = main_title, envelope = 0.99)
  } else if (dist == "t") {
    # Create theoretical quantiles for t-distribution
    q <- qt(ppoints(length(data)), df = params[3])
    q <- q * params[2] + params[1]
    plot(q, sort(data), main = main_title, xlab = "Theoretical Quantiles", ylab = "Sample Quantiles")
    abline(0, 1, col = "red")
    # Add confidence band (manually as car::qqPlot does not support t-distribution envelope directly)
    n <- length(data)
    ci <- qnorm(0.995) * sqrt((1:n) / (n * (n + 1)))
    lines(q, sort(data) + ci, col = "blue", lty = 2)
    lines(q, sort(data) - ci, col = "blue", lty = 2)
  }
}

# Plot the QQ plots with confidence bands
par(mfrow = c(2, 1))
qqplot_with_confidence(returns, dist = "norm", params = c(norm.mean, norm.sd), main_title = "QQ Plot - Normal Distribution")
qqplot_with_confidence(returns, dist = "t", params = c(t.mean, t.sd, t.nu), main_title = "QQ Plot - t-Distribution")