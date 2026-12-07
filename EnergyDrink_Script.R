################################################################################
# WEEK 1 --- DATASET UP TO 19/03/2026 ---
# We estimated 3 models, AR(2), MA(2), ARMA(2,2) on the training set (removing last 30 observarions)
# ARMA performed the best out of the 3, with the lowest RMSE both in the training set and in the backtest
# Since both coefficients were not significant and the IC were higher than the second best,
# We chose to use the AR(2) model
# Price prediction for 20/03/2026: 3.156
# 95% Confidence Intervals: 2.83152 - 3.51769
# 20/03/2026 Close: 3.095
################################################################################

rm(list=ls())
options("scipen"=100, "digits"=6)

library(quantmod); library(tseries); library(forecast); library(fBasics);
library(rugarch);  library(FinTS);   library(MTS); library(lmtest);

# ---- DATA ----
ticker = "NG=F"
getSymbols(ticker, src = "yahoo", from = "2022-01-01", to = "2026-03-20", auto.assign = TRUE)
price_xts = Ad(get(ticker))       # Extract adjusted closing prices (xts object)
prices = as.numeric(price_xts)    # Plain numeric vector
dates = index(price_xts)          # Set the dates as index in order to plot
log_returns = na.omit(diff(log(prices)))

origin = length(log_returns) - 30   # Backtest starts here (last 30 steps)

plot(dates, prices, xlab = "Date", ylab = "Price", main = "NG=F Price", type = "l")

# ---- DIAGNOSTICS ON LOG-RETURNS ----
basicStats(log_returns)
t.test(log_returns)                                           # The mean is statistically equal to 0
adf.test(log_returns, alternative = "stationary")             # Log returns are stationary
jarque.bera.test(log_returns)                                 # Log returns are not normally distributed
Box.test(log_returns, lag = 10, type = "Ljung-Box")           # Autocorrelation between log returns
ArchTest(log_returns, lags = 10)                              # Presence of heteroskedasticity 

par(mfrow = c(2, 2))
plot(log_returns, type = "l", main = "Log-Returns")
hist(log_returns, breaks = 50, probability = TRUE, main = "Histogram")
curve(dnorm(x, mean(log_returns), sd(log_returns)), add = TRUE, col = "red")
acf(log_returns,   main = "ACF")
pacf(log_returns, main = "PACF")
par(mfrow = c(1, 1))

# ---- MODEL FITTING ----
ar = arima(log_returns, order = c(2,0,0), include.mean = FALSE)
ma= arima(log_returns, order = c(0,0,2), include.mean = FALSE)
arma = arima(log_returns, order = c(2,0,2), include.mean = FALSE)

coeftest(ar)
coeftest(ma)
coeftest(arma)

summary(ar)
summary(ma)
summary(arma)

AIC(ar); AIC(ma); AIC(arma)
BIC(ar); BIC(ma); BIC(arma)

# ---- RESIDUAL DIAGNOSTICS ----
res_diagnostics = function(residuals, lag, df, dist){
  print("===========================================================")
  print(t.test(residuals))
  print("===========================================================")
  print(Box.test(residuals, lag = lag, type = "Ljung", fitdf = df))
  print("===========================================================")
  print(Box.test(residuals^2, lag = lag, type = "Ljung", fitdf = df))
  print("===========================================================")
  print(jarque.bera.test(residuals))
  print("===========================================================")
  print(ArchTest(residuals, lag = 10))
  qqnorm(residuals); qqline(residuals, distribution = dist, col = "red")
}

# AR model
res_diagnostics(residuals = ar$residuals, lag = 10, df = 2, dist = qnorm)
# MA model
res_diagnostics(residuals = ma$residuals, lag = 10, df = 2, dist = qnorm)
# ARMA model
res_diagnostics(residuals = arma$residuals, lag = 10, df = 4, dist = qnorm)     # Here Ljung Box shows that there's still autocorrelation

# ---- BACKTESTING ----
bt_ar   = backtest(ar, log_returns, orig = origin, h = 1, inc.mean = FALSE)
bt_ma   = backtest(ma, log_returns, orig = origin, h = 1, inc.mean = FALSE)
bt_arma = backtest(arma, log_returns, orig = origin, h = 1, inc.mean = FALSE)

# ARMA(2,2) is the best model for OOS, but the AIC and BIC are lower because of more variables and residuals show autocorrelation.
# Since all the coefficients are non-significant in the ARMA, we chose the 2nd best according to MSE,
# which is the AR(2)


# ---- FINAL ONE-STEP FORECAST ----
last_price = tail(prices, 1)

forecast_ret    = as.numeric(forecast(ar, h=1)$mean)
forecast_week1 = last_price * exp(forecast_ret)
ci_lower = last_price * exp(as.numeric(forecast(ar, h = 1)$lower))
ci_upper = last_price * exp(as.numeric(forecast(ar, h = 1)$upper))

print(last_price)
print(forecast_week1)
print(ci_lower[2])
print(ci_upper[2])


################################################################################
# WEEK 2 --- DATASET UP TO 26/03/2026 ---
# As in week 1, we estimated the 3 basic models, AR(2), MA(2), ARMA(2,2), selected AR(2) as the best conditional mean equation
# We computed residuals squared and modelled volatility first according to a ARCH(7), then GARCH(1,1)
# Since after doing the diagnostic checking on standardized residuals (residuals/sigma), we realised they weren't normal,
# We decided to change the conditional distribution to a T-Student
# The best model according to the ICs is the AR(2)-ARCH(7) with a T-Student conditional distribution
# Price prediction for 27/03/2026: 2.996
# 95% Confidence intervals: 2.69625 - 3.32809
# 27/03/2026 Close: 3.025
################################################################################

rm(list=ls())
options("scipen"=100, "digits"=6)

library(quantmod); library(tseries); library(forecast); library(fBasics);
library(rugarch);  library(FinTS);   library(MTS); library(lmtest);

# ---- DATA ----
ticker = "NG=F"
getSymbols(ticker, src = "yahoo", from = "2022-01-01", to = "2026-03-27", auto.assign = TRUE)
price_xts = Ad(get(ticker))       # Extract adjusted closing prices (xts object)
prices = as.numeric(price_xts)    # Plain numeric vector
dates = index(price_xts)          # Set the dates as index in order to plot
log_returns = na.omit(diff(log(prices)))

origin = length(log_returns) - 30   # Backtest starts here (last 30 steps)

plot(dates, prices, xlab = "Date", ylab = "Price", main = "NG=F Price", type = "l")

# ---- DIAGNOSTICS ON LOG-RETURNS ----
basicStats(log_returns)
t.test(log_returns)                                           # The mean is statistically equal to 0
adf.test(log_returns, alternative = "stationary")             # Log returns are stationary
jarque.bera.test(log_returns)                                 # Log returns are not normally distributed
Box.test(log_returns, lag = 10, type = "Ljung-Box")           # Autocorrelation between log returns
ArchTest(log_returns, lags = 10)                              # Presence of heteroskedasticity 

par(mfrow = c(2, 2))
plot(log_returns, type = "l", main = "Log-Returns")
hist(log_returns, breaks = 50, probability = TRUE, main = "Histogram")
curve(dnorm(x, mean(log_returns), sd(log_returns)), add = TRUE, col = "red")
acf(log_returns,   main = "ACF")
pacf(log_returns, main = "PACF")
par(mfrow = c(1, 1))

# ---- MODEL FITTING ----
ar = arima(log_returns, order = c(2,0,0), include.mean = FALSE)
ma= arima(log_returns, order = c(0,0,2), include.mean = FALSE)
arma = arima(log_returns, order = c(2,0,2), include.mean = FALSE)

coeftest(ar)
coeftest(ma)
coeftest(arma)

summary(ar)
summary(ma)
summary(arma)

AIC(ar); AIC(ma); AIC(arma)
BIC(ar); BIC(ma); BIC(arma)

# ---- RESIDUAL DIAGNOSTICS ----
res_diagnostics = function(residuals, lag, df, dist){
  print("===========================================================")
  print(t.test(residuals))
  print("===========================================================")
  print(Box.test(residuals, lag = lag, type = "Ljung", fitdf = df))
  print("===========================================================")
  print(Box.test(residuals^2, lag = lag, type = "Ljung", fitdf = df))
  print("===========================================================")
  print(jarque.bera.test(residuals))
  print("===========================================================")
  print(ArchTest(residuals, lag = 10))
  qqnorm(residuals); qqline(residuals, distribution = dist, col = "red")
}

# AR model
res_diagnostics(residuals = ar$residuals, lag = 10, df = 2, dist = qnorm)
# MA model
res_diagnostics(residuals = ma$residuals, lag = 10, df = 2, dist = qnorm)
# ARMA model
res_diagnostics(residuals = arma$residuals, lag = 10, df = 4, dist = qnorm)     # Here Ljung Box shows that there's still autocorrelation

# ---- BACKTESTING ----
bt_ar   = backtest(ar, log_returns, orig = origin, h = 1, inc.mean = FALSE)
bt_ma   = backtest(ma, log_returns, orig = origin, h = 1, inc.mean = FALSE)
bt_arma = backtest(arma, log_returns, orig = origin, h = 1, inc.mean = FALSE)
# Here the same thing as week 1 happens, ARMA(2,2) is the best for OOS, but we choose AR(2) for coefficient significance and ICs


# ---- CONDITIONAL VOLATILITY EQUATION MODELLING ----
# Compute the residuals of the model as a variable to make the code easier to read
ar_resid = ar$residuals

# We plot the residuals to look and see if there's heteroskedasticity
# (test has been done before so we expect to see heteroskedasticity)
par(mfrow = c(2,2))
plot(ar_resid, ylab = "Residuals", main = "AR(2) Residuals", type = "l")
plot(ar_resid^2, ylab = "Residuals Squared", main = "AR(2) Residuals^2", type = "l")
acf(ar_resid^2, lag.max = 20, main = "ACF for Residuals^2")
pacf(ar_resid^2, lag.max = 20, main = "PACF for Residuals^2")
par(mfrow = c(1,1))

# Ljung Box on the resid^2 to have the p-value on top of the ACF plot
Box.test(ar_resid^2, lag = 10, type = "Ljung")                                  # Serial correlation between residuals squared

# Test which AR order fits the residuals
ar(ar_resid^2, aic = T, order.max = 10, method = "mle")$order                   # AR(7)

# Now we create 2 different models, AR(2)-ARCH(7) and AR(2)-GARCH(1,1) with NORMAL CONDITIONAL DISTRIBUTION
model_estimation = function(model, ar, ma, garch1, garch2, mean = FALSE, dist, data){
  spec = ugarchspec(variance.model = list(model = model, garchOrder = c(garch1, garch2)),
                    mean.model = list(armaOrder = c(ar, ma), include.mean = mean),
                    distribution.model = dist)
  model = ugarchfit(spec = spec, data = data)
  return(model)
}

ar_arch_norm = model_estimation(model = "sGARCH", ar = 2, ma = 0, garch1 = 7, garch2 = 0, mean = FALSE, dist = "norm", data = log_returns)
ar_garch_norm = model_estimation(model = "sGARCH", ar = 2, ma = 0, garch1 = 1, garch2 = 1, mean = FALSE, dist = "norm", data = log_returns)

# Similar to summary()
ar_arch_norm
ar_garch_norm

# By printing the ICs for the 2 models, we see that AR-ARCH has a lower AIC, whereas AR-GARCH has a lower BIC
print(infocriteria(ar_arch_norm)*length(log_returns))
print(infocriteria(ar_garch_norm)*length(log_returns))

# Compute standardized residuals
std_res_ar_arch = residuals(ar_arch_norm, standardize = TRUE)
std_res_ar_garch = residuals(ar_garch_norm, standardize = TRUE)

# Diagnostic Checking on standardized residuals
# AR(2)-ARCH(7) Model -- Mean equal to 0, no serial correlation, no heteroskedasticity, not normal
res_diagnostics(residuals = std_res_ar_arch, lag = 10, df = 2, dist = qnorm)
# AR(2)-GARCH(1,1) Model -- Mean equal to 0, no serial correlation, no heteroskedasticity, not normal
res_diagnostics(residuals = std_res_ar_garch, lag = 10, df = 2, dist = qnorm)

# Both the models satisfy 2/3, just not normality
# Since neither of the models has normally distributed standardized residuals,
# try to use T-Dist as conditional distribution instead of normal distribution

# ---- NEW MODEL ESTIMATION WITH T-STUDENT ----
# AR(2)-ARCH(7)
ar_arch_std = model_estimation(model = "sGARCH", ar = 2, ma = 0, garch1 = 7, garch2 = 0, mean = FALSE, dist = "std", data = log_returns)
# AR(2)-GARCH(1,1)
ar_garch_std = model_estimation(model = "sGARCH", ar = 2, ma = 0, garch1 = 1, garch2 = 1, mean = FALSE, dist = "std", data = log_returns)

ar_arch_std
ar_garch_std

# Print the ICs, AR(2)-ARCH(7) has lower AIC, meanwhile AR(2)-GARCH(1,1) has slightly lower BIC
print(infocriteria(ar_arch_std)*length(log_returns))
print(infocriteria(ar_garch_std)*length(log_returns))

# ---- DIAGNOSTICS ON STANDARDIZED RESIDUALS ----
std_res_ar_arch_std = residuals(ar_arch_std, standardize = TRUE)
# As before, we have no normality, but both no autocorrealtion and 
res_diagnostics(residuals = std_res_ar_arch_std, lag = 10, df = 2, dist = qnorm)

# ---- FINAL ONE-STEP FORECAST ----
# According to ICs, we choose the AR(2)-ARCH(7) with t-student conditional distribution as our FINAL MODEL
last_price = tail(prices, 1)
ar_arch_std_forecast = ugarchforecast(ar_arch_std, n.ahead = 1)
df_est = as.numeric(coef(ar_arch_std)["shape"])
q_t = qt(0.975, df = df_est)

forecast_week2 = last_price * exp(as.numeric(fitted(ar_arch_std_forecast)))
price_ci_lower = last_price * exp(as.numeric(fitted(ar_arch_std_forecast)) - q_t * as.numeric(sigma(ar_arch_std_forecast)))
price_ci_upper = last_price * exp(as.numeric(fitted(ar_arch_std_forecast)) + q_t * as.numeric(sigma(ar_arch_std_forecast)))

print(last_price)
print(forecast_week2)
print(price_ci_lower)
print(price_ci_upper)



################################################################################
# WEEK 3 --- DATASET UP TO 02/04/2026 ---
# This week, as we did the past 2 weeks, we started from the basic analysis of log returns focusing on the conditional mean equation.
# We used auto.arima this time, which gave us an ARMA(1,1), that we used instead of the previous ARMA(2,2) in the first 3 models.
# ARMA(1,1) is the model which performed better and satisfied all the stochastic assumptions on the residuals, so we moved with volatility modelling.
# We started with the 2 basic ARCH(7) and GARCH(1,1), but since standardized residuals weren't normally distributed, we changed the conditional distribution
# to T-Student and Skewed T-Student. Between these 4 final models, the ARMA(1,1)-GARCH(1,1) is the one which performed better (lowest ICs).
# Since there was no sign bias in this model, we decide to not proceed with asymmetrical models.
# We tried fitting a GARCH-M model, but the coefficient wasn't statistically significant, so we removed it
# Price prediction for 06/04/2026: 2.801
# 95% Confidence intervals: 2.51303 - 3.12173
# 06/04/2026 Close: 2.811
################################################################################

rm(list=ls())
options("scipen"=100, "digits"=6)

library(quantmod); library(tseries); library(forecast); library(fBasics);
library(rugarch);  library(FinTS);   library(MTS); library(lmtest);

# ---- DATA ----
ticker = "NG=F"
getSymbols(ticker, src = "yahoo", from = "2022-01-01", to = "2026-04-03", auto.assign = TRUE)
price_xts = Ad(get(ticker))       # Extract adjusted closing prices (xts object)
prices = as.numeric(price_xts)    # Plain numeric vector
dates = index(price_xts)          # Set the dates as index in order to plot
log_returns = na.omit(diff(log(prices)))

origin = length(log_returns) - 30   # Backtest starts here (last 30 steps)

plot(dates, prices, xlab = "Date", ylab = "Price", main = "NG=F Price", type = "l")

# ---- DIAGNOSTICS ON LOG-RETURNS ----
basicStats(log_returns)
t.test(log_returns)                                           # The mean is statistically equal to 0
adf.test(log_returns, alternative = "stationary")             # Log returns are stationary
jarque.bera.test(log_returns)                                 # Log returns are not normally distributed
Box.test(log_returns, lag = 10, type = "Ljung-Box")           # Autocorrelation between log returns
ArchTest(log_returns, lags = 10)                              # Presence of heteroskedasticity 

par(mfrow = c(2, 2))
plot(log_returns, type = "l", main = "Log-Returns")
hist(log_returns, breaks = 50, probability = TRUE, main = "Histogram")
curve(dnorm(x, mean(log_returns), sd(log_returns)), add = TRUE, col = "red")
acf(log_returns,   main = "ACF")
pacf(log_returns, main = "PACF")
par(mfrow = c(1, 1))

# ---- MODEL FITTING ----
# Since last weeks' ARMA(2,2) was not the best, we try ARMA(1,1)
auto.arima(log_returns, max.p = 10, max.q = 10, max.d = 2, ic = "aic")
ar = arima(log_returns, order = c(2,0,0), include.mean = FALSE)
ma= arima(log_returns, order = c(0,0,2), include.mean = FALSE)
arma = arima(log_returns, order = c(1,0,1), include.mean = FALSE)

coeftest(ar)
coeftest(ma)
coeftest(arma)

summary(ar)
summary(ma)
summary(arma)

AIC(ar); AIC(ma); AIC(arma)
BIC(ar); BIC(ma); BIC(arma)

# ---- RESIDUAL DIAGNOSTICS ----
res_diagnostics = function(residuals, lag, df, dist){
  print("===========================================================")
  print(t.test(residuals))
  print("===========================================================")
  print(Box.test(residuals, lag = lag, type = "Ljung", fitdf = df))
  print("===========================================================")
  print(Box.test(residuals^2, lag = lag, type = "Ljung", fitdf = df))
  print("===========================================================")
  print(jarque.bera.test(residuals))
  print("===========================================================")
  print(ArchTest(residuals, lag = 10))
  qqnorm(residuals); qqline(residuals, distribution = dist, col = "red")
}

# AR model
res_diagnostics(residuals = ar$residuals, lag = 10, df = 2, dist = qnorm)
# MA model
res_diagnostics(residuals = ma$residuals, lag = 10, df = 2, dist = qnorm)
# ARMA model
res_diagnostics(residuals = arma$residuals, lag = 10, df = 2, dist = qnorm)


# ---- BACKTESTING ----
bt_ar   = backtest(ar, log_returns, orig = origin, h = 1, inc.mean = FALSE)
bt_ma   = backtest(ma, log_returns, orig = origin, h = 1, inc.mean = FALSE)
bt_arma = backtest(arma, log_returns, orig = origin, h = 1, inc.mean = FALSE)
# This time the best backtest performance is the one from the ARMA(1,1) model


# ---- CONDITIONAL VOLATILITY EQUATION MODELLING ----
# Compute the residuals of the ARMA model as a variable to make the code easier to read
arma_resid = arma$residuals

# We plot the residuals to look and see if there's heteroskedasticity
# (test has been done before so we expect to see heteroskedasticity)
par(mfrow = c(2,2))
plot(arma_resid, ylab = "Residuals", main = "ARMA(1,1) Residuals", type = "l")
plot(arma_resid^2, ylab = "Residuals Squared", main = "ARMA(1,1) Residuals^2", type = "l")
acf(arma_resid^2, lag.max = 20, main = "ACF for Residuals^2")
pacf(arma_resid^2, lag.max = 20, main = "PACF for Residuals^2")
par(mfrow = c(1,1))

# Ljung Box on the resid^2 to have the p-value on top of the ACF plot
Box.test(arma_resid^2, lag = 10, type = "Ljung")                                
# Serial correlation between residuals squared --> Heteroskedasticity

# Test which AR order fits the residuals
ar(arma_resid^2, aic = T, order.max = 10, method = "mle")$order                 # AR(7)

# Now we create 2 different models, ARMA(1,1)-ARCH(7) and ARMA(1,1)-GARCH(1,1) with NORMAL CONDITIONAL DISTRIBUTION
model_estimation = function(model, ar, ma, garch1, garch2, mean = FALSE, dist, archm, data){
  spec = ugarchspec(variance.model = list(model = model, garchOrder = c(garch1, garch2)),
                    mean.model = list(armaOrder = c(ar, ma), include.mean = mean, archm = archm),
                    distribution.model = dist)
  model = ugarchfit(spec = spec, data = data, solver = "hybrid")
  return(model)
}

arma_arch_norm = model_estimation(model = "sGARCH", ar = 1, ma = 1, garch1 = 7, garch2 = 0, mean = FALSE, dist = "norm", archm = FALSE, data = log_returns)
arma_garch_norm = model_estimation(model = "sGARCH", ar = 1, ma = 1, garch1 = 1, garch2 = 1, mean = FALSE, dist = "norm", archm = FALSE, data = log_returns)

arma_arch_norm
arma_garch_norm

# By printing the ICs for the 2 models, we see that AR-ARCH has a lower AIC, whereas AR-GARCH has a lower BIC
print(infocriteria(arma_arch_norm)*length(log_returns))
print(infocriteria(arma_garch_norm)*length(log_returns))

# Compute standardized residuals
std_res_arma_arch = residuals(arma_arch_norm, standardize = TRUE)
std_res_arma_garch = residuals(arma_garch_norm, standardize = TRUE)

# Diagnostic Checking on standardized residuals
# ARMA(1,1)-ARCH(7) Model -- Mean equal to 0, no serial correlation, no heteroskedasticity, not normal
res_diagnostics(residuals = std_res_arma_arch, lag = 10, df = 2, dist = qnorm)
# ARMA(1,1)-GARCH(1,1) Model -- Mean equal to 0, no serial correlation, no heteroskedasticity, not normal
res_diagnostics(residuals = std_res_arma_garch, lag = 10, df = 2, dist = qnorm)

# Both the models satisfy 2/3, just not normality
# Since neither of the models has normally distributed standardized residuals,
# try to use T-Dist and Skewed T-Dist as conditional distribution instead of normal distribution

# Both the models don't show any presence of sign bias, so for now we don't need to use asymmetric models,
# such as EGARCH or GJRGARCH

# ---- NEW MODEL ESTIMATION WITH T-STUDENT AND SKEWED T-STUDENT ----
# ARMA(1,1)-ARCH(7) - Student T
arma_arch_std = model_estimation(model = "sGARCH", ar = 1, ma = 1, garch1 = 7, garch2 = 0, mean = FALSE, dist = "std", archm = FALSE, data = log_returns)
# ARMA(1,1)-GARCH(1,1) - Student T
arma_garch_std = model_estimation(model = "sGARCH", ar = 1, ma = 1, garch1 = 1, garch2 = 1, mean = FALSE, dist = "std", archm = FALSE, data = log_returns)
# ARMA(1,1)-ARCH(7) - Skewed Student T
arma_arch_sstd = model_estimation(model = "sGARCH", ar = 1, ma = 1, garch1 = 7, garch2 = 0, mean = FALSE, dist = "sstd", archm = FALSE, data = log_returns)
# ARMA(1,1)-GARCH(1,1) - Skewed Student T
arma_garch_sstd = model_estimation(model = "sGARCH", ar = 1, ma = 1, garch1 = 1, garch2 = 1, mean = FALSE, dist = "sstd", archm = FALSE, data = log_returns)

arma_arch_std
arma_garch_std
arma_arch_sstd
arma_garch_sstd


# Print the ICs
print(infocriteria(arma_arch_std)*length(log_returns))
print(infocriteria(arma_garch_std)*length(log_returns))
print(infocriteria(arma_arch_sstd)*length(log_returns))
print(infocriteria(arma_garch_sstd)*length(log_returns))
# ARMA(1,1)-GARCH(1,1) with Student T distribution has lowest AIC and BIC, hence it seems a better model

# ---- DIAGNOSTICS ON STANDARDIZED RESIDUALS ----
std_res_arma_garch_std = residuals(arma_garch_std, standardize = TRUE)
# As before, we have no normality, but both no autocorrealtion and no heteroskedasticity
res_diagnostics(residuals = std_res_arma_garch_std, lag = 10, df = 2, dist = qnorm)

# ---- PLOTS ----
plot(arma_garch_std, which = "all")
signbias(arma_garch_std)

# ---- FINAL ONE-STEP FORECAST ----
# According to ICs, we choose the ARMA(1,1)-GARCH(1,1) with t-student conditional distribution as our FINAL MODEL
last_price = tail(prices, 1)
arma_garch_std_forecast = ugarchforecast(arma_garch_std, n.ahead = 1)
df_est = as.numeric(coef(arma_garch_std)["shape"])
q_t = qt(0.975, df = df_est)

forecast_week3 = last_price * exp(as.numeric(fitted(arma_garch_std_forecast)))
price_ci_lower = last_price * exp(as.numeric(fitted(arma_garch_std_forecast)) - q_t * as.numeric(sigma(arma_garch_std_forecast)))
price_ci_upper = last_price * exp(as.numeric(fitted(arma_garch_std_forecast)) + q_t * as.numeric(sigma(arma_garch_std_forecast)))

print(last_price)
print(forecast_week3)
print(price_ci_lower)
print(price_ci_upper)


################################################################################
# WEEK 4 --- DATASET UP TO 09/04/2026 ---
# This is the same code as last week since we did not introduce any new models
# Price prediction for 10/04/2026: 2.673
# 95% Confidence intervals: 2.39638 - 2.9814
# 10/04/2026 Close: 2.648
################################################################################

rm(list=ls())
options("scipen"=100, "digits"=6)

library(quantmod); library(tseries); library(forecast); library(fBasics);
library(rugarch);  library(FinTS);   library(MTS); library(lmtest);

# ---- DATA ----
ticker = "NG=F"
getSymbols(ticker, src = "yahoo", from = "2022-01-01", to = "2026-04-10", auto.assign = TRUE)
price_xts = Ad(get(ticker))       # Extract adjusted closing prices (xts object)
prices = as.numeric(price_xts)    # Plain numeric vector
dates = index(price_xts)          # Set the dates as index in order to plot
log_returns = na.omit(diff(log(prices)))

origin = length(log_returns) - 30   # Backtest starts here (last 30 steps)

plot(dates, prices, xlab = "Date", ylab = "Price", main = "NG=F Price", type = "l")

# ---- DIAGNOSTICS ON LOG-RETURNS ----
basicStats(log_returns)

t.test(log_returns)                                           # The mean is statistically equal to 0
adf.test(log_returns, alternative = "stationary")             # Log returns are stationary
jarque.bera.test(log_returns)                                 # Log returns are not normally distributed
Box.test(log_returns, lag = 10, type = "Ljung-Box")           # Autocorrelation between log returns
ArchTest(log_returns, lags = 10)                              # Presence of heteroskedasticity 

par(mfrow = c(2, 2))
plot(log_returns, type = "l", main = "Log-Returns")
hist(log_returns, breaks = 50, probability = TRUE, main = "Histogram")
curve(dnorm(x, mean(log_returns), sd(log_returns)), add = TRUE, col = "red")
acf(log_returns,   main = "ACF")
pacf(log_returns, main = "PACF")
par(mfrow = c(1, 1))

# ---- MODEL FITTING ----
# Since last weeks' ARMA(2,2) was not the best, we try ARMA(1,1)
auto.arima(log_returns, max.p = 10, max.q = 10, max.d = 2, ic = "aic")
ar = arima(log_returns, order = c(2,0,0), include.mean = FALSE)
ma= arima(log_returns, order = c(0,0,2), include.mean = FALSE)
arma = arima(log_returns, order = c(1,0,1), include.mean = FALSE)

coeftest(ar)
coeftest(ma)
coeftest(arma)

summary(ar)
summary(ma)
summary(arma)

AIC(ar); AIC(ma); AIC(arma)
BIC(ar); BIC(ma); BIC(arma)

# ---- RESIDUAL DIAGNOSTICS ----
res_diagnostics = function(residuals, lag, df, dist){
  print("===========================================================")
  print(t.test(residuals))
  print("===========================================================")
  print(Box.test(residuals, lag = lag, type = "Ljung", fitdf = df))
  print("===========================================================")
  print(Box.test(residuals^2, lag = lag, type = "Ljung", fitdf = df))
  print("===========================================================")
  print(jarque.bera.test(residuals))
  print("===========================================================")
  print(ArchTest(residuals, lag = 10))
  qqnorm(residuals); qqline(residuals, distribution = dist, col = "red")
}

# AR model
res_diagnostics(residuals = ar$residuals, lag = 10, df = 2, dist = qnorm)
# MA model
res_diagnostics(residuals = ma$residuals, lag = 10, df = 2, dist = qnorm)
# ARMA model
res_diagnostics(residuals = arma$residuals, lag = 10, df = 2, dist = qnorm)


# ---- BACKTESTING ----
bt_ar   = backtest(ar, log_returns, orig = origin, h = 1, inc.mean = FALSE)
bt_ma   = backtest(ma, log_returns, orig = origin, h = 1, inc.mean = FALSE)
bt_arma = backtest(arma, log_returns, orig = origin, h = 1, inc.mean = FALSE)
# This time the best backtest performance is the one from the ARMA(1,1) model


# ---- CONDITIONAL VOLATILITY EQUATION MODELLING ----
# Compute the residuals of the ARMA model as a variable to make the code easier to read
arma_resid = arma$residuals

# We plot the residuals to look and see if there's heteroskedasticity
# (test has been done before so we expect to see heteroskedasticity)
par(mfrow = c(2,2))
plot(arma_resid, ylab = "Residuals", main = "ARMA(1,1) Residuals", type = "l")
plot(arma_resid^2, ylab = "Residuals Squared", main = "ARMA(1,1) Residuals^2", type = "l")
acf(arma_resid^2, lag.max = 20, main = "ACF for Residuals^2")
pacf(arma_resid^2, lag.max = 20, main = "PACF for Residuals^2")
par(mfrow = c(1,1))

# Ljung Box on the resid^2 to have the p-value on top of the ACF plot
Box.test(arma_resid^2, lag = 10, type = "Ljung")                                
# Serial correlation between residuals squared --> Heteroskedasticity

# Test which AR order fits the residuals
ar(arma_resid^2, aic = T, order.max = 10, method = "mle")$order                 # AR(7)

# Now we create 2 different models, ARMA(1,1)-ARCH(7) and ARMA(1,1)-GARCH(1,1) with NORMAL CONDITIONAL DISTRIBUTION
model_estimation = function(model, ar, ma, garch1, garch2, mean = FALSE, dist, archm, data){
  spec = ugarchspec(variance.model = list(model = model, garchOrder = c(garch1, garch2)),
                    mean.model = list(armaOrder = c(ar, ma), include.mean = mean, archm = archm),
                    distribution.model = dist)
  model = ugarchfit(spec = spec, data = data, solver = "hybrid")
  return(model)
}

arma_arch_norm = model_estimation(model = "sGARCH", ar = 1, ma = 1, garch1 = 7, garch2 = 0, mean = FALSE, dist = "norm", archm = FALSE, data = log_returns)
arma_garch_norm = model_estimation(model = "sGARCH", ar = 1, ma = 1, garch1 = 1, garch2 = 1, mean = FALSE, dist = "norm", archm = FALSE, data = log_returns)

arma_arch_norm
arma_garch_norm

# By printing the ICs for the 2 models, we see that AR-ARCH has a lower AIC, whereas AR-GARCH has a lower BIC
print(infocriteria(arma_arch_norm)*length(log_returns))
print(infocriteria(arma_garch_norm)*length(log_returns))

# Compute standardized residuals
std_res_arma_arch = residuals(arma_arch_norm, standardize = TRUE)
std_res_arma_garch = residuals(arma_garch_norm, standardize = TRUE)

# Diagnostic Checking on standardized residuals
# ARMA(1,1)-ARCH(7) Model -- Mean equal to 0, no serial correlation, no heteroskedasticity, not normal
res_diagnostics(residuals = std_res_arma_arch, lag = 10, df = 2, dist = qnorm)
# ARMA(1,1)-GARCH(1,1) Model -- Mean equal to 0, no serial correlation, no heteroskedasticity, not normal
res_diagnostics(residuals = std_res_arma_garch, lag = 10, df = 2, dist = qnorm)

# Both the models satisfy 2/3, just not normality
# Since neither of the models has normally distributed standardized residuals,
# try to use T-Dist and Skewed T-Dist as conditional distribution instead of normal distribution

# Both the models don't show any presence of sign bias, so for now we don't need to use asymmetric models,
# such as EGARCH or GJRGARCH

# ---- NEW MODEL ESTIMATION WITH T-STUDENT AND SKEWED T-STUDENT ----
# ARMA(1,1)-ARCH(7) - Student T
arma_arch_std = model_estimation(model = "sGARCH", ar = 1, ma = 1, garch1 = 7, garch2 = 0, mean = FALSE, dist = "std", archm = FALSE, data = log_returns)
# ARMA(1,1)-GARCH(1,1) - Student T
arma_garch_std = model_estimation(model = "sGARCH", ar = 1, ma = 1, garch1 = 1, garch2 = 1, mean = FALSE, dist = "std", archm = FALSE, data = log_returns)
# ARMA(1,1)-ARCH(7) - Skewed Student T
arma_arch_sstd = model_estimation(model = "sGARCH", ar = 1, ma = 1, garch1 = 7, garch2 = 0, mean = FALSE, dist = "sstd", archm = FALSE, data = log_returns)
# ARMA(1,1)-GARCH(1,1) - Skewed Student T
arma_garch_sstd = model_estimation(model = "sGARCH", ar = 1, ma = 1, garch1 = 1, garch2 = 1, mean = FALSE, dist = "sstd", archm = FALSE, data = log_returns)

arma_arch_std
arma_garch_std
arma_arch_sstd
arma_garch_sstd


# Print the ICs
print(infocriteria(arma_arch_std)*length(log_returns))
print(infocriteria(arma_garch_std)*length(log_returns))
print(infocriteria(arma_arch_sstd)*length(log_returns))
print(infocriteria(arma_garch_sstd)*length(log_returns))
# ARMA(1,1)-GARCH(1,1) with Student T distribution has lowest AIC and BIC, hence it is the best model


# ---- DIAGNOSTICS ON STANDARDIZED RESIDUALS ----
std_res_arma_garch_std = residuals(arma_garch_std, standardize = TRUE)
# As before, we have no normality, but both no autocorrealtion and no heteroskedasticity
res_diagnostics(residuals = std_res_arma_garch_std, lag = 10, df = 2, dist = qnorm)

# ---- PLOTS ----
plot(arma_garch_std, which = "all")
signbias(arma_garch_std)

# ---- FINAL ONE-STEP FORECAST ----
# According to ICs, we choose the ARMA(1,1)-GARCH(1,1) with t-student conditional distribution as our FINAL MODEL
last_price = tail(prices, 1)
arma_garch_std_forecast = ugarchforecast(arma_garch_std, n.ahead = 1)
df_est = as.numeric(coef(arma_garch_std)["shape"])
q_t = qt(0.975, df = df_est)

forecast_week4 = last_price * exp(as.numeric(fitted(arma_garch_std_forecast)))
price_ci_lower = last_price * exp(as.numeric(fitted(arma_garch_std_forecast)) - q_t * as.numeric(sigma(arma_garch_std_forecast)))
price_ci_upper = last_price * exp(as.numeric(fitted(arma_garch_std_forecast)) + q_t * as.numeric(sigma(arma_garch_std_forecast)))

print(last_price)
print(forecast_week4)
print(price_ci_lower)
print(price_ci_upper)

################################################################################
# Week 5 - Dataset up to 16/04/2026
# We couldn't fit a VAR model, so we backed to the previous ARMA(1,1)-GARCH(1,1) model
# Price prediction for 17/04/2026: 2.644
# 95% Confidence intervals: 2.38871 - 2.92705
# 17/04/2026 Close: 2.674
################################################################################

rm(list=ls())
options("scipen"=100, "digits"=6)

library(quantmod); library(tseries); library(forecast); library(fBasics);
library(rugarch);  library(FinTS);   library(MTS); library(lmtest);

# ---- DATA ----
ticker = "NG=F"
getSymbols(ticker, src = "yahoo", from = "2022-01-01", to = "2026-04-17", auto.assign = TRUE)
price_xts = Ad(get(ticker))       # Extract adjusted closing prices (xts object)
prices = as.numeric(price_xts)    # Plain numeric vector
dates = index(price_xts)          # Set the dates as index in order to plot
log_returns = na.omit(diff(log(prices)))

origin = length(log_returns) - 30   # Backtest starts here (last 30 steps)

plot(dates, prices, xlab = "Date", ylab = "Price", main = "NG=F Price", type = "l")

# ---- DIAGNOSTICS ON LOG-RETURNS ----
basicStats(log_returns)
t.test(log_returns)                                           # The mean is statistically equal to 0
adf.test(log_returns, alternative = "stationary")             # Log returns are stationary
jarque.bera.test(log_returns)                                 # Log returns are not normally distributed
Box.test(log_returns, lag = 10, type = "Ljung-Box")           # Autocorrelation between log returns
ArchTest(log_returns, lags = 10)                              # Presence of heteroskedasticity 

par(mfrow = c(2, 2))
plot(log_returns, type = "l", main = "Log-Returns")
hist(log_returns, breaks = 50, probability = TRUE, main = "Histogram")
curve(dnorm(x, mean(log_returns), sd(log_returns)), add = TRUE, col = "red")
acf(log_returns,   main = "ACF")
pacf(log_returns, main = "PACF")
par(mfrow = c(1, 1))

# ---- MODEL FITTING ----
auto.arima(log_returns, max.p = 10, max.q = 10, max.d = 2, ic = "aic")
ar = arima(log_returns, order = c(2,0,0), include.mean = FALSE)
ma= arima(log_returns, order = c(0,0,2), include.mean = FALSE)
arma = arima(log_returns, order = c(1,0,1), include.mean = FALSE)

coeftest(ar)
coeftest(ma)
coeftest(arma)

summary(ar)
summary(ma)
summary(arma)

AIC(ar); AIC(ma); AIC(arma)
BIC(ar); BIC(ma); BIC(arma)

# ---- RESIDUAL DIAGNOSTICS ----
res_diagnostics = function(residuals, lag, df, dist){
  print("===========================================================")
  print(t.test(residuals))
  print("===========================================================")
  print(Box.test(residuals, lag = lag, type = "Ljung", fitdf = df))
  print("===========================================================")
  print(Box.test(residuals^2, lag = lag, type = "Ljung", fitdf = df))
  print("===========================================================")
  print(jarque.bera.test(residuals))
  print("===========================================================")
  print(ArchTest(residuals, lag = 10))
  qqnorm(residuals); qqline(residuals, distribution = dist, col = "red")
}

# AR model
res_diagnostics(residuals = ar$residuals, lag = 10, df = 2, dist = qnorm)
# MA model
res_diagnostics(residuals = ma$residuals, lag = 10, df = 2, dist = qnorm)
# ARMA model
res_diagnostics(residuals = arma$residuals, lag = 10, df = 2, dist = qnorm)


# ---- BACKTESTING ----
bt_ar   = backtest(ar, log_returns, orig = origin, h = 1, inc.mean = FALSE)
bt_ma   = backtest(ma, log_returns, orig = origin, h = 1, inc.mean = FALSE)
bt_arma = backtest(arma, log_returns, orig = origin, h = 1, inc.mean = FALSE)
# This time the best backtest performance is the one from the ARMA(1,1) model


# ---- CONDITIONAL VOLATILITY EQUATION MODELLING ----
# Compute the residuals of the ARMA model as a variable to make the code easier to read
arma_resid = arma$residuals

# We plot the residuals to look and see if there's heteroskedasticity
# (test has been done before so we expect to see heteroskedasticity)
par(mfrow = c(2,2))
plot(arma_resid, ylab = "Residuals", main = "ARMA(1,1) Residuals", type = "l")
plot(arma_resid^2, ylab = "Residuals Squared", main = "ARMA(1,1) Residuals^2", type = "l")
acf(arma_resid^2, lag.max = 20, main = "ACF for Residuals^2")
pacf(arma_resid^2, lag.max = 20, main = "PACF for Residuals^2")
par(mfrow = c(1,1))

# Ljung Box on the resid^2 to have the p-value on top of the ACF plot
Box.test(arma_resid^2, lag = 10, type = "Ljung")                                
# Serial correlation between residuals squared --> Heteroskedasticity

# Test which AR order fits the residuals
ar(arma_resid^2, aic = T, order.max = 10, method = "mle")$order                 # AR(7)

# Now we create 2 different models, ARMA(1,1)-ARCH(7) and ARMA(1,1)-GARCH(1,1) with NORMAL CONDITIONAL DISTRIBUTION
model_estimation = function(model, ar, ma, garch1, garch2, mean = FALSE, dist, archm, data){
  spec = ugarchspec(variance.model = list(model = model, garchOrder = c(garch1, garch2)),
                    mean.model = list(armaOrder = c(ar, ma), include.mean = mean, archm = archm),
                    distribution.model = dist)
  model = ugarchfit(spec = spec, data = data, solver = "hybrid")
  return(model)
}

arma_arch_norm = model_estimation(model = "sGARCH", ar = 1, ma = 1, garch1 = 7, garch2 = 0, mean = FALSE, dist = "norm", archm = FALSE, data = log_returns)
arma_garch_norm = model_estimation(model = "sGARCH", ar = 1, ma = 1, garch1 = 1, garch2 = 1, mean = FALSE, dist = "norm", archm = FALSE, data = log_returns)

arma_arch_norm
arma_garch_norm

# By printing the ICs for the 2 models, we see that AR-ARCH has a lower AIC, whereas AR-GARCH has a lower BIC
print(infocriteria(arma_arch_norm)*length(log_returns))
print(infocriteria(arma_garch_norm)*length(log_returns))

# Compute standardized residuals
std_res_arma_arch = residuals(arma_arch_norm, standardize = TRUE)
std_res_arma_garch = residuals(arma_garch_norm, standardize = TRUE)

# Diagnostic Checking on standardized residuals
# ARMA(1,1)-ARCH(7) Model -- Mean equal to 0, no serial correlation, no heteroskedasticity, not normal
res_diagnostics(residuals = std_res_arma_arch, lag = 10, df = 2, dist = qnorm)
# ARMA(1,1)-GARCH(1,1) Model -- Mean equal to 0, no serial correlation, no heteroskedasticity, not normal
res_diagnostics(residuals = std_res_arma_garch, lag = 10, df = 2, dist = qnorm)

# Both the models satisfy 2/3, just not normality
# Since neither of the models has normally distributed standardized residuals,
# try to use T-Dist and Skewed T-Dist as conditional distribution instead of normal distribution

# Both the models don't show any presence of sign bias, so for now we don't need to use asymmetric models,
# such as EGARCH or GJRGARCH

# ---- NEW MODEL ESTIMATION WITH T-STUDENT AND SKEWED T-STUDENT ----
# ARMA(1,1)-ARCH(7) - Student T
arma_arch_std = model_estimation(model = "sGARCH", ar = 1, ma = 1, garch1 = 7, garch2 = 0, mean = FALSE, dist = "std", archm = FALSE, data = log_returns)
# ARMA(1,1)-GARCH(1,1) - Student T
arma_garch_std = model_estimation(model = "sGARCH", ar = 1, ma = 1, garch1 = 1, garch2 = 1, mean = FALSE, dist = "std", archm = FALSE, data = log_returns)
# ARMA(1,1)-ARCH(7) - Skewed Student T
arma_arch_sstd = model_estimation(model = "sGARCH", ar = 1, ma = 1, garch1 = 7, garch2 = 0, mean = FALSE, dist = "sstd", archm = FALSE, data = log_returns)
# ARMA(1,1)-GARCH(1,1) - Skewed Student T
arma_garch_sstd = model_estimation(model = "sGARCH", ar = 1, ma = 1, garch1 = 1, garch2 = 1, mean = FALSE, dist = "sstd", archm = FALSE, data = log_returns)

arma_arch_std
arma_garch_std
arma_arch_sstd
arma_garch_sstd


# Print the ICs
print(infocriteria(arma_arch_std)*length(log_returns))
print(infocriteria(arma_garch_std)*length(log_returns))
print(infocriteria(arma_arch_sstd)*length(log_returns))
print(infocriteria(arma_garch_sstd)*length(log_returns))
# ARMA(1,1)-GARCH(1,1) with Student T distribution has lowest AIC and BIC, hence it is the best model


# ---- DIAGNOSTICS ON STANDARDIZED RESIDUALS ----
std_res_arma_garch_std = residuals(arma_garch_std, standardize = TRUE)
# As before, we have no normality, but both no autocorrealtion and no heteroskedasticity
res_diagnostics(residuals = std_res_arma_garch_std, lag = 10, df = 2, dist = qnorm)

# ---- PLOTS ----
plot(arma_garch_std, which = "all")
signbias(arma_garch_std)

# ---- FINAL ONE-STEP FORECAST ----
# According to ICs, we choose the ARMA(1,1)-GARCH(1,1) with t-student conditional distribution as our FINAL MODEL
last_price = tail(prices, 1)
arma_garch_std_forecast = ugarchforecast(arma_garch_std, n.ahead = 1)
df_est = as.numeric(coef(arma_garch_std)["shape"])
q_t = qt(0.975, df = df_est)

forecast_week5 = last_price * exp(as.numeric(fitted(arma_garch_std_forecast)))
price_ci_lower = last_price * exp(as.numeric(fitted(arma_garch_std_forecast)) - q_t * as.numeric(sigma(arma_garch_std_forecast)))
price_ci_upper = last_price * exp(as.numeric(fitted(arma_garch_std_forecast)) + q_t * as.numeric(sigma(arma_garch_std_forecast)))

print(last_price)
print(forecast_week5)
print(price_ci_lower)
print(price_ci_upper)

################################################################################
# WEEK 6 --- DATASET UP TO 23/04/2026 ---
# This week we tried implementing the VAR model in our forecast. We tried many series,
# but the only ones with a slight correlation and statistical significance are:
# - TTF: European Natural Gas Futures (Continuous)
# - HO: Heating Oil Futures (Continuous)
# - DXY: US Dollar Index 
# After estimating the initial VAR, we ran all the diagnostics, then moved on with the 
# same estimation, but using the MTS package, proceding then on with the refinement of the model (10% alpha)
# using the refVAR() command. Later, we tested the residuals and that the model was usable.
# We ran a quick backtest comparing the new refined VAR with the old ARMA model 
# (only conditional mean since the ARCH part does not improve the point forecast)
# and realised that the new refined VAR has better RMSE than the old model, hence it's better.
# Price prediction for 24/04/2026: 2.599
# 95% Confidence intervals: 2.33281 - 2.89567
# 24/04/2026 Close: 2.523
################################################################################

rm(list = ls())
options("scipen" = 100, "digits" = 6)

library(readxl); library(xts); library(zoo); library(fBasics); library(tseries);
library(FinTS); library(lmtest); library(vars); library(MTS); library(rugarch); library(forecast);

data_dir = "data"

# ---- DATA ----
raw_ng   = read_excel(file.path(data_dir, "NGc1_23042026.xlsx"))
raw_ttf  = read_excel(file.path(data_dir, "TFMBMc1_23042026.xlsx"))
raw_ho   = read_excel(file.path(data_dir, "HOc1_23042026.xlsx"))
raw_dxy  = read_excel(file.path(data_dir, "DXY_23042026.xlsx"))

# Here we are reversing the order since the basic dataset is from the most recent to the oldest
raw_ng   = raw_ng[nrow(raw_ng):1,   ]
raw_ttf  = raw_ttf[nrow(raw_ttf):1, ]
raw_ho   = raw_ho[nrow(raw_ho):1,   ]
raw_dxy  = raw_dxy[nrow(raw_dxy):1, ]

px_ng   = xts(raw_ng$Close,  order.by = as.Date(raw_ng$Date));  colnames(px_ng)  = "NG"
px_ttf  = xts(raw_ttf$Close, order.by = as.Date(raw_ttf$Date)); colnames(px_ttf) = "TTF"
px_ho   = xts(raw_ho$Close,  order.by = as.Date(raw_ho$Date));  colnames(px_ho)  = "HO"
px_dxy  = xts(raw_dxy$Close, order.by = as.Date(raw_dxy$Date)); colnames(px_dxy) = "DXY"

# Merging all 4 series into 1 keeping only the common dates
all_prices = merge(px_ng, px_ttf, px_ho, px_dxy, join = "inner")
all_prices = na.omit(all_prices)

cat("Panel dimensions (T x k):", dim(all_prices), "\n")
cat("Date range:", as.character(range(index(all_prices))), "\n")
print(basicStats(all_prices))

# Compute log returns and rename the various columns
log_ret = diff(log(all_prices))
log_ret = na.omit(log_ret)
colnames(log_ret) = c("rNG", "rTTF", "rHO", "rDXY")

cat("\nLog returns dimensions:", dim(log_ret), "\n")
print(basicStats(log_ret))

rt = as.matrix(log_ret)

rNG  = rt[, "rNG"]
rTTF = rt[, "rTTF"]
rHO  = rt[, "rHO"]
rDXY = rt[, "rDXY"]

dates_px = index(all_prices)
dates_rt = index(log_ret)

# ---- PLOTS ----
par(mfrow = c(4, 1))
plot(dates_px, as.numeric(all_prices$NG),  type = "l", col = "blue",       main = "NG   (USD/MMBtu)", ylab = "Price", xlab = "")
plot(dates_px, as.numeric(all_prices$TTF), type = "l", col = "darkorange", main = "TTF  (USD/MMBtu)",   ylab = "Price", xlab = "")
plot(dates_px, as.numeric(all_prices$HO),  type = "l", col = "red",        main = "HO   (USD/gal)",  ylab = "Price", xlab = "")
plot(dates_px, as.numeric(all_prices$DXY), type = "l", col = "purple",     main = "DXY  (Index)",    ylab = "Price", xlab = "")
par(mfrow = c(1, 1))

par(mfrow = c(4, 1))
plot(dates_rt, rNG,  type = "l", col = "blue",       main = "rNG  log returns", ylab = "", xlab = "")
plot(dates_rt, rTTF, type = "l", col = "darkorange", main = "rTTF log returns", ylab = "", xlab = "")
plot(dates_rt, rHO,  type = "l", col = "red",        main = "rHO  log returns", ylab = "", xlab = "")
plot(dates_rt, rDXY, type = "l", col = "purple",     main = "rDXY log returns", ylab = "", xlab = "")
par(mfrow = c(1, 1))

par(mfrow = c(3, 1))
plot(rTTF, rNG, main = "rNG vs rTTF", xlab = "rTTF", ylab = "rNG", pch = 20, cex = 0.5)
plot(rHO,  rNG, main = "rNG vs rHO",  xlab = "rHO",  ylab = "rNG", pch = 20, cex = 0.5)
plot(rDXY, rNG, main = "rNG vs rDXY", xlab = "rDXY", ylab = "rNG", pch = 20, cex = 0.5)
par(mfrow = c(1, 1))

# ---- SERIES DIAGNOSTICS ----
series_diagnostics = function(series, name) {
  cat("\n###########################################################\n")
  cat("DIAGNOSTICS FOR:", name, "\n")
  cat("###########################################################\n")
  cat("\n--- Basic Statistics ---\n");              print(basicStats(series))
  cat("\n--- t-test (H0: mean = 0) ---\n");         print(t.test(series))
  cat("\n--- ADF test (H0: unit root) ---\n");      print(adf.test(series, alternative = "stationary"))
  cat("\n--- Jarque-Bera test (H0: normality) ---\n"); print(jarque.bera.test(series))
  cat("\n--- Ljung-Box test (H0: no autocorrelation, lag=10) ---\n"); print(Box.test(series, lag = 10, type = "Ljung"))
  cat("\n--- ARCH-LM test (H0: no ARCH effects, lag=10) ---\n");      print(ArchTest(series, lags = 10))
}

series_diagnostics(rNG,  "rNG  (Henry Hub)")
series_diagnostics(rTTF, "rTTF (Dutch TTF)")
series_diagnostics(rHO,  "rHO  (Heating Oil)")
series_diagnostics(rDXY, "rDXY (US Dollar Index)")

# Covariances, Correlations, Mean and Variance
cat("\n--- Pearson Correlation Matrix ---\n");  print(round(cor(rt, method = "pearson"),  4))
cat("\n--- Spearman Correlation Matrix ---\n"); print(round(cor(rt, method = "spearman"), 4))
cat("\n--- Kendall Correlation Matrix ---\n");  print(round(cor(rt, method = "kendall"),  4))
cat("\n--- Variance-Covariance Matrix ---\n");  print(round(cov(rt), 8))
cat("\n--- Sample Means (apply) ---\n");        print(apply(rt, 2, mean))
cat("\n--- Sample Variances (apply) ---\n");    print(apply(rt, 2, var))

# ACF, PACF and CCF
par(mfrow = c(4, 1))
acf(rNG,  lag.max = 20, main = "ACF: rNG")
acf(rTTF, lag.max = 20, main = "ACF: rTTF")
acf(rHO,  lag.max = 20, main = "ACF: rHO")
acf(rDXY, lag.max = 20, main = "ACF: rDXY")
par(mfrow = c(1, 1))

par(mfrow = c(4, 1))
pacf(rNG,  lag.max = 20, main = "PACF: rNG")
pacf(rTTF, lag.max = 20, main = "PACF: rTTF")
pacf(rHO,  lag.max = 20, main = "PACF: rHO")
pacf(rDXY, lag.max = 20, main = "PACF: rDXY")
par(mfrow = c(1, 1))

# Using the CCF we see some cross-correlation with HO and DXY
par(mfrow = c(3, 1))
ccf(rNG, rTTF, lag.max = 10, main = "CCF: rNG & rTTF")
ccf(rNG, rHO,  lag.max = 10, main = "CCF: rNG & rHO")
ccf(rNG, rDXY, lag.max = 10, main = "CCF: rNG & rDXY")
par(mfrow = c(1, 1))

cat("\n--- CCF values: rNG & rTTF (lag max = 5) ---\n"); print(ccf(rNG, rTTF, lag.max = 5, plot = FALSE))
cat("\n--- CCF values: rNG & rHO  (lag max = 5) ---\n"); print(ccf(rNG, rHO,  lag.max = 5, plot = FALSE))
cat("\n--- CCF values: rNG & rDXY (lag max = 5) ---\n"); print(ccf(rNG, rDXY, lag.max = 5, plot = FALSE))

# MQ Test
mq(rt, lag = 10, adj = 0)

# ---- MODEL ESTIMATION ----
var_select = VARselect(log_ret, lag.max = 30, type = "none")
print(var_select$selection)
print(var_select$criteria)

# Get the order as the best according to the AIC (BIC shows 1, does not work)
p = as.numeric(var_select$selection["AIC(n)"])

# Estimate the model excluding the constant since it has mean 0
var_model = vars::VAR(log_ret, p = p, type = "none")
summary(var_model)

# Plot of the model performance
plot(var_model)

# ---- GRANGER CAUSALITY TESTS ---
rt_df = as.data.frame(rt)

# Granger tests
cat("\nDoes rTTF Granger-cause rNG?\n"); print(grangertest(rNG ~ rTTF, order = p, data = rt_df))
cat("\nDoes rHO  Granger-cause rNG?\n"); print(grangertest(rNG ~ rHO,  order = p, data = rt_df))
cat("\nDoes rDXY Granger-cause rNG?\n"); print(grangertest(rNG ~ rDXY, order = p, data = rt_df))
# At the 10% alpha, both HO and DXY granger cause NG, whereas TTF doesn't

# Causality test for joint hypothesis
cat("\nJoint: do rTTF, rHO, rDXY jointly Granger-cause rNG?\n")
print(vars::causality(var_model, cause = c("rTTF", "rHO", "rDXY"))$Granger)
# We reject the null hypothesis, hence TTF, HO, DXY jointly cause NG

# ---- IRF and FEVD ----
# IRF and Plot
ir = vars::irf(var_model, n.ahead = 10, boot = TRUE, ci = 0.95)
plot(ir, lwd = 2)

# FEVD and Plot
vd = fevd(var_model, n.ahead = 10)
plot(vd)

cat("\nFEVD for rNG:\n");  print(round(vd$rNG,  3))
cat("\nFEVD for rTTF:\n"); print(round(vd$rTTF, 3))
cat("\nFEVD for rHO:\n");  print(round(vd$rHO,  3))
cat("\nFEVD for rDXY:\n"); print(round(vd$rDXY, 3))

# ---- RESIDUAL DIAGNOSTICS ----
# Get the residuals and link them
res_ng  = var_model$varresult$rNG$residuals
res_ttf = var_model$varresult$rTTF$residuals
res_ho  = var_model$varresult$rHO$residuals
res_dxy = var_model$varresult$rDXY$residuals
res = cbind(res_ng, res_ttf, res_ho, res_dxy)
colnames(res) = c("res_NG", "res_TTF", "res_HO", "res_DXY")

# Get the number of series and compute the adjusted degrees of freedom as k^2*p
k = ncol(rt)
adj_dof = k^2 * p

# MQ Test on the residuals, we fail to reject the null up to lag 6, then there seems to be cross-correlation in the residuals
mq(res, lag = 10, adj = adj_dof)

# Multivariate ARCH test on the residuals to check for heteroskedasticity --> We reject the null
vars::arch.test(var_model)

# ---- MODEL ESTIMATION AND REFINEMENT USING MTS ----
# Model estimation
var_mts = MTS::VAR(rt, p = p, include.mean = FALSE)

# VAR refinement using 10% as threshold (1.64)
var_mts_ref = refVAR(var_mts, thres = 1.64)

# Print the coefficients for both models to compare them
print(round(var_mts$Phi, 4))
print(round(var_mts_ref$Phi, 4))

# Get the coefficients for the natural gas equations (what we are interested in)
ng_coefs = var_mts_ref$Phi[1, ]
print(round(ng_coefs, 4))

# ---- RESIDUAL DIAGNOSTICS ----
# MTS Diag
MTSdiag(var_mts_ref, gof = 10, adj = adj_dof)

# MQ on the residuals, same as what we can see above
# There's cross correlation from lag 6 onwards
mq(var_mts_ref$residuals, lag = 10, adj = adj_dof)

# ---- BACKTEST ----
backtest_VAR = function(rt_full, p, n_out = 30) {
  T_full = nrow(rt_full)
  T_train_start = T_full - n_out
  err_var_ref = numeric(n_out)
  for (i in 1:n_out) {
    
    # Get the training data up to that date
    train = rt_full[1:(T_train_start + i - 1), ]
    
    # Get the real value from the original series
    actual_rNG = rt_full[T_train_start + i, "rNG"]
    
    # Estimate the unrestricted VAR using the p we passed and then we refine it
    m_var = MTS::VAR(train, p = p, include.mean = FALSE)
    m_var_ref = refVAR(m_var, thres = 1.64)
    
    # Forecast 1 value ahead and compute the error
    fc = VARpred(m_var_ref, h = 1)
    err_var_ref[i] = actual_rNG - fc$pred["rNG"]
  }
  # Create a list containing the errors for each step, the MSE and the RMSE. This is what the function outputs
  list(errors = data.frame(step = 1:n_out, err_var_ref = err_var_ref),
       mse = mean(err_var_ref^2),
       rmse = sqrt(mean(err_var_ref^2)))
}

# Fit an ARIMA to the series to check if our VAR performs better than the basic model
auto.arima(rNG, max.p = 10, max.q = 10, max.d = 2, ic = "aic")
arma11_model = arima(rNG, order = c(1,0,1), include.mean = FALSE)
origin = length(rNG) - 30

# Backtest for the ARMA(1,1) model
bt_arma = MTS::backtest(arma11_model, rt = rNG, orig = origin, h = 1, inc.mean = FALSE)

# Backtest for the Refined VAR(4) model
bt = backtest_VAR(rt_full = rt, p = p, n_out = 30)
cat("Backtest RMSE for the VAR(4) model:", bt$rmse, "\n")

# ---- FORECAST ----
# Get the last price as the last row of the matrix, then give the same names as the original df
last_price = as.numeric(tail(all_prices, 1))
names(last_price) = colnames(all_prices)

# Forecast 1 step ahead using the refined model
fc_ref = VARpred(var_mts_ref, h = 1)
forecast_week6 = last_price * exp(as.numeric(fc_ref$pred))
ci_lower_ref = last_price * exp(as.numeric(fc_ref$pred) - 1.96 * as.numeric(fc_ref$rmse))
ci_upper_ref = last_price * exp(as.numeric(fc_ref$pred) + 1.96 * as.numeric(fc_ref$rmse))

# Set the column names to make the output easier
names(forecast_week6) = names(ci_lower_ref) = names(ci_upper_ref) = colnames(all_prices)

# Output the results
print(last_price["NG"])
print(forecast_week6["NG"])
print(ci_lower_ref["NG"])
print(ci_upper_ref["NG"])

################################################################################
# WEEK 7 --- DATASET UP TO 30/04/2026 ---
# This week we used the same code as last week, simply updating the files
# Price prediction for 01/05/2026: 2.737
# 95% Confidence intervals: 2.45724 - 3.04834
# 01/05/2026 Close: 2.789
################################################################################

rm(list = ls())
options("scipen" = 100, "digits" = 6)

library(readxl); library(xts); library(zoo); library(fBasics); library(tseries);
library(FinTS); library(lmtest); library(vars); library(MTS); library(rugarch); library(forecast);

data_dir = "data"

# ---- DATA ----
raw_ng   = read_excel(file.path(data_dir, "NGc1_01052026.xlsx"))
raw_ttf  = read_excel(file.path(data_dir, "TFMBMc1_01052026.xlsx"))
raw_ho   = read_excel(file.path(data_dir, "HOc1_01052026.xlsx"))
raw_dxy  = read_excel(file.path(data_dir, "DXY_01052026.xlsx"))

# Here we are reversing the order since the basic dataset is from the most recent to the oldest
raw_ng   = raw_ng[nrow(raw_ng):1,   ]
raw_ttf  = raw_ttf[nrow(raw_ttf):1, ]
raw_ho   = raw_ho[nrow(raw_ho):1,   ]
raw_dxy  = raw_dxy[nrow(raw_dxy):1, ]

px_ng   = xts(raw_ng$Close,  order.by = as.Date(raw_ng$Date));  colnames(px_ng)  = "NG"
px_ttf  = xts(raw_ttf$Close, order.by = as.Date(raw_ttf$Date)); colnames(px_ttf) = "TTF"
px_ho   = xts(raw_ho$Close,  order.by = as.Date(raw_ho$Date));  colnames(px_ho)  = "HO"
px_dxy  = xts(raw_dxy$Close, order.by = as.Date(raw_dxy$Date)); colnames(px_dxy) = "DXY"

# Merging all 4 series into 1 keeping only the common dates
all_prices = merge(px_ng, px_ttf, px_ho, px_dxy, join = "inner")
all_prices = na.omit(all_prices)

cat("Panel dimensions (T x k):", dim(all_prices), "\n")
cat("Date range:", as.character(range(index(all_prices))), "\n")
print(basicStats(all_prices))

# Compute log returns and rename the various columns
log_ret = diff(log(all_prices))
log_ret = na.omit(log_ret)
colnames(log_ret) = c("rNG", "rTTF", "rHO", "rDXY")

cat("\nLog returns dimensions:", dim(log_ret), "\n")
print(basicStats(log_ret))

rt = as.matrix(log_ret)

rNG  = rt[, "rNG"]
rTTF = rt[, "rTTF"]
rHO  = rt[, "rHO"]
rDXY = rt[, "rDXY"]

dates_px = index(all_prices)
dates_rt = index(log_ret)

# ---- PLOTS ----
par(mfrow = c(4, 1))
plot(dates_px, as.numeric(all_prices$NG),  type = "l", col = "blue",       main = "NG   (USD/MMBtu)", ylab = "Price", xlab = "")
plot(dates_px, as.numeric(all_prices$TTF), type = "l", col = "darkorange", main = "TTF  (USD/MMBtu)",   ylab = "Price", xlab = "")
plot(dates_px, as.numeric(all_prices$HO),  type = "l", col = "red",        main = "HO   (USD/gal)",  ylab = "Price", xlab = "")
plot(dates_px, as.numeric(all_prices$DXY), type = "l", col = "purple",     main = "DXY  (Index)",    ylab = "Price", xlab = "")
par(mfrow = c(1, 1))

par(mfrow = c(4, 1))
plot(dates_rt, rNG,  type = "l", col = "blue",       main = "rNG  log returns", ylab = "", xlab = "")
plot(dates_rt, rTTF, type = "l", col = "darkorange", main = "rTTF log returns", ylab = "", xlab = "")
plot(dates_rt, rHO,  type = "l", col = "red",        main = "rHO  log returns", ylab = "", xlab = "")
plot(dates_rt, rDXY, type = "l", col = "purple",     main = "rDXY log returns", ylab = "", xlab = "")
par(mfrow = c(1, 1))

par(mfrow = c(3, 1))
plot(rTTF, rNG, main = "rNG vs rTTF", xlab = "rTTF", ylab = "rNG", pch = 20, cex = 0.5)
plot(rHO,  rNG, main = "rNG vs rHO",  xlab = "rHO",  ylab = "rNG", pch = 20, cex = 0.5)
plot(rDXY, rNG, main = "rNG vs rDXY", xlab = "rDXY", ylab = "rNG", pch = 20, cex = 0.5)
par(mfrow = c(1, 1))

# ---- SERIES DIAGNOSTICS ----
series_diagnostics = function(series, name) {
  cat("\n###########################################################\n")
  cat("DIAGNOSTICS FOR:", name, "\n")
  cat("###########################################################\n")
  cat("\n--- Basic Statistics ---\n");              print(basicStats(series))
  cat("\n--- t-test (H0: mean = 0) ---\n");         print(t.test(series))
  cat("\n--- ADF test (H0: unit root) ---\n");      print(adf.test(series, alternative = "stationary"))
  cat("\n--- Jarque-Bera test (H0: normality) ---\n"); print(jarque.bera.test(series))
  cat("\n--- Ljung-Box test (H0: no autocorrelation, lag=10) ---\n"); print(Box.test(series, lag = 10, type = "Ljung"))
  cat("\n--- ARCH-LM test (H0: no ARCH effects, lag=10) ---\n");      print(ArchTest(series, lags = 10))
}

series_diagnostics(rNG,  "rNG  (Henry Hub)")
series_diagnostics(rTTF, "rTTF (Dutch TTF)")
series_diagnostics(rHO,  "rHO  (Heating Oil)")
series_diagnostics(rDXY, "rDXY (US Dollar Index)")

# Covariances, Correlations, Mean and Variance
cat("\n--- Pearson Correlation Matrix ---\n");  print(round(cor(rt, method = "pearson"),  4))
cat("\n--- Spearman Correlation Matrix ---\n"); print(round(cor(rt, method = "spearman"), 4))
cat("\n--- Kendall Correlation Matrix ---\n");  print(round(cor(rt, method = "kendall"),  4))
cat("\n--- Variance-Covariance Matrix ---\n");  print(round(cov(rt), 8))
cat("\n--- Sample Means (apply) ---\n");        print(apply(rt, 2, mean))
cat("\n--- Sample Variances (apply) ---\n");    print(apply(rt, 2, var))

# ACF, PACF and CCF
par(mfrow = c(4, 1))
acf(rNG,  lag.max = 20, main = "ACF: rNG")
acf(rTTF, lag.max = 20, main = "ACF: rTTF")
acf(rHO,  lag.max = 20, main = "ACF: rHO")
acf(rDXY, lag.max = 20, main = "ACF: rDXY")
par(mfrow = c(1, 1))

par(mfrow = c(4, 1))
pacf(rNG,  lag.max = 20, main = "PACF: rNG")
pacf(rTTF, lag.max = 20, main = "PACF: rTTF")
pacf(rHO,  lag.max = 20, main = "PACF: rHO")
pacf(rDXY, lag.max = 20, main = "PACF: rDXY")
par(mfrow = c(1, 1))

# Using the CCF we see some cross-correlation with HO and DXY
par(mfrow = c(3, 1))
ccf(rNG, rTTF, lag.max = 10, main = "CCF: rNG & rTTF")
ccf(rNG, rHO,  lag.max = 10, main = "CCF: rNG & rHO")
ccf(rNG, rDXY, lag.max = 10, main = "CCF: rNG & rDXY")
par(mfrow = c(1, 1))

cat("\n--- CCF values: rNG & rTTF (lag max = 5) ---\n"); print(ccf(rNG, rTTF, lag.max = 5, plot = FALSE))
cat("\n--- CCF values: rNG & rHO  (lag max = 5) ---\n"); print(ccf(rNG, rHO,  lag.max = 5, plot = FALSE))
cat("\n--- CCF values: rNG & rDXY (lag max = 5) ---\n"); print(ccf(rNG, rDXY, lag.max = 5, plot = FALSE))

# MQ Test
mq(rt, lag = 10, adj = 0)

# ---- MODEL ESTIMATION ----
var_select = VARselect(log_ret, lag.max = 30, type = "none")
print(var_select$selection)
print(var_select$criteria)

# Get the order as the best according to the AIC (BIC shows 1, does not work)
p = as.numeric(var_select$selection["AIC(n)"])

# Estimate the model excluding the constant since it has mean 0
var_model = vars::VAR(log_ret, p = p, type = "none")
summary(var_model)

# Plot of the model performance
plot(var_model)

# ---- GRANGER CAUSALITY TESTS ---
rt_df = as.data.frame(rt)

# Granger tests
cat("\nDoes rTTF Granger-cause rNG?\n"); print(grangertest(rNG ~ rTTF, order = p, data = rt_df))
cat("\nDoes rHO  Granger-cause rNG?\n"); print(grangertest(rNG ~ rHO,  order = p, data = rt_df))
cat("\nDoes rDXY Granger-cause rNG?\n"); print(grangertest(rNG ~ rDXY, order = p, data = rt_df))
# At the 10% alpha, both HO and DXY granger cause NG, whereas TTF doesn't

# Causality test for joint hypothesis
cat("\nJoint: do rTTF, rHO, rDXY jointly Granger-cause rNG?\n")
print(vars::causality(var_model, cause = c("rTTF", "rHO", "rDXY"))$Granger)
# We reject the null hypothesis, hence TTF, HO, DXY jointly cause NG

# ---- IRF and FEVD ----
# IRF and Plot
ir = vars::irf(var_model, n.ahead = 10, boot = TRUE, ci = 0.95)
plot(ir, lwd = 2)

# FEVD and Plot
vd = fevd(var_model, n.ahead = 10)
plot(vd)

cat("\nFEVD for rNG:\n");  print(round(vd$rNG,  3))
cat("\nFEVD for rTTF:\n"); print(round(vd$rTTF, 3))
cat("\nFEVD for rHO:\n");  print(round(vd$rHO,  3))
cat("\nFEVD for rDXY:\n"); print(round(vd$rDXY, 3))

# ---- RESIDUAL DIAGNOSTICS ----
# Get the residuals and link them
res_ng  = var_model$varresult$rNG$residuals
res_ttf = var_model$varresult$rTTF$residuals
res_ho  = var_model$varresult$rHO$residuals
res_dxy = var_model$varresult$rDXY$residuals
res = cbind(res_ng, res_ttf, res_ho, res_dxy)
colnames(res) = c("res_NG", "res_TTF", "res_HO", "res_DXY")

# Get the number of series and compute the adjusted degrees of freedom as k^2*p
k = ncol(rt)
adj_dof = k^2 * p

# MQ Test on the residuals, we fail to reject the null up to lag 6, then there seems to be cross-correlation in the residuals
mq(res, lag = 10, adj = adj_dof)

# Multivariate ARCH test on the residuals to check for heteroskedasticity --> We reject the null
vars::arch.test(var_model)

# ---- MODEL ESTIMATION AND REFINEMENT USING MTS ----
# Model estimation
var_mts = MTS::VAR(rt, p = p, include.mean = FALSE)

# VAR refinement using 10% as threshold (1.64)
var_mts_ref = refVAR(var_mts, thres = 1.64)

# Print the coefficients for both models to compare them
print(round(var_mts$Phi, 4))
print(round(var_mts_ref$Phi, 4))

# Get the coefficients for the natural gas equations (what we are interested in)
ng_coefs = var_mts_ref$Phi[1, ]
print(round(ng_coefs, 4))

# ---- RESIDUAL DIAGNOSTICS ----
# MTS Diag
MTSdiag(var_mts_ref, gof = 10, adj = adj_dof)

# MQ on the residuals, same as what we can see above
# There's cross correlation from lag 6 onwards
mq(var_mts_ref$residuals, lag = 10, adj = adj_dof)

# ---- BACKTEST ----
backtest_VAR = function(rt_full, p, n_out = 30) {
  T_full = nrow(rt_full)
  T_train_start = T_full - n_out
  err_var_ref = numeric(n_out)
  for (i in 1:n_out) {
    
    # Get the training data up to that date
    train = rt_full[1:(T_train_start + i - 1), ]
    
    # Get the real value from the original series
    actual_rNG = rt_full[T_train_start + i, "rNG"]
    
    # Estimate the unrestricted VAR using the p we passed and then we refine it
    m_var = MTS::VAR(train, p = p, include.mean = FALSE)
    m_var_ref = refVAR(m_var, thres = 1.64)
    
    # Forecast 1 value ahead and compute the error
    fc = VARpred(m_var_ref, h = 1)
    err_var_ref[i] = actual_rNG - fc$pred["rNG"]
  }
  # Create a list containing the errors for each step, the MSE and the RMSE. This is what the function outputs
  list(errors = data.frame(step = 1:n_out, err_var_ref = err_var_ref),
       mse = mean(err_var_ref^2),
       rmse = sqrt(mean(err_var_ref^2)))
}

# Fit an ARIMA to the series to check if our VAR performs better than the basic model
auto.arima(rNG, max.p = 10, max.q = 10, max.d = 2, ic = "aic")
arma11_model = arima(rNG, order = c(1,0,1), include.mean = FALSE)
origin = length(rNG) - 30

# Backtest for the ARMA(1,1) model
bt_arma = MTS::backtest(arma11_model, rt = rNG, orig = origin, h = 1, inc.mean = FALSE)

# Backtest for the Refined VAR(4) model
bt = backtest_VAR(rt_full = rt, p = p, n_out = 30)
cat("Backtest RMSE for the VAR(4) model:", bt$rmse, "\n")

# ---- FORECAST ----
# Get the last price as the last row of the matrix, then give the same names as the original df
last_price = as.numeric(tail(all_prices, 1))
names(last_price) = colnames(all_prices)

# Forecast 1 step ahead using the refined model
fc_ref = VARpred(var_mts_ref, h = 1)
forecast_week7 = last_price * exp(as.numeric(fc_ref$pred))
ci_lower_ref = last_price * exp(as.numeric(fc_ref$pred) - 1.96 * as.numeric(fc_ref$rmse))
ci_upper_ref = last_price * exp(as.numeric(fc_ref$pred) + 1.96 * as.numeric(fc_ref$rmse))

# Set the column names to make the output easier
names(forecast_week7) = names(ci_lower_ref) = names(ci_upper_ref) = colnames(all_prices)

# Output the results
print(last_price["NG"])
print(forecast_week7["NG"])
print(ci_lower_ref["NG"])
print(ci_upper_ref["NG"])

