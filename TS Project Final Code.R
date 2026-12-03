require(tidyverse)
require(TSA)
require(bbmle)
require(gt)

library(readr)

basotho_wool = read_csv("basotho_wool.csv")

basotho_wool = basotho_wool |>
  select(ref_year, ref_month, net_wgt) |>
  group_by(ref_year, ref_month) |>
  summarise(total_wgt = sum(net_wgt, na.rm = TRUE), .groups = "drop")

ts_wool = basotho_wool |>
  select(total_wgt)

ts_wool = ts(ts_wool)

ts_wool = ts(ts_wool, start = c(2010, 1), frequency = 12)

#original data plots
plot(ts_wool, ylab = "Total Weight", main = "TS plot of Wool Data")

acf(as.numeric(ts_wool), lag.max = 36, main = "ACF of Wool Data")

#detrending
month.=season(ts_wool)# period added to improve table display
deterfit<-lm(ts_wool~month.-1+time(ts_wool))
summary(deterfit)
Residual<-rstudent(deterfit)
par(mfrow = c(1,2))
ts.plot(Residual, main = "Residuals of the Deterministic Model") # TS plot of the residuals
acf(Residual, lag.max = 36, main = "ACF of the Residuals of Deterministic Model") 


#looking at the seasonal difference
plot(diff(ts_wool, lag = 12), main = "TS plot of Seasonal Difference")

par(mfrow = c(1,2))
acf(as.numeric(diff(ts_wool, lag = 12)), lag.max = 36, main = " ")
pacf(as.numeric(diff(ts_wool, lag = 12)), lag.max = 36, main = " ")
par(mfrow = c(1,1))
eacf(as.numeric(diff(ts_wool, lag = 12)))

#looking at the log transform
plot(diff(log(ts_wool), lag = 12), main = "TS plot of Seasonal Difference with Log Transform")
par(mfrow = c(1,2))
acf(as.numeric(diff(log(ts_wool), lag = 12)), lag.max = 36, main = " ")
pacf(as.numeric(diff(log(ts_wool), lag = 12)), lag.max = 36, main = " ")
par(mfrow = c(1,1))
eacf(as.numeric(diff(log(ts_wool), lag = 12)))

#creating models
woolmod1 = arima(log(ts_wool),order=c(1,0,0),seasonal=list(order=c(0,1,1),period=12)) 
woolmod1
woolmod2 = arima(log(ts_wool),order=c(1,0,0),seasonal=list(order=c(1,1,0), period=12))
woolmod2
woolmod3 = arima(log(ts_wool),order=c(1,0,1),seasonal=list(order=c(1,1,1), period=12))
woolmod3

#comparing models
AICtab(woolmod1, woolmod2, woolmod3, delta = TRUE, 
       base = TRUE);BICtab(woolmod1, woolmod2, woolmod3, delta = TRUE, base = TRUE)

#checking assumption/diagnostics
plot(window(rstandard(woolmod1),start=c(2011,1)),
     ylab='Standardized Residuals',type='o')
abline(h=0)

tsdiag(woolmod1,gof.lag=15,omit.initial=F)

shapiro.test(rstandard(woolmod1))

#forecasting
plot(woolmod1,n1=c(2011,1),n.ahead=24,xlab='Year',type='o',ylab='Net Weight of Wool')
plot(woolmod1,n1=c(2020,1),n.ahead=24,xlab='Year',type='o',ylab='Net Weight of Wool')

woolmod1.pr = predict(woolmod1,n.ahead=12) # Forecasting TS at 12 future time points
forecast=woolmod1.pr$pred;se=woolmod1.pr$se
l<-forecast-1.96*se
u<-forecast+1.96*se
data.frame(forecast,se,l,u) |>
  gt()
