#Time Series Project code -- Tess
require(tidyverse)
require(TSA)
require(bbmle)

library(readr)
basotho_wool <- read_csv("basotho_wool.csv")

basotho_wool = basotho_wool |>
  select(ref_year, ref_month, net_wgt) |>
  group_by(ref_year, ref_month) |>
  summarise(total_wgt = sum(net_wgt, na.rm = TRUE), .groups = "drop")

ts_wool = basotho_wool |>
  select(total_wgt)

ts_wool = ts(ts_wool)

ts_wool <- ts(ts_wool, start = c(2010, 1), frequency = 12)

plot(ts_wool, ylab = "Total Weight", main = "TS plot of Wool Data")

acf(ts_wool, lag.max = 36) #strong seasonal trend going on
acf(as.numeric(ts_wool), lag.max = 36, main = "ACF of Wool Data")
acf(diff(ts_wool), lag.max =36)

pacf(ts_wool)

eacf(ts_wool)

ts.plot(diff(ts_wool))


month.=season(ts_wool)# period added to improve table display
deterfit<-lm(ts_wool~month.-1+time(ts_wool))
summary(deterfit)
# the plot of the residuals from the deterministic model still shows a temporal pattern
# the ACF of the residuals also still shows a temporal pattern
Residual<-rstudent(deterfit)
ts.plot(Residual, main = "Residuals of the Deterministic Model") # TS plot of the residuals
acf(Residual, lag.max = 36, main = "ACF of the Residuals of Deterministic Model") 
#because there is still a trend going on the data is not deterministic

#talking the first difference
plot(diff(ts_wool),ylab='First Difference of CO2',xlab='Time')
acf(as.vector(diff(ts_wool)),lag.max=36) # we still have surviving correlations at lags 12,24, and 36

diff_diff<-diff(diff(ts_wool),lag=12)
ts.plot(diff_diff)
acf(as.vector(diff_diff), lag.max = 36) # Sample ACF
pacf(as.vector(diff_diff), lag.max = 36) # Sample PACF
eacf(as.vector(diff_diff))
#The ACF appears to cut off while the PACF appears to trail off thus an MA model appears to be the best fit

woolma=arima(ts_wool,order=c(0,1,1),seasonal=list(order=c(0,1,1),period=12))
woolma
woolma2=arima(ts_wool,order=c(0,1,2),seasonal=list(order=c(0,1,2), period=12))
woolma2
woolarma = arima(ts_wool,order=c(1,1,1),seasonal=list(order=c(1,1,1), period=12))
woolarma
woolma4 = arima(ts_wool,order=c(0,1,4),seasonal=list(order=c(0,1,4), period=12))
woolma4
woolar = arima(ts_wool,order=c(1,0,0),seasonal=list(order=c(1,1,0),period=12))
woolar 

plot(window(rstandard(woolarma),start=c(2011,1)),
     ylab='Standardized Residuals',type='o')
abline(h=0)

tsdiag(woolarma,gof.lag=15,omit.initial=F) 
#we have a surviving correlation at month five and significant p-values starting at lag 4
shapiro.test(rstandard(woolarma)) #does not satisfy normality

plot(woolarma,n1=c(2011,1),n.ahead=24,xlab='Year',type='o',ylab='CO2 Levels')
#I don't know how I feel about this plot

##Trying another approach----

plot(ts_wool)
acf(ts_wool, lag.max = 36)
pacf(ts_wool, lag.max = 36)
#A slowly decaying ACF could potentially use a difference.

plot(log(ts_wool))

monthplot(ts_wool)

acf(as.numeric(log(ts_wool)), lag.max = 36)
#The ACF of the log transformed data shows a seasonal trend at every 12 months and trails off
pacf(as.numeric(log(ts_wool)), lag.max = 36)
#The PACF cuts off, from this an AR model seems appropriate.

#looking at the first difference
plot(diff(log(ts_wool)))
acf(as.numeric(diff(log(ts_wool))),lag.max = 36)
pacf(as.numeric(diff(log(ts_wool))), lag.max = 36)
#The ACF of the difference data appears to cut off while the PACF appears to trail off indicating an MA model
eacf(as.numeric(diff(log(ts_wool))))

#looking at the seasonal difference
plot(diff(ts_wool, lag = 12), main = "TS plot of Seasonal Difference")

par(mfrow = c(1,2))
acf(as.numeric(diff(ts_wool, lag = 12)), lag.max = 36, main = " ")
pacf(as.numeric(diff(ts_wool, lag = 12)), lag.max = 36, main = " ")
par(mfrow = c(1,1))

#looking at the log transform
plot(diff(log(ts_wool), lag = 12), main = "TS plot of Seasonal Difference with Log Transform")
par(mfrow = c(1,2))
acf(as.numeric(diff(log(ts_wool), lag = 12)), lag.max = 36, main = " ")
pacf(as.numeric(diff(log(ts_wool), lag = 12)), lag.max = 36, main = " ")
par(mfrow = c(1,1))
#The ACF appears to trail off and the PACF appears to cut off indicating an AR model
eacf(as.numeric(diff(log(ts_wool), lag = 12)))

#looking at the differences combined
plot(diff(diff(log(ts_wool)), lag = 12))
acf(as.numeric(diff(diff(log(ts_wool)), lag = 12)), lag.max = 36)
pacf(as.numeric(diff(diff(log(ts_wool)), lag = 12)), lag.max = 36)
eacf(diff(diff(log(ts_wool)), lag = 12))

#potential models
woolmod1 = arima(log(ts_wool),order=c(1,0,0),seasonal=list(order=c(0,1,1),period=12)) 
woolmod1
woolmod2 = arima(log(ts_wool),order=c(1,0,0),seasonal=list(order=c(1,1,0), period=12))
woolmod2
woolmod3 = arima(log(ts_wool),order=c(1,0,1),seasonal=list(order=c(1,1,1), period=12))
woolmod3
woolmod4 = arima(log(ts_wool),order=c(0,1,1),seasonal=list(order=c(0,1,1), period=12))
woolmod4
woolmod5 = arima(log(ts_wool),order=c(1,1,0),seasonal=list(order=c(1,1,0),period=12))
woolmod5 
woolmod6 = arima(log(ts_wool),order=c(1,1,1),seasonal=list(order=c(1,1,1),period=12))
woolmod6 

#AIC table of all models and Bella's preferred model ar1.110s, 
#Bella's ar1.110s model is the same as woolmod2
AICtab(woolmod1,woolmod2,woolmod3,woolmod4,woolmod5,woolmod6, ar1.110s, delta = TRUE, base = TRUE)
#From the AICtab, woolmod1 appears to be the best fit which is an ARIMA(1,0,0)x(0,1,1) 
#and has an AIC of 600.78, the 600.78 is pulled from the model summary itself since the 
#AICtab has a slightly different AIC but I'm not too concerned


AICtab(woolmod1, woolmod2, woolmod3, delta = TRUE, base = TRUE)

plot(window(rstandard(woolmod1),start=c(2011,1)),
     ylab='Standardized Residuals',type='o')
abline(h=0)

tsdiag(woolmod1,gof.lag=15,omit.initial=F)
#There are no surviving correlations in the ACF of the residuals, which is what we want. 
#The p-values for th Ljung-Box test are all greater than 0.05 which is also what we want.
#Overall this is a good model so far
shapiro.test(rstandard(woolmod1))
qqnorm(rstandard(woolmod1))
hist(rstandard(woolmod1))
#the data fails to satisfy normality assumption

shapiro.test(rstandard(woolmod2))
shapiro.test(rstandard(woolmod3))

plot(woolmod1,n1=c(2011,1),n.ahead=24,xlab='Year',type='o',ylab='Net Weight of Wool')
plot(woolmod1,n1=c(2020,1),n.ahead=24,xlab='Year',type='o',ylab='Net Weight of Wool')


woolmod1.pr<-predict(woolmod1,n.ahead=12) # Forecasting TS at 12 future time points
forecast=woolmod1.pr$pred;se=woolmod1.pr$se
l<-forecast-1.96*se
u<-forecast+1.96*se
data.frame(forecast,se,l,u) |>
  gt()
