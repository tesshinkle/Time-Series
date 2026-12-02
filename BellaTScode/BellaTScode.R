#Bella Hallstead TS code

library(tidyverse)
library(TSA)

library(readr)
basotho_wool <- read_csv("basotho_wool.csv")

basotho_wool = basotho_wool |>
  arrange(ref_year, ref_month)

basotho_wool = basotho_wool |>
  select(ref_year, ref_month, net_wgt) |>
  group_by(ref_year, ref_month) |>
  summarise(total_wgt = sum(net_wgt, na.rm = TRUE), .groups = "drop")

ts_wool = ts(basotho_wool$total_wgt,
  start = c(basotho_wool$ref_year[1], basotho_wool$ref_month[1]),
  frequency = 12)

basotho_woolred = basotho_wool |>
  filter(ref_year >= 2013)

ts_woolred = ts(basotho_woolred$total_wgt,
                start = c(basotho_wool$ref_year[1], basotho_wool$ref_month[1]),
                frequency = 12)

par(mfrow=c(1,1))
ts.plot(ts_wool)
ts.plot(ts_woolred)
#Appears to have an upward trend along with the seasonal trend. 
#Cannot tell much about the variance from this plot.
acf(as.numeric(ts_wool),lag.max=36) 
#peaks at lags 12, 24, 36. To be expected for seasonal relationship with s=12

## Fitting data with the deterministic model (seasonal mean + linear trend)
month.=season(ts_wool)# period added to improve table display
deterfit<-lm(ts_wool~month.-1+time(ts_wool))
summary(deterfit)
Residual<-rstudent(deterfit)
par(mfrow=c(1,2))
ts.plot(Residual) # TS plot of the residuals
acf(Residual)     # sample ACF of the residuals

#after playing around with the co2 data, I do not think our data has a stochastic trend
#the trend in the co2 data is still visible after taking the seasonal difference,ours is not
#I would ignore anything that involves the first difference, but ill keep it in the code
par(mfrow=c(1,1))
ts.plot(diff(ts_wool)) #First Difference
#Mean appears to be constant
#There are some bigger jumps, but overall variance appears to be constant
#Seasonal trend is still obvious
#(and looks worse if you take the log)
acf(diff(ts_wool),lag.max=36)
#Only Significant lags (other than 1) are 12, 24, 36
#Seasonal trend still present

ts.plot(diff(diff(ts_wool),lag=12)) #First Difference and Seasonal Difference
sdiffdiff <- diff(diff(ts_wool),lag=12)
par(mfrow=c(1,2))
acf(sdiffdiff, lag.max=36)
pacf(sdiffdiff, lag.max=36)
eacf(sdiffdiff)

par(mfrow=c(1,1))
ts.plot(diff(ts_wool,lag=12)) #Seasonal Difference
#No more obvious trend
#potential variance issue
sdiff <- diff(ts_wool, lag = 12)
par(mfrow=c(1,2))
acf(as.numeric(sdiff), lag.max=36)
pacf(as.numeric(sdiff), lag.max=36)
#these look like AR(1) maybe MA(2)
eacf(sdiff)
#ignoring higher order models, AR(1), MA(2), ARMA(2,1), ARMA(1,2)

par(mfrow=c(1,1))
ts.plot(diff(log(ts_wool),lag=12)) #Seasonal Difference of log 
#I think this probably looks better than just the seasonal difference
sdifflog <- diff(log(ts_wool), lag = 12)
par(mfrow=c(1,2))
acf(as.numeric(sdifflog), lag.max = 36)
pacf(as.numeric(sdifflog), lag.max = 36)
#same as before, I think it looks like AR(1) or MA(2)
eacf(sdifflog)
#This looks much nicer than before. I would think AR(1), MA(2), and ARMA(1,1)
#Should be our candidate models. Ignoring the possibility for seasonal AR or MA 
#I personally think seasonal difference of log is our winner 
#And this is what I will use for the rest of the project stuff

#Starting by only using seasonal difference and no seasonal AR/MA terms
## Fitting ARIMA(1,0,0)*(0,1,0)12 model
ar1.010s=arima(log(ts_wool),order=c(1,0,0),seasonal=list(order=c(0,1,0),period=12))
ar1.010s

## Fitting ARIMA(0,0,2)*(0,1,0)12 model
ma2.010s=arima(log(ts_wool),order=c(0,0,2),seasonal=list(order=c(0,1,0),period=12))
ma2.010s

## Fitting ARIMA(1,0,1)*(0,1,0)12 model
arma11.010s=arima(log(ts_wool),order=c(1,0,1),seasonal=list(order=c(0,1,0),period=12))
arma11.010s

AIC(ar1.010s);BIC(ar1.010s)
AIC(ma2.010s);BIC(ma2.010s)
AIC(arma11.010s);BIC(arma11.010s)
#ARIMA(1,0,0)*(0,1,0)12 has the lower AIC/BIC
#Now I want to shift our candidate models to 
#ARIMA(1,0,0)*(0,1,0)12, ARIMA(1,0,0)*(1,1,0)12, and ARMA(1,0)*(1,0)12

## Fitting ARIMA(1,0,0)*(1,1,0)12 model
ar1.110s=arima(log(ts_wool),order=c(1,0,0),seasonal=list(order=c(1,1,0),period=12))
ar1.110s

## Fitting ARMA(1,0)*(1,0)12 model
ar1.100s=arima(log(ts_wool),order=c(1,0,0),seasonal=list(order=c(1,0,0),period=12))
ar1.100s

## Fitting ARIMA(1,0,0)*(1,1,1)12 model
ar1.111s=arima(log(ts_wool),order=c(1,0,0),seasonal=list(order=c(1,1,1),period=12))
ar1.111s

## Fitting ARIMA(1,0,0)*(0,1,1)12 model
ar1.011s=arima(log(ts_wool),order=c(1,0,0),seasonal=list(order=c(0,1,1),period=12))
ar1.011s

Rar1.011s=arima(log(ts_woolred),order=c(1,0,0),seasonal=list(order=c(0,1,1),period=12))
Rar1.011s

AIC(ar1.010s);BIC(ar1.010s)
AIC(ar1.110s);BIC(ar1.110s)
AIC(ar1.100s);BIC(ar1.100s)
#ARIMA(1,0,0)*(1,1,0)12 appears to be the best based on AIC/BIC

## Residual plot from the  best model (ar1.110s) Model
par(mfrow=c(1,1))
plot(window(rstandard(ar1.110s)),
     ylab='Standardized Residuals',type='o')
abline(h=0)
#those look weird to me

tsdiag(ar1.110s,gof.lag=15,omit.initial=F)
qqnorm(rstandard(ar1.110s))
shapiro.test(rstandard(ar1.110s))

plot(ar1.110s,n1=c(2010,1),n.ahead=24,xlab='Year',type='o') #full graph
plot(ar1.110s,n1=c(2020,1),n.ahead=24,xlab='Year',type='o') #reduced graph 

#I need to clean up my code before we add it to the report but I wanted my comments 
#to more-so make since to y'all than to Pathak
#But I think this is the right approach, maybe

qqnorm(rstandard(Rar1.011s))
shapiro.test(rstandard(Rar1.011s))
