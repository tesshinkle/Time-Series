#Time Series Project code -- Tess
require(tidyverse)
require(TSA)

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

plot(ts_wool)

acf(ts_wool, lag.max = 36) #strong seasonal trend going on
acf(as.numeric(ts_wool), lag.max = 36)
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
ts.plot(Residual) # TS plot of the residuals
acf(Residual, lag.max = 36) 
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

