library(forecast)
library(tseries)
library(astsa)
library(FinTS)
library(fGarch)
library(rugarch)
library(MASS)
# LYNX

data("lynx")
plot(lynx, main = "Annual Canadian Lynx Trappings", ylab = "Number of Lynx", xlab = "Year")
plot(log(lynx))
lly = log(lynx)

n = length(lynx)
m = floor(n*0.8)
train = lly[1:m]
test = lly[(m+1):n]
trts = ts(train, start = c(1821), frequency = 1)
tets = ts(test, start = c(1913), frequency = 1)

acf(trts,lag.max = 100)
pacf(trts,lag.max = 100)

#p = 2, q = 2
auto.arima(trts)
f1 = Arima(trts, order = c(2,0,0), include.mean = TRUE, method = "ML")
f2 = Arima(trts, order = c(1,0,2), include.mean = TRUE, method = "ML")
f3 = Arima(trts, order = c(2,0,1), include.mean = TRUE, method = "ML")
f4 = Arima(trts, order = c(2,0,2), include.mean = TRUE, method = "ML")
f5 = Arima(trts, order = c(2,0,3), include.mean = TRUE, method = "ML")
f6 = Arima(trts, order = c(3,0,3), include.mean = TRUE, method = "ML")
f1$aic
f2$aic
f3$aic
f4$aic
f5$aic
f6$aic

checkresiduals(f6)
r = residuals(f6)
acf(r, lag.max = 100)

fc = forecast(f6, h = n-m)
plot(fc)

point_forecast = as.numeric(fc$mean)
actual = as.numeric(tets)
rmse = sqrt(mean((point_forecast-actual)^2))
rmse

rsq = r^2
acf(rsq, lag.max = 100)
ArchTest(r, lags = 10)
fg = garchFit(~garch(1,1) , data = r, trace = FALSE, include.mean = FALSE)
summary(fg)


#jj

data("JohnsonJohnson")
plot(JohnsonJohnson, main = "Quarterly Earnings per Share of Johnson & Johnson")
lj = log(JohnsonJohnson)
acf(lj, lag.max = 100)
plot(lj)

n = length(lj)
m=floor(n*0.8)
start(lj)
end(lj)
t = lj[1:m]
te = lj[(m+1):n]
train= ts(t,start= c(1960,1),frequency = 4)
test = ts(te, end = c(1980,4), frequency = 4)

dt = diff(train)
plot(dt)
acf(dt, lag.max = 200)
pacf(dt, lag.max = 200)
dsdt = diff(dt,lag = 4) #d=1 D=1
acf(dsdt, lag.max = 200) #q=0,1 Q=0,1
pacf(dsdt, lag.max = 200) #p=0,1 P=0,1
plot(dsdt)
adf.test(dsdt)
ds = diff(train, lag = 4)
plot(ds)
acf(ds, lag.max = 200)
pacf(ds, lag.max = 200)
adf.test(dsdt)


f1=Arima(train, order=c(0,1,0), seasonal = c(0,1,0), include.drift = FALSE, method = "ML")
f2=Arima(train, order=c(1,1,0), seasonal = c(1,1,0), include.drift = F, method = "ML")
f3=Arima(train, order=c(0,1,1), seasonal = c(0,1,1), include.drift = F, method = "ML")
f4=Arima(train, order=c(1,1,1), seasonal = c(1,1,1), include.drift = F, method = "ML")
f5=Arima(train, order=c(1,1,0), seasonal = c(0,1,1), include.drift = F, method = "ML")
f6=Arima(train, order=c(0,1,1), seasonal = c(1,1,0), include.drift = F, method = "ML")
f7=Arima(train, order=c(1,1,1), seasonal = c(0,1,1), include.drift = F, method = "ML")
f8=Arima(train, order=c(1,1,1), seasonal = c(1,1,0), include.drift = F, method = "ML")
f9=Arima(train, order=c(1,1,0), seasonal = c(1,1,1), include.drift = F, method = "ML")
f10=Arima(train, order=c(1,0,1), seasonal = c(0,1,0), include.drift = T, method = "ML")

aic = data.frame(model = c("f1","f2","f3","f4","f5","f6","f7","f8","f9","f10"), aic = c(f1$aic,f2$aic,f3$aic,f4$aic,f5$aic,f6$aic,f7$aic,f8$aic,f9$aic,f10$aic))
aic
which.min(aic$aic)

checkresiduals(f6)

fc = forecast(f6, h = n-m)
plot(fc)
point = as.numeric(fc$mean)
actual = as.numeric(test)
rmse = sqrt(mean((point-actual)^2))

#nyse

nyse
plot(nyse)
acf(nyse, lag.max = 200)
pacf(nyse, lag.max = 200) 
auto.arima(nyse)
f1 = Arima(nyse, order = c(1,0,1), include.mean = TRUE, method = "ML")
f2 = Arima(nyse, order = c(2,0,1), include.mean = TRUE, method = "ML")
f3 = Arima(nyse, order = c(1,0,2), include.mean = TRUE, method = "ML")
f4 = Arima(nyse, order = c(2,0,2), include.mean = TRUE, method = "ML")
f5 = Arima(nyse, order = c(3,0,2), include.mean = TRUE, method = "ML")
aic = data.frame(model = c("f1","f2","f3","f4","f5"), aic = c(f1$aic,f2$aic,f3$aic,f4$aic,f5$aic))
aic

checkresiduals(f4)
r=residuals(f4)
acf(r, lag.max = 200)
r2=r^2
acf(r2, lag.max = 200)
ArchTest(r)

fg = garchFit(~garch(1,1), data=r, include.mean = F, trace = F)
summary(fg)

rg1 = residuals(fg, standardize = T)
ArchTest(rg1)
acf(rg1)
Box.test(rg1, lag = 12, type = "Ljung-Box")

#accdeaths

accdeaths
plot(accdeaths)
adf.test(accdeaths)

n = length(accdeaths)
m=floor(n*0.8)
start(accdeaths)
end(accdeaths)
t = accdeaths[1:m]
te = accdeaths[(m+1):n]
train= ts(t,start= c(1973,1),frequency = 12)
test = ts(te, end = c(1978,12), frequency = 12)

ds = diff(train, lag = 12)
plot(ds)
acf(ds, lag.max = 200)
dsdt = diff(ds) #d=1D=1
plot(dsdt)
acf(dsdt, lag.max = 200)
dt=diff(train)
plot(dt)
acf(dsdt, lag.max = 200) #q=0,1 Q=0,1
pacf(dsdt, lag.max = 200) #p=0,1 P=0,1
adf.test(dsdt)

auto.arima(train)
f1 = Arima(accdeaths, order = c(0,1,0), seasonal = c(0,1,0), include.drift = FALSE, method = "ML")
f2 = Arima(train, order = c(0,1,1), seasonal = c(0,1,1), include.drift = FALSE, method = "ML")
f3 = Arima(accdeaths, order = c(1,1,1), seasonal = c(1,1,1), include.drift = FALSE, method = "ML")

aic= data.frame(model = c("f1","f2","f3"), aic = c(f1$aic,f2$aic,f3$aic))
aic

checkresiduals(f2,lag=12)
adf.test(f2$residuals, alternative = "stationary")

fc = forecast(f2, h = n-m)
plot(fc)
point = as.numeric(fc$mean)
actual = as.numeric(test)
rmse = sqrt(mean((point-actual)^2))
rmse

r= residuals(f2)
acf(r, lag.max = 200)
r2 = r^2
acf(r2, lag.max = 200)
ArchTest(r, lags = 12)
