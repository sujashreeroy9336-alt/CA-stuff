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

library(astsa)

plot(star, lwd=2)
n = length(star)

P = Mod(2*fft(star)/n)^2

Fr = (0:(n-1))/n

plot(Fr[2:50], P[2:50],
     type="o", xlab="Frequency",
     ylab="Periodogram", pch=20, lwd=2)

library(astsa)
soi
plot(soi)


x1 = 2*cos(2*pi*(1:100)*6/100) + 3*sin(2*pi*(1:100)*6/100)
x2 = 4*cos(2*pi*(1:100)*10/100) + 5*sin(2*pi*(1:100)*10/100)
x3 = 6*cos(2*pi*(1:100)*40/100) + 7*sin(2*pi*(1:100)*40/100)
x =x1+x2+x3
par(mfrow=c(2,2))
plot.ts(x1,ylim=c(-10,10),main="x1")
plot.ts(x2,ylim=c(-10,10),main="x2")
plot.ts(x3,ylim=c(-10,10),main="x3")
plot.ts(x,ylim=c(-10,10),main="x")
P = abs(2*fft(x)/100)^2
Fr=0:99/100

plot(Fr,P,type="o",xlab="Frequency",ylab="Periodogram",main="Periodogram of x")

# ============================================
# SPECTRAL DENSITY OF WHITE NOISE (sigma^2 = 1)
# ============================================
# gamma(0) = sigma^2 = 1
# gamma(h) = 0 for h != 0
#
# f(w) = sum_h gamma(h)*exp(-2*pi*i*h*w)
#      = gamma(0) = sigma^2 = 1  (flat for all w)

# --- Plot theoretical spectral density ---
w <- seq(-0.5, 0.5, length.out = 1000)
f <- rep(1, length(w))              # flat spectrum, sigma^2 = 1

plot(w, f, type="l", lwd=2, col="blue",
     ylim = c(0, 2),
     xlab = expression(omega),
     ylab = expression(f(omega)),
     main = expression("Spectral Density of White Noise ("*sigma^2*"= 1)"))
abline(h = 1, col="red", lty=2)
text(0, 1.1, expression(f(omega)==1), col="red")

# --- Verification: simulate white noise and compute periodogram ---
set.seed(42)
n  <- 500
wn <- rnorm(n, mean=0, sd=1)         # white noise, sigma^2 = 1

P_sim  <- abs(2*fft(wn)/n)^2
Fr_sim <- 0:(n-1)/n
idx    <- Fr_sim <= 0.5

plot(Fr_sim[idx], P_sim[idx], type="l", col="gray40",
     xlab=expression(omega), ylab="Periodogram",
     main="Simulated white noise periodogram vs theoretical SD")
abline(h = 1, col="red", lwd=2)      # theoretical
legend("bottom", legend=c("Simulated periodogram","Theoretical f(w)=1"),
       col=c("gray40","red"), lwd=c(1,2))

# Interpretation:
# - Theoretical spectrum is a FLAT horizontal line at height sigma^2 = 1
# - Empirical periodogram fluctuates randomly around 1
# - All frequencies contribute EQUALLY (analogy: white light)
# - No dominant frequency => purely random, no cyclic behaviour

# ============================================
# SPECTRAL DENSITY OF MA(1): X_t = W_t + 0.5*W_{t-1}
# ============================================
# Autocovariances:
#   gamma(0) = (1 + 0.5^2)*sigma^2 = 1.25*sigma^2
#   gamma(1) = gamma(-1) = 0.5*sigma^2
#   gamma(h) = 0 for |h| > 1
#
# Spectral density:
#   f(w) = sigma^2 * (1.25 + cos(2*pi*w))
#
# For sigma^2 = 1 (unit variance):
#   f(w) = 1.25 + cos(2*pi*w)
#   Max at w=0:    1.25 + 1   = 2.25
#   Min at w=±0.5: 1.25 - 1   = 0.25

# --- Plot the theoretical spectral density ---
w <- seq(-0.5, 0.5, length.out = 1000)
f <- 1.25 + cos(2*pi*w)     # sigma^2 = 1

plot(w, f, type="l", lwd=2, col="blue",
     xlab = expression(omega),
     ylab = expression(f(omega)),
     main = expression("Spectral Density of MA(1): "*X[t]==W[t]+0.5*W[t-1]),
     ylim = c(0, 2.5))
abline(h = 0, col="gray")
abline(v = 0, col="gray", lty=2)

# Mark max and min
points(0,    2.25, pch=19, col="red",  cex=1.5)
points(0.5,  0.25, pch=19, col="darkgreen", cex=1.5)
points(-0.5, 0.25, pch=19, col="darkgreen", cex=1.5)
text(0,    2.35, "max = 2.25",      pos=3, col="red")
text(0.35, 0.40, "min = 0.25",      pos=3, col="darkgreen")

# --- Verification: simulate MA(1) and compute periodogram ---
set.seed(123)
n  <- 500
wt <- rnorm(n + 1)                   # white noise, sigma^2 = 1
xt <- wt[2:(n+1)] + 0.5*wt[1:n]      # MA(1)

P_sim  <- abs(2*fft(xt)/n)^2 / n     # scaled periodogram
Fr_sim <- 0:(n-1)/n
# only keep frequencies in [0, 0.5]
idx <- Fr_sim <= 0.5

plot(Fr_sim[idx], P_sim[idx], type="l", col="gray40",
     xlab=expression(omega), ylab="Periodogram",
     main="Simulated MA(1) periodogram vs theoretical SD")
lines(w, f, col="red", lwd=2)        # theoretical
legend("bottom", legend=c("Simulated periodogram","Theoretical f(w)"),
       col=c("gray40","red"), lwd=c(1,2))

# Interpretation:
# - The empirical periodogram (noisy) follows the theoretical cosine shape
# - Peak at w = 0 (low frequency dominance)
# - Minimum at w = ±0.5
# - Positive autocorrelation at lag 1 => smooth series => low-freq power