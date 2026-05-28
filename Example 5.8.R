setwd("C:/Users/Sheilla Khairunnisa/Documents/analisis runtun data")
getwd()

#========================================================
# EXAMPLE 5.8
# SARIMA (0,1,1)(0,1,1)12
# US CLOTHING SALES DATA
#========================================================

#--------------------------------------------------------
# 1. INSTALL DAN MEMANGGIL PACKAGE
#--------------------------------------------------------

install.packages("forecast")
install.packages("tseries")

library(forecast)
library(tseries)

#--------------------------------------------------------
# 2. MEMBACA DATA
#--------------------------------------------------------

data <- read.csv("US_Clothing_Sales.csv")

# Melihat data awal
head(data)

# Mengambil kolom penjualan
clothing <- ts(data[,2],
               frequency = 12)

#--------------------------------------------------------
# 3. PLOT TIME SERIES
#--------------------------------------------------------

plot(clothing,
     main = "US Clothing Sales",
     ylab = "Clothing Sales",
     xlab = "Time",
     type = "o")

#--------------------------------------------------------
# 4. ACF DAN PACF DATA AWAL
#--------------------------------------------------------

par(mfrow = c(1,2))

acf(clothing,
    lag.max = 50,
    main = "ACF for Clothing Sales")

pacf(clothing,
     lag.max = 50,
     main = "PACF for Clothing Sales")

#--------------------------------------------------------
# 5. DIFFERENCING DAN SEASONAL DIFFERENCING
# wt = (1-B)(1-B^12)yt
#--------------------------------------------------------

wt <- diff(diff(clothing,
                lag = 1),
           lag = 12)

#--------------------------------------------------------
# 6. PLOT HASIL DIFFERENCING
#--------------------------------------------------------

plot(wt,
     main = "Differenced Clothing Sales",
     ylab = "w(t)",
     xlab = "Time",
     type = "o",
     cex = 0.5,
     pch = 16,
     lwd = 1)

#--------------------------------------------------------
# 7. ACF DAN PACF SETELAH DIFFERENCING
#--------------------------------------------------------

par(mfrow = c(1,2))

acf(wt,
    lag.max = 50,
    main = "ACF for w(t)")

pacf(wt,
     lag.max = 50,
     main = "PACF for w(t)")

#--------------------------------------------------------
# 8. MEMBENTUK MODEL SARIMA
# SARIMA (0,1,1)(0,1,1)12
#--------------------------------------------------------

model_sarima <- arima(clothing,
                      order = c(0,1,1),
                      seasonal = list(order = c(0,1,1),
                                      period = 12))

# Menampilkan model
model_sarima

#--------------------------------------------------------
# 9. KOEFISIEN MODEL
#--------------------------------------------------------

model_sarima$coef

#--------------------------------------------------------
# 10. AIC MODEL
#--------------------------------------------------------

AIC(model_sarima)

#--------------------------------------------------------
# 11. RESIDUAL MODEL
#--------------------------------------------------------

res <- residuals(model_sarima)

#--------------------------------------------------------
# 12. PLOT RESIDUAL
#--------------------------------------------------------

plot(res,
     main = "Residual Plot",
     ylab = "Residual",
     xlab = "Time")

abline(h = 0,
       col = "red")

#--------------------------------------------------------
# 13. ACF DAN PACF RESIDUAL
#--------------------------------------------------------

par(mfrow = c(1,2))

acf(res,
    lag.max = 50,
    main = "ACF Residual")

pacf(res,
     lag.max = 50,
     main = "PACF Residual")

#--------------------------------------------------------
# 14. UJI LJUNG-BOX
#--------------------------------------------------------

Box.test(res,
         lag = 20,
         type = "Ljung-Box")

#--------------------------------------------------------
# 15. DIAGNOSTIC CHECKING
#--------------------------------------------------------

tsdiag(model_sarima)

#--------------------------------------------------------
# 16. QQ PLOT RESIDUAL
#--------------------------------------------------------

qqnorm(res)
qqline(res)

#--------------------------------------------------------
# 17. HISTOGRAM RESIDUAL
#--------------------------------------------------------

hist(res,
     main = "Histogram Residual",
     xlab = "Residual")

#--------------------------------------------------------
# 18. RESIDUAL VS FITTED
#--------------------------------------------------------

fit <- fitted(model_sarima)

plot(clothing,
     type = "l",
     lwd = 2,
     main = "US Clothing Sales vs Fitted",
     ylab = "Clothing Sales",
     xlab = "Time")

lines(fit,
      col = "red",
      lwd = 2)

legend("topleft",
       legend = c("Actual","Fitted"),
       col = c("black","red"),
       lty = 1,
       lwd = 2)

#--------------------------------------------------------
# 19. PLOT OBSERVASI VS FITTED
#--------------------------------------------------------

plot(clothing,
     type = "p",
     pch = 16,
     main = "US Clothing Sales vs Fitted",
     ylab = "Clothing Sales",
     xlab = "Time")

lines(fit)

legend("topleft",
       legend = c("Actual","Fitted"),
       col = c("black","red"),
       lty = c(NA,1),
       pch = c(16,NA))

#--------------------------------------------------------
# 20. FORECAST 12 PERIODE
#--------------------------------------------------------

forecast_sarima <- forecast(model_sarima,
                            h = 12,
                            level = 95)

# Menampilkan forecast
forecast_sarima

#--------------------------------------------------------
# 21. PLOT FORECAST
#--------------------------------------------------------

plot(forecast_sarima,
     main = "Forecast SARIMA Clothing Sales",
     ylab = "Clothing Sales",
     xlab = "Time")

#--------------------------------------------------------
# 22. NILAI FORECAST
#--------------------------------------------------------

forecast_sarima$mean

#--------------------------------------------------------
# 23. INTERVAL PREDIKSI
#--------------------------------------------------------

forecast_sarima$lower
forecast_sarima$upper
