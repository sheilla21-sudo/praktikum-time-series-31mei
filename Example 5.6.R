setwd("C:/Users/Sheilla Khairunnisa/Documents/analisis runtun data")
getwd()

#====================================================
# EXAMPLE 5.6
# AR(2) MODEL FOR LOAN APPLICATION DATA
#====================================================

#----------------------------------------------------
# 1. INSTALL DAN MEMANGGIL PACKAGE
#----------------------------------------------------

install.packages("forecast")
install.packages("tseries")

library(forecast)
library(tseries)

#----------------------------------------------------
# 2. MEMBACA DATA
#----------------------------------------------------

data <- read.csv("Data Loan App.csv")

# Melihat beberapa data awal
head(data)

# Mengubah menjadi time series
# (mengambil kolom pertama)

loan <- ts(data$Applications)

#----------------------------------------------------
# 3. PLOT TIME SERIES
#----------------------------------------------------

plot(loan,
     main = "Weekly Loan Applications",
     ylab = "Applications",
     xlab = "Week",
     type = "o",
     col = "blue")

#----------------------------------------------------
# 4. STATISTIK DESKRIPTIF
#----------------------------------------------------

mean(loan)
sd(loan)
length(loan)

#----------------------------------------------------
# 5. UJI STASIONERITAS (ADF TEST)
#----------------------------------------------------

adf.test(loan)

# Interpretasi:
# p-value < 0.05 -> data stasioner

#----------------------------------------------------
# 6. PLOT ACF DAN PACF
#----------------------------------------------------

acf(loan,
    main = "ACF of Loan Applications")

pacf(loan,
     main = "PACF of Loan Applications")

# Interpretasi:
# Jika PACF cut off pada lag ke-2,
# maka model AR(2) sesuai.

#----------------------------------------------------
# 7. MEMBENTUK MODEL AR(2)
#----------------------------------------------------

model_ar2 <- arima(loan,
                   order = c(2,0,0))

# Menampilkan hasil model
model_ar2

# Bentuk model:
# X_t = c + phi1*X_(t-1) + phi2*X_(t-2) + e_t

#----------------------------------------------------
# 8. PARAMETER MODEL
#----------------------------------------------------

model_ar2$coef

#----------------------------------------------------
# 9. NILAI AIC
#----------------------------------------------------

AIC(model_ar2)

#----------------------------------------------------
# 10. DIAGNOSTIC CHECKING
#----------------------------------------------------

# Residual model
res <- residuals(model_ar2)

# Plot residual
plot(res,
     main = "Residual Plot",
     ylab = "Residual",
     xlab = "Time")

abline(h = 0,
       col = "red")

#----------------------------------------------------
# 11. ACF DAN PACF RESIDUAL
#----------------------------------------------------

acf(res,
    main = "ACF Residual")

pacf(res,
     main = "PACF Residual")

# Jika semua spike berada dalam batas,
# residual bersifat white noise.

#----------------------------------------------------
# 12. UJI LJUNG-BOX
#----------------------------------------------------

Box.test(res,
         lag = 20,
         type = "Ljung-Box")

# Interpretasi:
# p-value > 0.05
# -> residual white noise
# -> model sudah baik.

#----------------------------------------------------
# 13. DIAGNOSTIC TAMBAHAN
#----------------------------------------------------

tsdiag(model_ar2)

#----------------------------------------------------
# 14. FORECAST 12 PERIODE KE DEPAN
#----------------------------------------------------

forecast_ar2 <- forecast(model_ar2,
                         h = 12,
                         level = 95)

# Menampilkan forecast
forecast_ar2

#----------------------------------------------------
# 15. PLOT FORECAST
#----------------------------------------------------

plot(forecast_ar2,
     main = "Forecast AR(2) Loan Applications",
     xlab = "Week",
     ylab = "Applications")

#----------------------------------------------------
# 16. NILAI FORECAST
#----------------------------------------------------

forecast_ar2$mean

#----------------------------------------------------
# 17. INTERVAL PREDIKSI 95%
#----------------------------------------------------

forecast_ar2$lower
forecast_ar2$upper

