setwd("C:/Users/lord-/OneDrive/Рабочий стол/DS/TimeSeries")
cat("Open directory:", getwd(), "> ls\n", list.files(), "\n")

series <- read.table("jj.dat")

cat("Size of data: ", dim(series), "\n")
print(summary(series))
print(head(series, n = 5))

# a. After obtaining a copy of the dataset,
# plot the quarterly EPS vs. time.
# Describe any patterns that you observe.
png("EPS.png")
plot(series$V1, main = "EPS", type = "l", xlab = "Time", ylab = "V1")
dev.off()

# b. In order to perform an ARIMA model,
# the time series will need to be transformed to remove any trend.
# Plot the difference of xt and xt-1, for all t > 0.
# Has this difference adequately detrended the series?
# Does the variability of the EPS appear constant over time?
# Why does the constant variance matter?
png("EPS_diff.png")
diff_series <- c(NA, diff(series$V1))
plot(diff_series,
     main = "EPS Difference",
     type = "l",
     xlab = "Time",
     ylab = "V1(t) - V1(t-1)")
dev.off()

# c. Plot the log10 of the quarterly EPS vs. time
# and plot the difference of log10(xt) and
# log10(xt-1) for all t > 0.  Has this adequately detrended the series?
# Has the variability of the differenced log10(EPS) become more constant?
# График log10(y)
log_series <- log10(series$V1)
png("EPS_log10.png")
plot(log_series, main = "log10(EPS)",
     type = "l", xlab = "Time",
     ylab = "log10(V1)")
dev.off()

# График разности log10(y)
log_diff_series <- c(NA, diff(log_series))
png("EPS_log10_diff.png")
plot(log_diff_series, main = "Difference of log10(EPS)",
     type = "l", xlab = "Time",
     ylab = "log10(V1(t)) - log10(V1(t-1))")
dev.off()


# d. Treating the differenced log10 of the EPS series as a stationary series,
# plot the ACF and PACF of this series.
# What possible ARIMA models would you consider and why?

# Lag (задержка) - количество шагов (периодов) между сравниваемыми значениями
# временного ряда. Lag=0 - сравнение с самим собой,
# Lag=1 - сравнение с предыдущим значением и т.д.

#_ACF(k)=Corr(y(t), y(t-k)) = Cov(y(t), y(t-k)) / (Var(y(t)) * Var(y(t-k)))^0.5

#_Cov(k) = Σ[(y(t) - mean(y)) * (y(t-k) - mean(y))] / (n-1)

# ACF (Autocorrelation Function) - функция автокорреляции:
# Показывает общую корреляцию между наблюдением в t и наблюдением в t-k
# Включает как прямое влияние, так и влияние через промежуточные значения

# PACF (Partial Autocorrelation Function) - функция частичной автокорреляции:
# Показывает чистую/прямую корреляцию между y(t) и y(t-k)
# Исключает влияние промежуточных значений y(t-1), y(t-2), ..., y(t-k+1)


acf_result <- acf(log_diff_series, na.action = na.pass,
                  lag.max = 40, plot = FALSE)
png("ACF_log_diff.png")
barplot(height = acf_result$acf[, 1, 1],
        names.arg = acf_result$lag[, 1, 1],
        main = "ACF Bar Plot",
        xlab = "Lag",
        ylab = "Autocorrelation")
abline(h = 0, lwd = 1)
abline(h = 0.2, lty = 2, col = "blue")
abline(h = -0.2, lty = 2, col = "blue")
# Из график => MA(28)
dev.off()

acf_result <- pacf(log_diff_series, na.action = na.pass,
                   lag.max = 40, plot = FALSE)
png("PACF_log_diff.png")
barplot(height = acf_result$acf[, 1, 1],
        names.arg = acf_result$lag[, 1, 1],
        main = "PACF Bar Plot",
        xlab = "Lag",
        ylab = "Autocorrelation")
abline(h = 0, lwd = 1)
abline(h = 0.2, lty = 2, col = "blue")
abline(h = -0.2, lty = 2, col = "blue")
# Из график => AR(4)
dev.off()

library(stats)


# e. Run the proposed ARIMA models from part d and compare the results.
# Identify an appropriate model.  Justify your choice.
# Обучаем модель ARIMA на log_diff_series (убираем NA)
clean_series <- na.omit(log_diff_series)

# ---------------------------- 1 модель ----------------------------
# _ ARIMA(1,0,0) = AR(1)
arima_model <- arima(clean_series, order = c(1, 0, 0))

# Оценка с помощью стандартного отклонения (RMSE)
# residual(t) = y(t)_actual - y(t)_predicted
# 1. Стандартное отклонение остатков модели
residuals_sd <- sd(residuals(arima_model))
cat("Test model:\n")
cat("   Standard deviation of residuals:", residuals_sd, "\n")

# 2. AIC (информационный критерий)
cat("   AIC:", AIC(arima_model), "\n")


# AIC (Akaike Information Criterion)
# Информационный критерий Акаике - мера качества модели, которая:
# Штрафует за сложность (число параметров)
# Оценивает потери информации при использовании модели

# ---------------------------- 2 модель ----------------------------
# Данная модель хоть и имеет наименьшее отклонение,
# однако может быть причиной переобучения, т.е. при долгосрочном
# предсказании, может быть даже хуже
arima_model <- arima(clean_series, order = c(4, 0, 28))

residuals_sd <- sd(residuals(arima_model))
cat("ARIMA(4,0,28) model:\n")
cat("   Standard deviation of residuals:", residuals_sd, "\n")

cat("   AIC:", AIC(arima_model), "\n")

# ---------------------------- 3 модель ----------------------------
# Аналогично с предыдущей. Стоит избегать слагаемых > 10
arima_model <- arima(clean_series, order = c(4, 0, 16))

residuals_sd <- sd(residuals(arima_model))
cat("ARIMA(4,0,16) model:\n")
cat("   Standard deviation of residuals:", residuals_sd, "\n")

cat("   AIC:", AIC(arima_model), "\n")

# ---------------------------- 4 модель ----------------------------
arima_model <- arima(clean_series, order = c(4, 0, 12))

residuals_sd <- sd(residuals(arima_model))
cat("ARIMA(4,0,12) model:\n")
cat("   Standard deviation of residuals:", residuals_sd, "\n")

cat("   AIC:", AIC(arima_model), "\n")

# ---------------------------- 5 модель ----------------------------
arima_model <- arima(clean_series, order = c(4, 0, 8))

residuals_sd <- sd(residuals(arima_model))
cat("ARIMA(4,0,8) model:\n")
cat("   Standard deviation of residuals:", residuals_sd, "\n")

cat("   AIC:", AIC(arima_model), "\n")

# ---------------------------- 6 модель ----------------------------
arima_model <- arima(clean_series, order = c(3, 0, 7))

residuals_sd <- sd(residuals(arima_model))
cat("ARIMA(3,0,7) model:\n")
cat("   Standard deviation of residuals:", residuals_sd, "\n")

cat("   AIC:", AIC(arima_model), "\n")

# ---------------------------- 7 модель ----------------------------
arima_model <- arima(clean_series, order = c(2, 0, 6))

residuals_sd <- sd(residuals(arima_model))
cat("ARIMA(2,0,6) model:\n")
cat("   Standard deviation of residuals:", residuals_sd, "\n")

cat("   AIC:", AIC(arima_model), "\n")

# ---------------------------- 8 модель ----------------------------
arima_model <- arima(clean_series, order = c(4, 0, 7))

residuals_sd <- sd(residuals(arima_model))
cat("ARIMA(4,0,7) model:\n")
cat("   Standard deviation of residuals:", residuals_sd, "\n")

cat("   AIC:", AIC(arima_model), "\n")

# ---------------------------- 9 модель ----------------------------
arima_model <- arima(clean_series, order = c(4, 0, 4))

residuals_sd <- sd(residuals(arima_model))
cat("ARIMA(4,0,7) model:\n")
cat("   Standard deviation of residuals:", residuals_sd, "\n")

cat("   AIC:", AIC(arima_model), "\n")

# 4.9 Why is the choice of natural log or log base 10 in Problem 4.8
# somewhat irrelevant to the transformation and the analysis?

# Если log10(series) стационарен, то и ln(series) стационарен.
# Т.к. ln(x) = log10(x) * ln(10)
# ARIMA модели инвариантны к линейным преобразованиям.


# 4.10 Why is the value of the ACF for lag 0 equal to one?

# Корреляция с самим сабой = 1
