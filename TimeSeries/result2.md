
> 4.11 Using arima.sim in R, simulate 10,000 points for AR(p) p = 1,2,3,4.
> Plot the simulated series, ACF and PACF.
> What pattern emerges between p and the plots?

set.seed(121)

> Параметры AR

ar_coefs <- list(

  ar1 = c(0.75),                 >_ AR(1): ф1=0.7

  ar2 = c(0.75, 0.1),            >_ AR(2): ф1=0.7, ф2=0.5

  ar3 = c(0.75, 0.1, 0.01),      >_ AR(3): ф1=0.7, ф2=0.5, ф3=0.25

  ar4 = c(0.75, 0.1, 0.01, 0.001) >_ AR(4): ф1=0.7, ф2=0.5, ф3=0.25, ф4=0.15

)

> Симуляция для каждого порядка AR

simulated_series <- list()

for (p in 1:4) {

  series_name <- paste0("AR(", p, ")")

  simulated_series[[series_name]] <- arima.sim(

    model = list(ar = ar_coefs[[p]]),

    n = 10000

  )

}

> Функция для построения графиков

plot_ar_analysis <- function(series, title) {

  par(mfrow = c(2, 2))  > 2x2 сетка графиков

  > 1. Временной ряд

  plot(series[1:200], type = "l",

       main = paste(title, "- Time Series (first 200 points)"),

       xlab = "Time", ylab = "Value")

  > 2. Полный временной ряд (все 10000 точек)

  plot(series, type = "l",

       main = paste(title, "- Full Series"),

       xlab = "Time", ylab = "Value")

  > 3. ACF

  acf(series, main = paste(title, "- ACF"),
  
      lag.max = 40, na.action = na.pass)

  > 4. PACF

  pacf(series, main = paste(title, "- PACF"),

       lag.max = 40, na.action = na.pass)

  par(mfrow = c(1, 1))  > сброс настроек

}

> Построение графиков для каждого AR процесса

for (p in 1:4) {

  series_name <- paste0("AR(", p, ")")

  png(paste0("AR", p, "_simulation.png"), width = 1000, height = 800)

  plot_ar_analysis(simulated_series[[series_name]], series_name)

  dev.off()

}


cat("Summary of simulated AR processes:\n")

cat("---------------------------------\n")

for (p in 1:4) {

  series_name <- paste0("AR(", p, ")")

  s <- simulated_series[[series_name]]

  cat(series_name, ":\n")

  cat("  Mean:", mean(s), "\n")

  cat("  SD:", sd(s), "\n")

}


> ACF (Автокорреляционная функция):
> Затухает медленнее (более длинная память)
> Может осциллировать с большим количеством циклов
> Не обрывается - продолжается до p
> Форма затухания определяется характеристическими корнями

> PACF (Частичная автокорреляционная функция):
> Имеет значимые пики на первых p лагах
> После лага p резко обрывается до ~0
> Это ключевой признак AR(p) - PACF = 0 для k > p

        Summary of simulated AR processes:
        ---------------------------------
        AR(1) :
            Mean: 0.004003577
            SD: 1.483148
        AR(2) :
            Mean: 0.08066996
                SD: 1.797302
        AR(3) :
            Mean: -0.1213316
            SD: 1.850557
        AR(4) :
            Mean: 0.06008429
            SD: 1.821222