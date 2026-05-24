
> 4.11 Using arima.sim in R, simulate 10,000 points for AR(p) p = 1,2,3,4.
> Plot the simulated series, ACF and PACF.
> What pattern emerges between p and the plots?

set.seed(121)

> Параметры AR

ma_coefs <- list(

  ma1 = c(0.5),                 >_ AR(1): ф1=0.7

  ma2 = c(0.5, 0.2),            >_ AR(2): ф1=0.7, ф2=0.5

  ma3 = c(0.5, 0.2, 0.1),      >_ AR(3): ф1=0.7, ф2=0.5, ф3=0.25

  ma4 = c(0.5, 0.2, 0.1, 0.05) >_ AR(4): ф1=0.7, ф2=0.5, ф3=0.25, ф4=0.15

)

> Симуляция для каждого порядка AR

simulated_series <- list()

for (p in 1:4) {

  series_name <- paste0("MA(", p, ")")

  simulated_series[[series_name]] <- arima.sim(

    model = list(ma = ma_coefs[[p]]),

    n = 10000

  )

}

> Построение графиков для каждого AR процесса

for (p in 1:4) {

  series_name <- paste0("MA(", p, ")")

  png(paste0("MA", p, "_simulation.png"), width = 1000, height = 800)

  plot_ar_analysis(simulated_series[[series_name]], series_name)

  dev.off()

}


cat("Summary of simulated MA processes:\n")

cat("---------------------------------\n")

for (p in 1:4) {

  series_name <- paste0("MA(", p, ")")

  s <- simulated_series[[series_name]]

  cat(series_name, ":\n")

  cat("  Mean:", mean(s), "\n")

  cat("  SD:", sd(s), "\n")

}


> ACF (Автокорреляционная функция):
> Обрывается после лага p (резко падает до ~0)
> Имеет значимые пики только на первых q лагах
> Это ключевой признак MA(q) - ACF = 0 для k > q

> PACF (Частичная автокорреляционная функция):
> Затухает постепенно
> Не обрывается резко, хотя везде имеет низкие значения
> Может иметь много локальных пиков

        Summary of simulated MA processes:
        ---------------------------------
        MA(1) :
            Mean: 0.001756892
            SD: 1.11613
        MA(2) :
            Mean: 0.01910844
            SD: 1.130493
        MA(3) :
            Mean: -0.02818744
            SD: 1.153778 
        MA(4) :
            Mean: 0.01210424
            SD: 1.134167