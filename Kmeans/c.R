
cat("Task C:\n")

create_kmeans_plot <- function(df, k) {
    kmeans_result <- kmeans(df[, c("income", "elec")],
                            centers = k)
    df$cluster <- as.factor(kmeans_result$cluster)
    centroids <- as.data.frame(kmeans_result$centers)
    centroids$cluster <- as.factor(1:k)

    library(ggplot2)

    p <- ggplot() +
    geom_point(data = df,
                aes(x = income, y = elec, color = cluster),
                size = 5, alpha = 0.5) +

    geom_point(data = centroids, aes(x = income, y = elec, color = cluster),
                size = 6, shape = 17, alpha = 0.5) + # _ shape = 17 - треугольник

    geom_text(data = df, aes(x = income, y = elec, label = state),
              vjust = -0.8, size = 3) + # Подписи штатов

    labs(title = paste("K-means кластеризация (k =", k, ")"),
        x = "Доход",
        y = "Электричество",
        color = "Кластер")

    filename <- paste0("k-", k, ".png")
    ggsave(filename, plot = p, path = ".",
           width = 10, height = 10, dpi = 300)

    return(p)
}

print(create_kmeans_plot(income_elec_state, 12))
print(create_kmeans_plot(income_elec_state, 11))
print(create_kmeans_plot(income_elec_state, 9))
print(create_kmeans_plot(income_elec_state, 8))
print(create_kmeans_plot(income_elec_state, 7)) # Этот вроде неплох
print(create_kmeans_plot(income_elec_state, 6))
print(create_kmeans_plot(income_elec_state, 5))
