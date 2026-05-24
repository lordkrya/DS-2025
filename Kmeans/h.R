
create_hclust_plot <- function(df, k, method = "complete") {
    # Выполняем иерархическую кластеризацию
    dist_matrix <- dist(df[, c("income", "elec")]) # Матрица попарных расстояний
    hclust_result <- hclust(dist_matrix, method = method)

    # Получаем кластеры
    df$cluster <- as.factor(cutree(hclust_result, k = k))

    library(ggplot2)

    p <- ggplot() +
        geom_point(data = df,
                   aes(x = income, y = elec, color = cluster),
                   size = 5, alpha = 0.5) +
        geom_text(data = df, 
                  aes(x = income, y = elec, label = state),
                  vjust = -0.8, size = 3) +
        labs(title = paste("Иерархическая кластеризация (k =", k, ")"),
             x = "Доход",
             y = "Электричество",
             color = "Кластер")

    filename <- paste0("hclust-k-", k, ".png")
    ggsave(filename, plot = p, path = ".",
           width = 10, height = 10, dpi = 300)

    return(p)
}


plot_dendrogram <- function(df, method = "complete") {
    dist_matrix <- dist(df[, c("income", "elec")])
    hclust_result <- hclust(dist_matrix, method = method)
    hclust_result$labels <- df$state

    png("dendrogram.png", width = 1000, height = 1000, res = 100)
    # sub убирает подзаголовок. cex размер текста.
    plot(hclust_result, main = "Дендрограмма иерархической кластеризации",
         xlab = "Штаты", sub = "", cex = 0.6)

    dev.off()
}
