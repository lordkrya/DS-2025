setwd("C:/Users/lord-/OneDrive/Рабочий стол/DS/Kmeans")
cat("Open directory:", getwd(), "> ls\n", list.files(), "\n")

load(file = "income_elec_state.Rdata")


cat("Size of data: ", dim(income_elec_state), "\n")
print(summary(income_elec_state))
print(head(income_elec_state, n = 5))

income_elec_state$state <- rownames(income_elec_state)
rownames(income_elec_state) <- NULL
print(head(income_elec_state, n = 5))


png("summary.png")
plot(income_elec_state$income, income_elec_state$elec,
     main = "A scatter plot",
     xlab = "income",
     ylab = "elec",
     col = "red")
dev.off()


cat("Task A and B:\n")

set.seed(123)

kmeans_result <- kmeans(income_elec_state[, c("income", "elec")], centers = 10)
income_elec_state$cluster <- as.factor(kmeans_result$cluster)
centroids <- as.data.frame(kmeans_result$centers)
centroids$cluster <- as.factor(1:10)

library(ggplot2)

p <- ggplot() +
  geom_point(data = income_elec_state,
             aes(x = income, y = elec, color = cluster),
             size = 5, alpha = 0.5) +

  geom_point(data = centroids, aes(x = income, y = elec, color = cluster),
             size = 6, shape = 17, alpha = 0.5) + # _ shape = 17 - треугольник

  geom_text(data = income_elec_state, aes(x = income, y = elec, label = state),
            vjust = -0.8, size = 3) + # Подписи штатов

  labs(title = "K-means кластеризация (k=10)",
       x = "Доход",
       y = "Электричество",
       color = "Кластер")

ggsave("k-10.png", plot = p, path = ".",
       width = 10, height = 10, dpi = 300)

print(p)
