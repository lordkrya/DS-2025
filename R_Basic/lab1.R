setwd("C:/Users/lord-/OneDrive/Рабочий стол/DS/minilabs/R_Basic")
cat("Open directory:", getwd(), "> ls\n", list.files(), "\n")

lab1 <- read.table("zipIncome.txt", sep = "|", header = TRUE)
print(head(lab1, n = 5))
names(lab1) <- c("zipCode", "income")
print(head(lab1, n = 5))

print(summary(lab1))

plot(lab1$zipCode, lab1$income,
     main = "A scatter plot",
     xlab = "Zip",
     ylab = "Income",
     col = "red")

nlab1 <- lab1[7000 < lab1$income & lab1$income < 200000, ]
print(summary(nlab1))

boxplot(income ~ zipCode, data = nlab1,
        main = "A box plot",
        xlab = "Zip",
        ylab = "Income",
        col = "red")


boxplot(income ~ zipCode, data = nlab1,
        main = "A box plot",
        xlab = "Zip",
        ylab = "Income",
        col = "red",
        log = "y")


library(ggplot2)
p <- ggplot(nlab1, aes(x = zipCode, y = income)) +
  geom_point(position = position_jitter(width = 0.2), alpha = 0.2) +
  scale_y_log10() +
  labs(title = "Scatter plot of Income by Zip Code",
       x = "Zip Code",
       y = "Income (log10 scale)")
print(p)

# ggsave("scatter_plot.png", plot = p, path = ".", 
#       width = 8, height = 6, dpi = 300)


p <- ggplot(nlab1, aes(x = factor(zipCode), y = income, color = factor(zipCode))) +
  geom_point(position = position_jitter(width = 0.2), alpha = 0.2) +
  geom_boxplot(alpha = 0.7, outlier.shape = NA, color = "black") +  # outlier.shape = NA чтобы избежать дублирования точек
  scale_y_log10() +     # Можно использовать outlier.size=-Inf
  labs(title = "Income Distribution by Zip Code",
       x = "Zip Code",
       y = "Income (log10 scale)",
       color = "Zip Code")

print(p)

# rm(p)
