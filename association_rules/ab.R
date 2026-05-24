setwd("C:/Users/lord-/OneDrive/Рабочий стол/DS/association_rules")
cat("Open directory:", getwd(), "> ls\n", list.files(), "\n")

library(arules)
library(arulesViz)
library(ggplot2)

cat(" STEP A:\n")

# Каждая строка = один товар в транзакции
# Нужно указывать колонки: cols = c(ID_транзакции, товар)
df <- read.transactions("AssociationRules.csv", rm.duplicates = FALSE,
                        format = "basket", sep = " ")

print(inspect(head(df, n = 3)))

png("frequent_items.png", width = 1000, height = 1000, res = 150)
itemFrequencyPlot(df, support = 0.01, topN = 10,
                  type = "relative") #_ relative/absolute - процентах/количестве
dev.off()


# relative - вероятность, absolute - абсолютные значения
freq_table <- itemFrequency(df, type = "relative")
freq_df <- data.frame(
  Item = names(freq_table),
  Frequency = round(freq_table * 100, 2)  # в процентах
)

freq_df <- freq_df[order(-freq_df$Frequency), ]
rownames(freq_df) <- NULL
cat("----------\n")
print(head(freq_df, n = 10))
cat("----------\n")



transaction_sizes <- size(df)
# Создание частотных параметров на основе size
size_distribution <- table(transaction_sizes)
print(head(size_distribution))
print(names(size_distribution))
print(as.vector(size_distribution))

size_table <- data.frame(
  Items_per_Transaction = as.numeric(names(size_distribution)),
  Number_of_Transactions = as.vector(size_distribution)
)

size_table <- size_table[order(size_table$Items_per_Transaction), ]

print(size_table)
