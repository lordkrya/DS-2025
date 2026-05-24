
cat("STEP Q...:\n")

training_rules <- apriori(df[1:8000],
                   parameter = list(support = 0.01,
                                    confidence = 0,
                                    minlen = 2))
cat("Правил найдено на 8000:", length(training_rules), "\n")

test_rules <- apriori(df[8001:10000],
                   parameter = list(support = 0.01,
                                    confidence = 0,
                                    minlen = 2))
cat("Правил найдено на 2000:", length(test_rules), "\n")


get_rules_stats <- function(rules_obj, set_name) {
  data.frame(
    Set = set_name,
    Rules_Count = length(rules_obj),
    Avg_Support = round(mean(rules_obj@quality$support), 4),
    Avg_Confidence = round(mean(rules_obj@quality$confidence), 4),
    Avg_Lift = round(mean(rules_obj@quality$lift), 4),
    Max_Lift = round(max(rules_obj@quality$lift), 4)
  )
}

comparison <- rbind(
  get_rules_stats(training_rules, "Training (8000 trans)"),
  get_rules_stats(test_rules, "Test (2000 trans)"),
  get_rules_stats(rules, "Full Dataset (10000 trans)")
)
print(comparison)



set.seed(123)
sample1 <- sample(df, size = 5000)
sample2 <- sample(df, size = 5000)

rules_sample1 <- apriori(sample1, parameter = list(support = 0.01, confidence = 0))
rules_sample2 <- apriori(sample2, parameter = list(support = 0.01, confidence = 0))

cat("=== СРАВНЕНИЕ СЛУЧАЙНЫХ ПОДВЫБОРОК ===\n")
cat("Sample 1 rules:", length(rules_sample1), "\n")
cat("Sample 2 rules:", length(rules_sample2), "\n")

# Сравнение топ-правил
top_sample1 <- head(sort(rules_sample1, by = "lift"), 5)
top_sample2 <- head(sort(rules_sample2, by = "lift"), 5)

cat("Топ-5 правил из Sample 1:\n")
inspect(top_sample1)
cat("Топ-5 правил из Sample 2:\n")
inspect(top_sample2)

cat("\n Второе сранвение: \n")
comparison <- rbind(
  get_rules_stats(rules_sample1, "Test (5000 trans)"),
  get_rules_stats(rules_sample2, "Test (5000 trans)")
)
print(comparison)

cat("\nСлучайные данные:\n")

random_transactions <- random.transactions(
  nItems = ncol(df),
  nTrans = length(df),
  method = "independent"
)

random_rules <- apriori(random_transactions,
                        parameter = list(support = 0.01, confidence = 0))

cat("\n Третье сранвение: \n")
comparison <- rbind(
  get_rules_stats(rules, "Real (10000 trans)"),
  get_rules_stats(random_rules, "Random (10000 trans)")
)
print(comparison)
