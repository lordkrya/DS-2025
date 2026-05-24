
cat("STEP N...:\n")

max_lift_rules <- sort(rules, by = "lift", decreasing = TRUE)
max_lift_rules <- head(max_lift_rules, n = 3)
inspect(max_lift_rules)


png("max_lift_rules.png", width = 1000, height = 1000, res = 150)
# Использовать RStudio
plot(max_lift_rules,
     method = "graph",
     measure = "lift",          # размер вершин по lift
     shading = "confidence")    # цвет по confidence

dev.off()
