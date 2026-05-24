
p <- ggplot(rules_df, aes(x = confidence, y = lift, color = support)) +
  geom_point(alpha = 0.5, size = 1) +
  scale_color_gradient(low = "blue", high = "red", name = "support") +
  labs(title = "confidence vs Lift (colored by support)",
       x = "confidence",
       y = "Lift")

ggsave("Confidence_vs_Lift.png", p, width = 20, height = 20, dpi = 150)


cat("STEP L...:\n")


library(arulesViz)


test_rules <- rules[rules@quality$confidence >= 0.8]
inspect(head(test_rules, 20))

png("matrix.png", width = 1000, height = 1000, res = 150)
plot(test_rules,
     method = "matrix",
     engine = "ggplot2",
     shading = "lift"
)
dev.off()
