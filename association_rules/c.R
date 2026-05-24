
cat("STEP C, D, E...:")

rules <- apriori(df,
                 parameter = list(support = 0.01,  # 1% minimum support
                                  confidence = 0,   # 0% minimum confidence
                                  minlen = 2))      # минимум 2 items в правиле

inspect(head(rules, 20))
cat(" ---------- \n")

high_confidence_rules <- rules[rules@quality$confidence >= 0.5]
print(high_confidence_rules)
#inspect(head(high_confidence_rules, 20))


rules_df <- as(rules, "data.frame")
p <- ggplot(rules_df, aes(x = support, y = confidence, color = lift)) +
  geom_point(alpha = 0.5, size = 1) +
  scale_color_gradientn(
    colors = c("purple", "blue", "cyan", "green", "yellow", "red"),
    values = scales::rescale(c(0, 1, 2, 3, 5, 10, 20)),
    limits = c(0, 20),
    name = "Lift"
  ) +
  labs(title = "Support vs Confidence (colored by Lift)",
       x = "Support",
       y = "Confidence",
       color = "Lift")

ggsave("Support_vs_Confidence.png", p, width = 20, height = 20, dpi = 150)



p <- ggplot(rules_df, aes(x = support, y = lift, color = confidence)) +
  geom_point(alpha = 0.5, size = 1) +
  scale_color_gradient(low = "blue", high = "red", name = "Confidence") +
  labs(title = "Support vs Lift (colored by Confidence)",
       x = "Support",
       y = "Lift")

ggsave("Support_vs_Lift.png", p, width = 20, height = 20, dpi = 150)


# RStudio в помощь
# high_support_rules <- rules[quality(rules)$support >= 0.10]
# plot(high_support_rules,
#      method = "scatterplot",
#      measure = c("support", "lift"),
#      shading = "confidence",
#      engine = "interactive",
#      main = "Rules with Support >= 10% (Interactive)")

cat(" step = k ----------\n")

high_confidence_rules <- rules[rules@quality$confidence >= 0.8]
high_confidence_rules <- sort(high_confidence_rules, by = "lift", decreasing = FALSE)

inspect(head(high_confidence_rules, n = 10))

rules_df_hight_con <- as(high_confidence_rules, "data.frame")
p <- ggplot(rules_df_hight_con, aes(x = lift, y = confidence, color = support)) +
  geom_point(alpha = 0.75, size = 2) +
  scale_color_gradient(low = "blue", high = "red", name = "support") +
  labs(title = "Support vs Confidence (colored by support)",
       x = "lift",
       y = "Confidence",
       color = "support")

ggsave("high_confidence_rules.png", p, width = 10, height = 10, dpi = 150)
