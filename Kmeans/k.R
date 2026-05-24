
cat("Count of string:", nrow(log_income_elec_state), "\n")
filtered_data <- log_income_elec_state[log_income_elec_state$elec >= 2.825, ]
rownames(filtered_data) <- NULL
cat("New count of string:", nrow(filtered_data), "\n")

print(create_hclust_plot(filtered_data, 10))


dist_matrix <- dist(filtered_data[, c("income", "elec")])
hclust_result <- hclust(dist_matrix)
filtered_data$cluster <- as.factor(cutree(hclust_result, k = 10))

library(ggplot2)

p <- ggplot() +
    geom_point(data = filtered_data,
                aes(x = income, y = elec, color = cluster),
                size = 5, alpha = 0.5) +
    geom_text(data = filtered_data, 
                aes(x = income, y = elec, label = state),
                vjust = -0.8, size = 3) +
    labs(title = paste("Иерархическая кластеризация (k = 10)"),
            x = "Доход",
            y = "Электричество",
            color = "Кластер") +
    scale_color_viridis_d(option = "magma")

ggsave("h_us_clusters.png", plot = p, path = ".",
        width = 10, height = 10, dpi = 300)



library(maps)
us_states <- map_data("state")

# Приводим названия штатов к нижнему регистру для совмещения
filtered_data$region <- state_abbr_to_name[filtered_data$state]

# _ all.x = TRUE - Левый JOIN
us_states_clustered <- merge(us_states, filtered_data, by = "region", all.x = TRUE) 
us_states_clustered <- us_states_clustered[order(us_states_clustered$group, us_states_clustered$order), ]
print(head(us_states_clustered))

p = ggplot(us_states_clustered, aes(x = long, y = lat, group = group, fill = cluster)) +
  geom_polygon(color = "white", size = 0.1) +
  scale_fill_viridis_d(na.value = "gray", option = "magma") +
  labs(title = "Кластеризация штатов по доходу и потреблению электроэнергии",
       fill = "Кластер") +
  coord_fixed(1.3)  # сохраняем пропорции карты


ggsave("h_us_clusters_map.png", plot = p, path = ".",
       width = 10, height = 10, dpi = 300)

