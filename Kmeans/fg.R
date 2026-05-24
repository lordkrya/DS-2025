
cat("Task F and G:\n")

cat("Count of string:", nrow(log_income_elec_state), "\n")
filtered_data <- log_income_elec_state[log_income_elec_state$elec >= 2.825, ]
rownames(filtered_data) <- NULL
cat("New count of string:", nrow(filtered_data), "\n")


# print(create_kmeans_plot(filtered_data, 12))
# print(create_kmeans_plot(filtered_data, 11))
# print(create_kmeans_plot(filtered_data, 10)) # Этот вроде неплох
# print(create_kmeans_plot(filtered_data, 9))
# print(create_kmeans_plot(filtered_data, 8))
# print(create_kmeans_plot(filtered_data, 7))
# print(create_kmeans_plot(filtered_data, 6))
# print(create_kmeans_plot(filtered_data, 5))



kmeans_result <- kmeans(filtered_data[, c("income", "elec")],
                        centers = 10)
filtered_data$cluster <- as.factor(kmeans_result$cluster)
centroids <- as.data.frame(kmeans_result$centers)
centroids$cluster <- as.factor(1:10)
print(head(filtered_data))

p <- ggplot() +
geom_point(data = filtered_data,
            aes(x = income, y = elec, color = cluster),
            size = 5, alpha = 0.75) +
  geom_point(data = centroids, aes(x = income, y = elec, color = cluster),
            size = 6, shape = 17, alpha = 0.75) + # _ shape = 17 - треугольник
  geom_text(data = filtered_data, aes(x = income, y = elec, label = state),
            vjust = -0.8, size = 3) + # Подписи штатов
  labs(title = paste("K-means кластеризация (k = 10)"),
    x = "Доход",
    y = "Электричество",
    color = "Кластер") +

  scale_color_viridis_d(option = "plasma")   # Для одной палитры

ggsave("us_clusters.png", plot = p, path = ".",
        width = 10, height = 10, dpi = 300)



state_abbr_to_name <- c(
  "AL" = "alabama", "AK" = "alaska", "AZ" = "arizona", "AR" = "arkansas",
  "CA" = "california", "CO" = "colorado", "CT" = "connecticut", "DE" = "delaware",
  "FL" = "florida", "GA" = "georgia", "HI" = "hawaii", "ID" = "idaho",
  "IL" = "illinois", "IN" = "indiana", "IA" = "iowa", "KS" = "kansas",
  "KY" = "kentucky", "LA" = "louisiana", "ME" = "maine", "MD" = "maryland",
  "MA" = "massachusetts", "MI" = "michigan", "MN" = "minnesota", "MS" = "mississippi",
  "MO" = "missouri", "MT" = "montana", "NE" = "nebraska", "NV" = "nevada",
  "NH" = "new hampshire", "NJ" = "new jersey", "NM" = "new mexico", "NY" = "new york",
  "NC" = "north carolina", "ND" = "north dakota", "OH" = "ohio", "OK" = "oklahoma",
  "OR" = "oregon", "PA" = "pennsylvania", "RI" = "rhode island", "SC" = "south carolina",
  "SD" = "south dakota", "TN" = "tennessee", "TX" = "texas", "UT" = "utah",
  "VT" = "vermont", "VA" = "virginia", "WA" = "washington", "WV" = "west virginia",
  "WI" = "wisconsin", "WY" = "wyoming", "DC" = "district of columbia"
)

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
  scale_fill_viridis_d(na.value = "gray", option = "plasma") +
  labs(title = "Кластеризация штатов по доходу и потреблению электроэнергии",
       fill = "Кластер") +
  coord_fixed(1.3)  # сохраняем пропорции карты


ggsave("us_clusters_map.png", plot = p, path = ".",
       width = 10, height = 10, dpi = 300)
