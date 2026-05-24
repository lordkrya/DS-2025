
cat("Task OTHER:\n")

print(head(income_elec_state))

print(create_hclust_plot(income_elec_state, 10))
print(plot_dendrogram(income_elec_state))

# average, centroid
# print(create_hclust_plot(income_elec_state, 10, method = "single"))
# print(plot_dendrogram(income_elec_state, method = "single"))

print(create_hclust_plot(income_elec_state, 7))
