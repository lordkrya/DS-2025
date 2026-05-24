
cat("Task D and E:\n")

log_income_elec_state <- data.frame(
  state = income_elec_state$state,
  income = log10(income_elec_state$income),
  elec = log10(income_elec_state$elec)
)

print(create_kmeans_plot(log_income_elec_state, 12))
print(create_kmeans_plot(log_income_elec_state, 11)) # Этот вроде неплох
print(create_kmeans_plot(log_income_elec_state, 10))
print(create_kmeans_plot(log_income_elec_state, 9))
print(create_kmeans_plot(log_income_elec_state, 8))
print(create_kmeans_plot(log_income_elec_state, 7))
print(create_kmeans_plot(log_income_elec_state, 6))
print(create_kmeans_plot(log_income_elec_state, 5))
