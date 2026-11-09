fit_ratings_from_playtime <- function(steam) {
  # MODEL 2: Figure 2, review percentage and median playtime.
  m2_data = steam[steam$total_reviews >= 50 &
                  steam$median_playtime > 0 &
                  steam$median_playtime <= 1000, ]
  set.seed(438)
  m2_train = sample(1:nrow(m2_data), round(0.8 * nrow(m2_data)))
  m2_test = m2_data[-m2_train, ]
  m2 = lm(positive_percent ~ median_playtime, data = m2_data, subset = m2_train)
  m2_pred = predict(m2, newdata = m2_test)
  m2_mse = mean((m2_pred - m2_test$positive_percent)^2)
  m2_base = mean(m2_data$positive_percent[m2_train])
  m2_base_mse = mean((m2_base - m2_test$positive_percent)^2)
  draw <- function() {
    par(mar = c(5.1, 5, 3.3, 1.5), las = 1, bty = "l",
        col.axis = "#334155", col.lab = "#0F172A", fg = "#64748B")
    plot(m2_data$median_playtime, m2_data$positive_percent, pch = 20,
         main = "Model 2: review percentage and playtime",
         xlab = "Median playtime in minutes", ylab = "Positive reviews (%)")
    abline(m2, col = "#D35425", lwd = 2)
  }
  list(fit = m2, rows = nrow(m2_data), train = length(m2_train),
       test = nrow(m2_test), mse = m2_mse, baseline_mse = m2_base_mse,
       draw = draw)
}
