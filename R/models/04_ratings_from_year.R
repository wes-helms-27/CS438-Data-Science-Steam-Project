fit_ratings_from_year <- function(steam) {
  # MODEL 4: Figure 5, review percentage and release year.
  m4_data = steam[steam$total_reviews >= 50 & steam$year >= 2014, ]
  set.seed(438)
  m4_train = sample(1:nrow(m4_data), round(0.8 * nrow(m4_data)))
  m4_test = m4_data[-m4_train, ]
  m4 = lm(positive_percent ~ year, data = m4_data, subset = m4_train)
  m4_pred = predict(m4, newdata = m4_test)
  m4_mse = mean((m4_pred - m4_test$positive_percent)^2)
  m4_base = mean(m4_data$positive_percent[m4_train])
  m4_base_mse = mean((m4_base - m4_test$positive_percent)^2)
  draw <- function() {
    par(mar = c(5.1, 5, 3.3, 1.5), las = 1, bty = "l",
        col.axis = "#334155", col.lab = "#0F172A", fg = "#64748B")
    plot(m4_data$year, m4_data$positive_percent, pch = 20,
         main = "Model 4: review percentage and release year",
         xlab = "Release year", ylab = "Positive reviews (%)")
    abline(m4, col = "#D35425", lwd = 2)
  }
  list(fit = m4, rows = nrow(m4_data), train = length(m4_train),
       test = nrow(m4_test), mse = m4_mse, baseline_mse = m4_base_mse,
       draw = draw)
}
