fit_playtime_from_achievements <- function(steam) {
  # MODEL 5: Figure 6, playtime and achievements.
  m5_data = steam[steam$median_playtime > 0 &
                  steam$median_playtime <= 1000 &
                  steam$achievements <= 100, ]
  set.seed(438)
  m5_train = sample(1:nrow(m5_data), round(0.8 * nrow(m5_data)))
  m5_test = m5_data[-m5_train, ]
  m5 = lm(median_playtime ~ achievements, data = m5_data, subset = m5_train)
  m5_pred = predict(m5, newdata = m5_test)
  m5_mse = mean((m5_pred - m5_test$median_playtime)^2)
  m5_base = mean(m5_data$median_playtime[m5_train])
  m5_base_mse = mean((m5_base - m5_test$median_playtime)^2)
  draw <- function() {
    par(mar = c(5.1, 5, 3.3, 1.5), las = 1, bty = "l",
        col.axis = "#334155", col.lab = "#0F172A", fg = "#64748B")
    plot(m5_data$achievements, m5_data$median_playtime, pch = 20,
         main = "Model 5: playtime and achievements",
         xlab = "Number of achievements", ylab = "Median playtime in minutes")
    abline(m5, col = "#D35425", lwd = 2)
  }
  list(fit = m5, rows = nrow(m5_data), train = length(m5_train),
       test = nrow(m5_test), mse = m5_mse, baseline_mse = m5_base_mse,
       draw = draw)
}
