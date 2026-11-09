fit_playtime_from_achievements <- function(steam) {
  # MODEL 5: Figure 6, playtime and achievements.
  # Restrict the sample to recorded median playtimes above zero and up to
  # 1,000 minutes, and titles with at most 100 achievements.
  # The fitted slope is in minutes per additional achievement.
  m5_data = steam[steam$median_playtime > 0 &
                  steam$median_playtime <= 1000 &
                  steam$achievements <= 100, ]
  # Reset the random seed so repeated runs select the same training rows.
  # Sample roughly 80% without replacement. Negative indices select the
  # complement, which stays held out until evaluation.
  set.seed(438)
  m5_train = sample(1:nrow(m5_data), round(0.8 * nrow(m5_data)))
  m5_test = m5_data[-m5_train, ]
  # Fit the linear model using only training rows. In the formula,
  # the outcome is left of ~ and the predictor is right of ~.
  m5 = lm(median_playtime ~ achievements, data = m5_data, subset = m5_train)
  # Predict outcomes for the test rows, then average the squared differences
  # from the observed outcomes. Squaring gives large misses more weight.
  m5_pred = predict(m5, newdata = m5_test)
  m5_mse = mean((m5_pred - m5_test$median_playtime)^2)
  # Use the training outcome mean as a constant baseline prediction.
  # Score it on the same held-out rows for a fair comparison.
  m5_base = mean(m5_data$median_playtime[m5_train])
  m5_base_mse = mean((m5_base - m5_test$median_playtime)^2)
  # Keep the plot with this fit so Shiny can draw it when selected.
  draw <- function() {
    par(mar = c(5.1, 5, 3.3, 1.5), las = 1, bty = "l",
        col.axis = "#334155", col.lab = "#0F172A", fg = "#64748B")
    # Plot eligible titles by achievement count and overlay the training fit.
    # The spread around the line shows how much playtime varies at similar counts.
    plot(m5_data$achievements, m5_data$median_playtime, pch = 20,
         main = "Model 5: playtime and achievements",
         xlab = "Number of achievements", ylab = "Median playtime in minutes")
    abline(m5, col = "#D35425", lwd = 2)
  }
  # Return the fitted object, sample counts, both test errors, and the
  # plot function for use by the dashboard.
  list(fit = m5, rows = nrow(m5_data), train = length(m5_train),
       test = nrow(m5_test), mse = m5_mse, baseline_mse = m5_base_mse,
       draw = draw)
}
