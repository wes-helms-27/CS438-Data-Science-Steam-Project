fit_ratings_from_playtime <- function(steam) {
  # MODEL 2: Figure 2, review percentage and median playtime.
  # Require at least 50 reviews before using a title's positive-review percentage.
  # Keep recorded median playtimes above zero and at most 1,000 minutes.
  # The fitted slope is in percentage points per additional minute.
  m2_data = steam[steam$total_reviews >= 50 &
                  steam$median_playtime > 0 &
                  steam$median_playtime <= 1000, ]
  # Reset the random seed so repeated runs select the same training rows.
  # Sample roughly 80% without replacement. Negative indices select the
  # complement, which stays held out until evaluation.
  set.seed(438)
  m2_train = sample(1:nrow(m2_data), round(0.8 * nrow(m2_data)))
  m2_test = m2_data[-m2_train, ]
  # Fit the linear model using only training rows. In the formula,
  # the outcome is left of ~ and the predictor is right of ~.
  m2 = lm(positive_percent ~ median_playtime, data = m2_data, subset = m2_train)
  # Predict outcomes for the test rows, then average the squared differences
  # from the observed outcomes. Squaring gives large misses more weight.
  m2_pred = predict(m2, newdata = m2_test)
  m2_mse = mean((m2_pred - m2_test$positive_percent)^2)
  # Use the training outcome mean as a constant baseline prediction.
  # Score it on the same held-out rows for a fair comparison.
  m2_base = mean(m2_data$positive_percent[m2_train])
  m2_base_mse = mean((m2_base - m2_test$positive_percent)^2)
  # Keep the plot with this fit so Shiny can draw it when selected.
  draw <- function() {
    par(mar = c(5.1, 5, 3.3, 1.5), las = 1, bty = "l",
        col.axis = "#334155", col.lab = "#0F172A", fg = "#64748B")
    # Plot all eligible titles to show their spread, then overlay the line
    # fitted on training titles. Test metrics still use only held-out rows.
    plot(m2_data$median_playtime, m2_data$positive_percent, pch = 20,
         main = "Model 2: review percentage and playtime",
         xlab = "Median playtime in minutes", ylab = "Positive reviews (%)")
    abline(m2, col = "#D35425", lwd = 2)
  }
  # Return the fitted object, sample counts, both test errors, and the
  # plot function for use by the dashboard.
  list(fit = m2, rows = nrow(m2_data), train = length(m2_train),
       test = nrow(m2_test), mse = m2_mse, baseline_mse = m2_base_mse,
       draw = draw)
}
