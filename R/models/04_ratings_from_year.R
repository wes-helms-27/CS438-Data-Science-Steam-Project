fit_ratings_from_year <- function(steam) {
  # MODEL 4: Figure 5, review percentage and release year.
  # Use titles released from 2014 onward with at least 50 reviews.
  # Release year is numeric, so the slope is in percentage points per year.
  # The 2019 snapshot includes only part of the final release year.
  m4_data = steam[steam$total_reviews >= 50 & steam$year >= 2014, ]
  # Reset the random seed so repeated runs select the same training rows.
  # Sample roughly 80% without replacement. Negative indices select the
  # complement, which stays held out until evaluation.
  set.seed(438)
  m4_train = sample(1:nrow(m4_data), round(0.8 * nrow(m4_data)))
  m4_test = m4_data[-m4_train, ]
  # Fit the linear model using only training rows. In the formula,
  # the outcome is left of ~ and the predictor is right of ~.
  m4 = lm(positive_percent ~ year, data = m4_data, subset = m4_train)
  # Predict outcomes for the test rows, then average the squared differences
  # from the observed outcomes. Squaring gives large misses more weight.
  m4_pred = predict(m4, newdata = m4_test)
  m4_mse = mean((m4_pred - m4_test$positive_percent)^2)
  # Use the training outcome mean as a constant baseline prediction.
  # Score it on the same held-out rows for a fair comparison.
  m4_base = mean(m4_data$positive_percent[m4_train])
  m4_base_mse = mean((m4_base - m4_test$positive_percent)^2)
  # Keep the plot with this fit so Shiny can draw it when selected.
  draw <- function() {
    par(mar = c(5.1, 5, 3.3, 1.5), las = 1, bty = "l",
        col.axis = "#334155", col.lab = "#0F172A", fg = "#64748B")
    # Plot eligible titles by release year. Integer years create vertical columns.
    # The line comes from training titles and the metrics come from held-out titles.
    plot(m4_data$year, m4_data$positive_percent, pch = 20,
         main = "Model 4: review percentage and release year",
         xlab = "Release year", ylab = "Positive reviews (%)")
    abline(m4, col = "#D35425", lwd = 2)
  }
  # Return the fitted object, sample counts, both test errors, and the
  # plot function for use by the dashboard.
  list(fit = m4, rows = nrow(m4_data), train = length(m4_train),
       test = nrow(m4_test), mse = m4_mse, baseline_mse = m4_base_mse,
       draw = draw)
}
