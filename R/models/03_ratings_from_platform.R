fit_ratings_from_platform <- function(steam) {
  # MODEL 3: Figure 4, review percentage and platform support.
  # Require at least 50 reviews. Keep exact Windows-only entries and titles whose
  # platform lists contain a semicolon, which separates multiple platforms.
  # The model fits a separate average positive-review percentage for each group.
  m3_data = steam[steam$total_reviews >= 50 &
                  (steam$platforms == "windows" | grepl(";", steam$platforms)), ]
  # Turn the original platform strings into two readable group labels.
  m3_data$platform_group = ifelse(m3_data$platforms == "windows",
                                   "Windows only", "Multiple platforms")
  # Reset the random seed so repeated runs select the same training rows.
  # Sample roughly 80% without replacement. Negative indices select the
  # complement, which stays held out until evaluation.
  set.seed(438)
  m3_train = sample(1:nrow(m3_data), round(0.8 * nrow(m3_data)))
  m3_test = m3_data[-m3_train, ]
  # Fit the linear model using only training rows. In the formula,
  # the outcome is left of ~ and the predictor is right of ~.
  m3 = lm(positive_percent ~ platform_group, data = m3_data, subset = m3_train)
  # Predict outcomes for the test rows, then average the squared differences
  # from the observed outcomes. Squaring gives large misses more weight.
  m3_pred = predict(m3, newdata = m3_test)
  m3_mse = mean((m3_pred - m3_test$positive_percent)^2)
  # Use the training outcome mean as a constant baseline prediction.
  # Score it on the same held-out rows for a fair comparison.
  m3_base = mean(m3_data$positive_percent[m3_train])
  m3_base_mse = mean((m3_base - m3_test$positive_percent)^2)
  # Keep the plot with this fit so Shiny can draw it when selected.
  draw <- function() {
    par(mar = c(5.1, 5, 3.3, 1.5), las = 1, bty = "l",
        col.axis = "#334155", col.lab = "#0F172A", fg = "#64748B")
    # Group held-out residuals by platform support and use zero as a reference.
    # Hiding outlier markers changes the display only. The MSE includes all errors.
    boxplot(m3_test$positive_percent - m3_pred ~ m3_test$platform_group,
            main = "Model 3: rating errors by platform group",
            xlab = "Platform support", ylab = "Actual minus predicted percentage points",
            col = c("lightblue", "orange"), outline = FALSE)
    abline(h = 0, col = "#D35425")
  }
  # Return the fitted object, sample counts, both test errors, and the
  # plot function for use by the dashboard.
  list(fit = m3, rows = nrow(m3_data), train = length(m3_train),
       test = nrow(m3_test), mse = m3_mse, baseline_mse = m3_base_mse,
       draw = draw)
}
