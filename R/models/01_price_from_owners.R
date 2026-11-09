fit_price_from_owners <- function(steam) {
  # MODEL 1: Figure 1, price and ownership range
  # Buckets for ranges of owners
  # Note, data set uses British Pounds
  # Keep the four lowest estimated ownership brackets from the original analysis.
  # The ownership values are text categories, so the model fits a mean price
  # for each bracket instead of using a numeric owner count.
  m1_data = steam[steam$owners == "0-20000" |
                  steam$owners == "20000-50000" |
                  steam$owners == "50000-100000" |
                  steam$owners == "100000-200000", ]
  # Reset the random seed so repeated runs select the same training rows.
  # Sample roughly 80% without replacement. Negative indices select the
  # complement, which stays held out until evaluation.
  set.seed(438)
  m1_train = sample(1:nrow(m1_data), round(0.8 * nrow(m1_data)))
  m1_test = m1_data[-m1_train, ]
  # Fit the linear model using only training rows. In the formula,
  # the outcome is left of ~ and the predictor is right of ~.
  m1 = lm(price ~ owners, data = m1_data, subset = m1_train)
  # Predict outcomes for the test rows, then average the squared differences
  # from the observed outcomes. Squaring gives large misses more weight.
  m1_pred = predict(m1, newdata = m1_test)
  m1_mse = mean((m1_pred - m1_test$price)^2)
  # Use the training outcome mean as a constant baseline prediction.
  # Score it on the same held-out rows for a fair comparison.
  m1_base = mean(m1_data$price[m1_train])
  m1_base_mse = mean((m1_base - m1_test$price)^2)
  # Keep the plot with this fit so Shiny can draw it when selected.
  draw <- function() {
    par(mar = c(5.1, 5, 3.3, 1.5), las = 1, bty = "l",
        col.axis = "#334155", col.lab = "#0F172A", fg = "#64748B")
    # Plot held-out residuals against predicted price. Each ownership bracket
    # shares a fitted price, producing a vertical band. Positive errors mean
    # the game cost more than predicted.
    plot(m1_pred, m1_test$price - m1_pred, pch = 20,
         main = "Model 1: price prediction errors",
         xlab = "Predicted price in GBP", ylab = "Actual minus predicted GBP")
    abline(h = 0, col = "#D35425")
  }
  # Return the fitted object, sample counts, both test errors, and the
  # plot function for use by the dashboard.
  list(fit = m1, rows = nrow(m1_data), train = length(m1_train),
       test = nrow(m1_test), mse = m1_mse, baseline_mse = m1_base_mse,
       draw = draw)
}
