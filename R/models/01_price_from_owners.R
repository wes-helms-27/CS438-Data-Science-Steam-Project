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
  # Keep ownership brackets in numeric order for the plot. The fitted
  # model gives all titles in a bracket the same predicted price.
  brackets <- c("0-20000", "20000-50000", "50000-100000", "100000-200000")
  labels <- c("0–20k", "20–50k", "50–100k", "100–200k")
  test_groups <- factor(m1_test$owners, levels = brackets, labels = labels)
  predicted_prices <- predict(m1, newdata = data.frame(owners = brackets))

  draw <- function() {
    par(mar = c(4.7, 7.2, 4.2, 1.4), las = 1, bty = "l",
        col.axis = "#334155", col.lab = "#0F172A", fg = "#64748B")

    # Each box shows the middle half of actual held-out prices. The line
    # inside the box marks the median. Hide points beyond the whiskers so
    # unusually expensive titles do not compress the rest of the chart.
    # All held-out prices still count toward MSE.
    boxes <- boxplot(m1_test$price ~ test_groups, plot = FALSE)
    x_limit <- range(c(0, boxes$stats, predicted_prices, m1_base), na.rm = TRUE)
    # bxp swaps the group and price axes when horizontal is TRUE.
    bxp(boxes, horizontal = TRUE, outline = FALSE,
        xlim = c(0.5, length(brackets) + 0.5), ylim = x_limit,
        boxfill = "#CFE5F2", boxcol = "#31546E", medcol = "#31546E",
        main = "Actual vs. predicted prices by ownership bracket",
        xlab = "Price (GBP)", ylab = "")
    mtext("Estimated owners", side = 2, line = 5.4, las = 0)

    # A dot marks the training-set mean for that bracket. The dashed line
    # marks the overall training mean, which the baseline uses for all titles.
    abline(v = m1_base, col = "#556575", lty = 2, lwd = 2)
    points(predicted_prices, seq_along(brackets), pch = 19,
           cex = 1.5, col = "#B7431B")
    mtext("Orange dot = model prediction   |   Dashed line = baseline",
          side = 3, line = 0.4, cex = 0.8, col = "#334155")
  }
  # Return the fitted object, sample counts, both test errors, and the
  # plot function for use by the dashboard.
  list(fit = m1, rows = nrow(m1_data), train = length(m1_train),
       test = nrow(m1_test), mse = m1_mse, baseline_mse = m1_base_mse,
       draw = draw)
}
