fit_price_from_owners <- function(steam) {
  # MODEL 1: Figure 1, price and ownership range
  # Buckets for ranges of owners
  # Note, data set uses British Pounds
  m1_data = steam[steam$owners == "0-20000" |
                  steam$owners == "20000-50000" |
                  steam$owners == "50000-100000" |
                  steam$owners == "100000-200000", ]
  set.seed(438)
  m1_train = sample(1:nrow(m1_data), round(0.8 * nrow(m1_data)))
  m1_test = m1_data[-m1_train, ]
  m1 = lm(price ~ owners, data = m1_data, subset = m1_train)
  m1_pred = predict(m1, newdata = m1_test)
  m1_mse = mean((m1_pred - m1_test$price)^2)
  m1_base = mean(m1_data$price[m1_train])
  m1_base_mse = mean((m1_base - m1_test$price)^2)
  draw <- function() {
    par(mar = c(5.1, 5, 3.3, 1.5), las = 1, bty = "l",
        col.axis = "#334155", col.lab = "#0F172A", fg = "#64748B")
    plot(m1_pred, m1_test$price - m1_pred, pch = 20,
         main = "Model 1: price prediction errors",
         xlab = "Predicted price in GBP", ylab = "Actual minus predicted GBP")
    abline(h = 0, col = "#D35425")
  }
  list(fit = m1, rows = nrow(m1_data), train = length(m1_train),
       test = nrow(m1_test), mse = m1_mse, baseline_mse = m1_base_mse,
       draw = draw)
}
