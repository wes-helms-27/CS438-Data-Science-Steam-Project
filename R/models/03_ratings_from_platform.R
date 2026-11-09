fit_ratings_from_platform <- function(steam) {
  # MODEL 3: Figure 4, review percentage and platform support.
  m3_data = steam[steam$total_reviews >= 50 &
                  (steam$platforms == "windows" | grepl(";", steam$platforms)), ]
  m3_data$platform_group = ifelse(m3_data$platforms == "windows",
                                   "Windows only", "Multiple platforms")
  set.seed(438)
  m3_train = sample(1:nrow(m3_data), round(0.8 * nrow(m3_data)))
  m3_test = m3_data[-m3_train, ]
  m3 = lm(positive_percent ~ platform_group, data = m3_data, subset = m3_train)
  m3_pred = predict(m3, newdata = m3_test)
  m3_mse = mean((m3_pred - m3_test$positive_percent)^2)
  m3_base = mean(m3_data$positive_percent[m3_train])
  m3_base_mse = mean((m3_base - m3_test$positive_percent)^2)
  draw <- function() {
    par(mar = c(5.1, 5, 3.3, 1.5), las = 1, bty = "l",
        col.axis = "#334155", col.lab = "#0F172A", fg = "#64748B")
    boxplot(m3_test$positive_percent - m3_pred ~ m3_test$platform_group,
            main = "Model 3: rating errors by platform group",
            xlab = "Platform support", ylab = "Actual minus predicted percentage points",
            col = c("lightblue", "orange"), outline = FALSE)
    abline(h = 0, col = "#D35425")
  }
  list(fit = m3, rows = nrow(m3_data), train = length(m3_train),
       test = nrow(m3_test), mse = m3_mse, baseline_mse = m3_base_mse,
       draw = draw)
}
