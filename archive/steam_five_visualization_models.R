steam = read.csv("data/steam.csv")
steam$total_reviews = steam$positive_ratings + steam$negative_ratings
steam$positive_percent = 100 * steam$positive_ratings / steam$total_reviews
steam$year = as.numeric(substr(steam$release_date, 1, 4))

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
cat("MODEL 1: Price from ownership range, Figure 1\n")
cat("Test titles:", nrow(m1_test), "MSE:", round(m1_mse, 2),
    "Baseline MSE:", round(m1_base_mse, 2), "\n")
print(summary(m1))
plot(m1_pred, m1_test$price - m1_pred, pch = 20,
     main = "Model 1: price prediction errors",
     xlab = "Predicted price in GBP", ylab = "Actual minus predicted GBP")
abline(h = 0, col = "red")

# MODEL 2: Figure 2, review percentage and median playtime.
m2_data = steam[steam$total_reviews >= 50 &
                steam$median_playtime > 0 &
                steam$median_playtime <= 1000, ]
set.seed(438)
m2_train = sample(1:nrow(m2_data), round(0.8 * nrow(m2_data)))
m2_test = m2_data[-m2_train, ]
m2 = lm(positive_percent ~ median_playtime, data = m2_data, subset = m2_train)
m2_pred = predict(m2, newdata = m2_test)
m2_mse = mean((m2_pred - m2_test$positive_percent)^2)
m2_base = mean(m2_data$positive_percent[m2_train])
m2_base_mse = mean((m2_base - m2_test$positive_percent)^2)
cat("\nMODEL 2: Review percentage from playtime, Figure 2\n")
cat("Test titles:", nrow(m2_test), "MSE:", round(m2_mse, 2),
    "Baseline MSE:", round(m2_base_mse, 2), "\n")
print(summary(m2))
plot(m2_data$median_playtime, m2_data$positive_percent, pch = 20,
     main = "Model 2: review percentage and playtime",
     xlab = "Median playtime in minutes", ylab = "Positive reviews (%)")
abline(m2, col = "red", lwd = 2)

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
cat("\nMODEL 3: Review percentage from platform support, Figure 4\n")
cat("Test titles:", nrow(m3_test), "MSE:", round(m3_mse, 2),
    "Baseline MSE:", round(m3_base_mse, 2), "\n")
print(summary(m3))
boxplot(m3_test$positive_percent - m3_pred ~ m3_test$platform_group,
        main = "Model 3: rating errors by platform group",
        xlab = "Platform support", ylab = "Actual minus predicted percentage points",
        col = c("lightblue", "orange"), outline = FALSE)
abline(h = 0, col = "red")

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
cat("\nMODEL 4: Review percentage from release year, Figure 5\n")
cat("Test titles:", nrow(m4_test), "MSE:", round(m4_mse, 2),
    "Baseline MSE:", round(m4_base_mse, 2), "\n")
print(summary(m4))
plot(m4_data$year, m4_data$positive_percent, pch = 20,
     main = "Model 4: review percentage and release year",
     xlab = "Release year", ylab = "Positive reviews (%)")
abline(m4, col = "red", lwd = 2)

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
cat("\nMODEL 5: Median playtime from achievements, Figure 6\n")
cat("Test titles:", nrow(m5_test), "MSE:", round(m5_mse, 2),
    "Baseline MSE:", round(m5_base_mse, 2), "\n")
print(summary(m5))
plot(m5_data$achievements, m5_data$median_playtime, pch = 20,
     main = "Model 5: playtime and achievements",
     xlab = "Number of achievements", ylab = "Median playtime in minutes")
abline(m5, col = "red", lwd = 2)
