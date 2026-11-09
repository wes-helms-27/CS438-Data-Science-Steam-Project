steam = read.csv("steam.csv")
steam$total_reviews = steam$positive_ratings + steam$negative_ratings
steam$positive_percent = 100 * steam$positive_ratings / steam$total_reviews
steam$year = as.numeric(substr(steam$release_date, 1, 4))

# MODEL 2: Figure 2, review percentage and median playtime.
m2_data = steam[steam$total_reviews >= 50 &
                steam$median_playtime > 0 &
                steam$median_playtime <= 1000, ]
set.seed(1)
m2_train = sample(1:nrow(m2_data), round(0.5 * nrow(m2_data)))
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
set.seed(1)
m3_train = sample(1:nrow(m3_data), round(0.5 * nrow(m3_data)))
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
