steam = read.csv("steam.csv")
# Create 2 new columns
steam$total_reviews = steam$positive_ratings + steam$negative_ratings
steam$positive_percent = 100 * steam$positive_ratings / steam$total_reviews
steam$year = as.numeric(substr(steam$release_date, 1, 4))


# MODEL 4: Figure 5, review percentage and release year.

# Keeps games from 2014 onward that have atleast 50 reviews
m4_data = steam[steam$total_reviews >= 50 & steam$year >= 2014, ]
# Randomly selects 50% of the games to build the model. The rest is for testing
set.seed(4)
m4_train = sample(1:nrow(m4_data), nrow(m4_data)/2)
m4_test = m4_data[-m4_train, ]
# lm() adds the best fit line using the training. Predict uses the line to estimate the positive review percentages
m4 = lm(positive_percent ~ year, data = m4_data, subset = m4_train)
m4_pred = predict(m4, newdata = m4_test)
# Prediction error
m4_mse = mean((m4_pred - m4_test$positive_percent)^2)

print(summary(m4))
m4_mse
png("model4_year_regression.png", width = 1000, height = 650)
plot(m4_data$year, m4_data$positive_percent, pch = 20,
     main = "Model 4: review percentage and release year",
     xlab = "Release year", ylab = "Positive reviews (%)")
abline(m4, col = "red", lwd = 2)
dev.off()



# MODEL 5: Figure 6, playtime and achievements.

# Keeps games with a median playtime of 1-1000 monutes and 100 or fewer achievements 
m5_data = steam[steam$median_playtime > 0 &
                steam$median_playtime <= 1000 &
                steam$achievements <= 100, ]

# Randomly selects 50% of the games to build the model. The rest is for testing
set.seed(2)
m5_train = sample(1:nrow(m5_data), nrow(m5_data)/2)
m5_test = m5_data[-m5_train, ]
# lm() adds the best fit line using the training. Predict uses the line to estimate the median playtime
m5 = lm(median_playtime ~ achievements, data = m5_data, subset = m5_train)
m5_pred = predict(m5, newdata = m5_test)
# Prediction error
m5_mse = mean((m5_pred - m5_test$median_playtime)^2)

print(summary(m5))
m5_mse
png("model5_achievements_regression.png", width = 1000, height = 650)
plot(m5_data$achievements, m5_data$median_playtime, pch = 20,
     main = "Model 5: playtime and achievements",
     xlab = "Number of achievements", ylab = "Median playtime in minutes")
abline(m5, col = "red", lwd = 2)
dev.off()
