## Isolation Forest implementation with crime dataset

library(isotree)
library(dplyr)
library(ggplot2)

source("cleaned_dataset.R")

#splits the cities into training and testing sets
set.seed(123)

train_rows <- sample.int(nrow(crime), floor(nrow(crime)/2))

crime_train <- crime[train_rows, ]
crime_test <- crime[-train_rows, ]

#selects the crime rate variables
X_train <- crime_train[, rate_vars]
X_test <- crime_test[, rate_vars]

#constructs the isolation forest using training data
iforest_model <- isolation.forest(
  X_train,
  ndim = 1,
  sample_size = 256,
  ntrees = 100,
  missing_action = "fail",
  seed = 4654
)

#calculates anomaly scores for training and testing data
train_scores <- predict(iforest_model, X_train, type = "score")

test_scores <- predict(iforest_model, X_test, type = "score")

#sets the anomaly threshold
iforest_threshold <- quantile(train_scores, 0.95)

#classifies cities as normal (0) or anomalous (1)
train_pred <- as.integer(train_scores > iforest_threshold)
test_pred <- as.integer(test_scores > iforest_threshold)

#creates a dataframe with testing results
iforest_results <- data.frame(
  city = crime_test$city,
  state = crime_test$state,
  crime_test[, rate_vars],
  score = test_scores,
  anomaly = test_pred
)

#sorts cities by anomaly score
iforest_results <- iforest_results[
  order(iforest_results$score, decreasing = TRUE), ]

head(iforest_results[, c("city", "state", "score", "anomaly")], 10)

## Visualizations

#plots the distribution of testing anomaly scores
iforest_hist <- ggplot(iforest_results, aes(x = score)) +
  geom_histogram(bins = 30, fill = "navyblue", color = "white") +
  geom_vline(
    xintercept = iforest_threshold,
    color = "maroon", linetype = "dashed",
    linewidth = 1.2
  ) +
  labs(
    title = "Distribution of Isolation Forest Anomaly Scores",
    x = "Anomaly Score",
    y = "Number of Cities"
  ) +
  theme_classic()

#calculates summary statistics for normal cities and outliers
iforest_stats <- iforest_results %>%
  mutate(Group = ifelse(anomaly == 1, "Outlier", "Normal")) %>%
  group_by(Group) %>%
  summarise(
    Count = n(),
    Percentage = 100 * n() / nrow(iforest_results),
    across(all_of(rate_vars), mean),
    Anomaly_Score = mean(score)
  ) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))

#compares robbery and burglary rates between normal cities and outliers
iforest_scatter <- ggplot(
  iforest_results[order(iforest_results$anomaly), ],
  aes(x = robbery_rate, y = burglary_rate,
      color = factor(anomaly))) +
  geom_point(alpha = 0.7, size = 2) +
  scale_color_manual(
    values = c("0" = "navyblue", "1" = "maroon"),
    labels = c("Normal", "Outlier")
  ) +
  labs(
    title = "Isolation Forest: Crime Anomalies",
    x = "Robberies per 100,000 Residents",
    y = "Burglaries per 100,000 Residents",
    color = "Classification"
  ) +
  theme_classic()