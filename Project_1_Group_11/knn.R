# KNN outliers, used the Handbook of Anomaly Detection as reference

library(FNN)
library(ggplot2)

source("cleaned_dataset.R")

# crime rate variables
rate_vars <- paste0(crime_vars, "_rate")

# split cities into training and test sets
set.seed(123)
train_rows <- sample.int(nrow(crime), floor(nrow(crime) / 2))

crime_train <- crime[train_rows, ]
crime_test <- crime[-train_rows, ]

# standardize using training means and standard deviations
X_train <- scale(crime_train[rate_vars])

X_test <- scale(
  crime_test[rate_vars],
  center = attr(X_train, "scaled:center"),
  scale = attr(X_train, "scaled:scale")
)


# use the distance to the kth nearest neighbor as the score
knn_scores <- function(X, k = 5, query = NULL) {
  X <- as.matrix(X)
  if (is.null(query)) {
    # leave out the city itself when scoring the training data for the cutoff
    distances <- FNN::get.knn(X, k = k)$nn.dist
  } else {
    distances <- FNN::get.knnx(X, as.matrix(query), k = k)$nn.dist
  }
  distances[, k]
}

# find the cutoff from the training scores
knn_fit <- function(X_train, k = 5) {
  decision_scores <- knn_scores(X_train, k)
  threshold <- quantile(decision_scores, 0.95, names = FALSE) #95th percentile
  list(k = k, decision_scores = decision_scores, threshold = threshold)
}

count_stat <- function(pred) {
  table(factor(pred, levels = 0:1))
}

# counts each group and get the average rates and scores
descriptive_stat_threshold <- function(X, pred_score, threshold) {
  group <- ifelse(pred_score < threshold, "Normal", "Outlier")
  counts <- table(group)
  means <- aggregate(
    cbind(as.data.frame(X), Anomaly_Score = pred_score),
    by = list(Group = group), FUN = mean
  )
  data.frame(
    Group = means$Group,
    Count = as.integer(counts[means$Group]),
    "Count %" = round(100 * as.numeric(counts[means$Group]) / length(group), 2),
    round(means[-1], 2),
    check.names = FALSE
  )
}

# average the scores from the 20 values of k
knn_average <- function(
    X_train, X_test,
    k_list = seq(10, 200, by = 10)
) {
  max_k <- max(k_list)
  
  # Training distances exclude each city's own distance of zero
  train_distances <- FNN::get.knn(
    X_train, k = max_k
  )$nn.dist
  
  # Test distances are measured against the training set
  test_distances <- FNN::get.knnx(
    X_train, X_test, k = max_k
  )$nn.dist
  
  # Extract distances for each selected k
  train_scores <- train_distances[, k_list, drop = FALSE]
  test_scores <- test_distances[, k_list, drop = FALSE]
  
  # Standardize each k's scores using training statistics
  centers <- colMeans(train_scores)
  
  centered_train <- sweep(
    train_scores, 2, centers, "-"
  )
  
  scales <- sqrt(colMeans(centered_train^2))
  scales[scales == 0] <- 1
  
  train_scaled <- scale(
    train_scores, center = centers, scale = scales
  )
  
  test_scaled <- scale(
    test_scores, center = centers, scale = scales
  )
  
  list(
    train = rowMeans(train_scaled),
    test = rowMeans(test_scaled)
  )
}

# plotting functions
knn_histogram <- function(score, title, x_label, threshold) {
  ggplot(data.frame(score), aes(x = score)) +
    geom_histogram(bins = 30, fill = "#1F77B4") +
    geom_vline(
      xintercept = threshold,
      linetype = "dashed",
      color = "black"
    ) +
    labs(title = title,
      x = x_label, y = "Count"
    )
}

knn_scatter <- function(crime, pred) {
  crime$Group <- factor(pred, levels = 0:1, labels = c("Normal", "Outlier"))
  ggplot(
    crime[order(crime$Group), ],
    aes(x = robbery_rate, y = burglary_rate, fill = Group)
  ) +
    geom_point(shape = 21, colour = "grey25", stroke = 0.2,
                        size = 1.7, alpha = 0.8) +
    scale_fill_manual(values = c(Normal = "steelblue", Outlier = "maroon")) +
    labs(
      title = "Scatter plot of test cities",
      x = "Robberies per 100,000 residents", y = "Burglaries per 100,000 residents"
    )
}
