# KNN outliers, used the Handbook of Anomaly Detection as reference

# using the same city filters and crime rates as the notebook, so the results match
prepare_crime_knn <- function(path) {
  crime <- read.csv(path, skip = 3, fileEncoding = "UTF-8-BOM")
  crime <- crime[!is.na(crime$City) & nzchar(crime$City), ]
  crime$X <- NULL
  names(crime) <- c(
    "state", "city", "population", "violent_crime", "murder", "rape",
    "robbery", "aggravated_assault", "property_crime", "burglary",
    "larceny_theft", "motor_vehicle_theft", "arson"
  )

  crime_vars <- c(
    "murder", "rape", "robbery", "aggravated_assault",
    "burglary", "larceny_theft", "motor_vehicle_theft", "arson"
  )
  numeric_vars <- c("population", crime_vars)
  crime[numeric_vars] <- lapply(crime[numeric_vars], function(values) {
    as.numeric(gsub(",", "", values, fixed = TRUE))
  })
  crime <- crime[complete.cases(crime[numeric_vars]) & crime$population >= 10000, ]
  rate_vars <- paste0(crime_vars, "_rate")
  crime[rate_vars] <- lapply(crime[crime_vars], function(count) {
    count / crime$population * 100000
  })

  # split the cities about in half
  set.seed(123)
  train_rows <- sample.int(nrow(crime), floor(nrow(crime) / 2))
  crime_train <- crime[train_rows, ]
  crime_test <- crime[-train_rows, ]

  # use the training means and standard deviations to scale both sets
  X_train <- scale(crime_train[rate_vars])
  X_test <- scale(
    crime_test[rate_vars],
    center = attr(X_train, "scaled:center"),
    scale = attr(X_train, "scaled:scale")
  )

  list(
    crime_train = crime_train, crime_test = crime_test, rate_vars = rate_vars,
    X_train = X_train, X_test = X_test
  )
}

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
knn_fit <- function(X_train, k = 5, contamination = 0.05) {
  decision_scores <- knn_scores(X_train, k)
  threshold <- quantile(decision_scores, 1 - contamination, names = FALSE)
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

# counting a tie as an outlier in the test table only so that the notebook's results match
confusion_matrix_threshold <- function(actual, score, threshold,
                                       ties_are_outliers = FALSE) {
  pred <- if (ties_are_outliers) score >= threshold else score > threshold
  table(Actual = factor(actual, levels = 0:1),
        Pred = factor(as.integer(pred), levels = 0:1))
}

# average the scores from the notebook's 20 values of k
knn_average <- function(X_train, X_test, k_list = seq(10, 200, by = 10)) {
  max_k <- max(k_list)
  # find the neighbors once and keep the distance for each k
  train_distances <- FNN::get.knnx(X_train, X_train, k = max_k)$nn.dist
  test_distances <- FNN::get.knnx(X_train, X_test, k = max_k)$nn.dist
  train_scores <- train_distances[, k_list, drop = FALSE]
  test_scores <- test_distances[, k_list, drop = FALSE]

  # use the training score means and population SDs, like the notebook
  centers <- colMeans(train_scores)
  centered_train <- sweep(train_scores, 2, centers, "-")
  scales <- sqrt(colMeans(centered_train^2))
  scales[scales == 0] <- 1
  list(
    train = rowMeans(scale(train_scores, center = centers, scale = scales)),
    test = rowMeans(scale(test_scores, center = centers, scale = scales))
  )
}

knn_theme <- function() {
  ggplot2::theme_classic(base_size = 12) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(hjust = 0.5),
      panel.border = ggplot2::element_rect(colour = "black", fill = NA),
      legend.position = "bottom"
    )
}

knn_histogram <- function(score, title, x_label, threshold) {
  # match the notebook's auto bins by using the narrower bin width
  score_range <- range(score)
  span <- diff(score_range)
  fd_width <- 2 * IQR(score) / length(score)^(1 / 3)
  bins <- ceiling(log2(length(score)) + 1)
  if (fd_width > 0) bins <- max(bins, ceiling(span / fd_width))
  if (span == 0) score_range <- score_range + c(-0.5, 0.5)
  breaks <- seq(score_range[1], score_range[2], length.out = bins + 1)

  ggplot2::ggplot(data.frame(score), ggplot2::aes(x = score)) +
    ggplot2::geom_histogram(breaks = breaks, closed = "left", fill = "#1F77B4") +
    ggplot2::geom_vline(
      ggplot2::aes(xintercept = threshold, linetype = "Cutoff"),
      colour = "black"
    ) +
    ggplot2::scale_linetype_manual(name = NULL, values = c(Cutoff = "dashed")) +
    ggplot2::labs(title = title, x = x_label, y = "Count") +
    knn_theme()
}

knn_scatter <- function(crime, pred) {
  crime$Group <- factor(pred, levels = 0:1, labels = c("Normal", "Outlier"))
  ggplot2::ggplot(
    crime[order(crime$Group), ],
    ggplot2::aes(x = robbery_rate, y = burglary_rate, fill = Group)
  ) +
    ggplot2::geom_point(shape = 21, colour = "grey25", stroke = 0.2,
                        size = 1.7, alpha = 0.8) +
    ggplot2::scale_fill_manual(values = c(Normal = "#440154", Outlier = "#FDE725")) +
    ggplot2::labs(
      title = "Scatter plot of test cities",
      x = "Robberies per 100,000 residents", y = "Burglaries per 100,000 residents"
    ) +
    knn_theme()
}
