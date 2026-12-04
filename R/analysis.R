# Wine Quality Analysis
# Reproducible analysis of the UCI red wine quality dataset.
# Run from the repository root: Rscript R/analysis.R

required_packages <- c("psych", "MASS", "cluster")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0) {
  stop(
    "Install the following packages first: ",
    paste(missing_packages, collapse = ", "),
    call. = FALSE
  )
}

suppressPackageStartupMessages({
  library(psych)
  library(MASS)
  library(cluster)
})

set.seed(2026)

# ---------------------------------------------------------------------------
# 1. Paths and data
# ---------------------------------------------------------------------------
dir.create("data/raw", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)

data_file <- file.path("data", "raw", "winequality-red.csv")
data_url <- paste0(
  "https://archive.ics.uci.edu/ml/machine-learning-databases/",
  "wine-quality/winequality-red.csv"
)

if (!file.exists(data_file)) {
  message("Downloading the red wine dataset from the UCI Machine Learning Repository...")
  download.file(data_url, data_file, mode = "wb", quiet = TRUE)
}

wine <- read.csv(data_file, sep = ";", stringsAsFactors = FALSE)
names(wine) <- make.names(names(wine))

expected_columns <- c(
  "fixed.acidity", "volatile.acidity", "citric.acid", "residual.sugar",
  "chlorides", "free.sulfur.dioxide", "total.sulfur.dioxide", "density",
  "pH", "sulphates", "alcohol", "quality"
)
if (!all(expected_columns %in% names(wine))) {
  stop("The downloaded file does not have the expected UCI red-wine columns.")
}

# ---------------------------------------------------------------------------
# 2. Data validation and descriptive analysis
# ---------------------------------------------------------------------------
validation <- data.frame(
  check = c("Rows", "Columns", "Missing cells", "Duplicate rows"),
  value = c(
    nrow(wine),
    ncol(wine),
    sum(is.na(wine)),
    sum(duplicated(wine))
  )
)
write.csv(validation, "outputs/tables/data_validation.csv", row.names = FALSE)

if (anyNA(wine)) {
  stop("Missing values were found. Review the source file before proceeding.")
}
if (!all(vapply(wine, is.numeric, logical(1)))) {
  stop("All expected dataset columns should be numeric.")
}

predictor_names <- setdiff(names(wine), "quality")
X <- wine[, predictor_names, drop = FALSE]

descriptive <- data.frame(
  variable = names(X),
  mean = vapply(X, mean, numeric(1)),
  sd = vapply(X, sd, numeric(1)),
  median = vapply(X, median, numeric(1)),
  min = vapply(X, min, numeric(1)),
  max = vapply(X, max, numeric(1))
)
write.csv(descriptive, "outputs/tables/descriptive_statistics.csv", row.names = FALSE)

quality_counts <- as.data.frame(table(wine$quality))
names(quality_counts) <- c("quality", "count")
quality_counts$proportion <- quality_counts$count / sum(quality_counts$count)
write.csv(quality_counts, "outputs/tables/quality_distribution.csv", row.names = FALSE)

png("outputs/figures/quality_distribution.png", width = 1200, height = 800, res = 140)
barplot(
  quality_counts$count,
  names.arg = quality_counts$quality,
  col = "steelblue",
  xlab = "Sensory quality score",
  ylab = "Number of wines",
  main = "Distribution of Red Wine Quality Scores"
)
dev.off()

# Correlations among physicochemical measurements
correlation_matrix <- cor(X)
write.csv(correlation_matrix, "outputs/tables/predictor_correlations.csv")

png("outputs/figures/correlation_matrix.png", width = 1200, height = 1100, res = 140)
op <- par(mar = c(10, 10, 3, 2))
image(
  1:ncol(correlation_matrix),
  1:nrow(correlation_matrix),
  t(correlation_matrix[nrow(correlation_matrix):1, ]),
  axes = FALSE,
  col = colorRampPalette(c("firebrick3", "white", "steelblue3"))(100),
  zlim = c(-1, 1),
  main = "Correlation Matrix of Physicochemical Variables"
)
axis(1, at = seq_along(predictor_names), labels = predictor_names, las = 2, cex.axis = 0.75)
axis(2, at = seq_along(predictor_names), labels = rev(predictor_names), las = 2, cex.axis = 0.75)
box()
par(op)
dev.off()

# ---------------------------------------------------------------------------
# 3. Factor analysis
#    This is an exploratory, unsupervised analysis of the 11 measurements.
# ---------------------------------------------------------------------------
X_scaled <- scale(X)
kmo_result <- psych::KMO(correlation_matrix)
bartlett_result <- psych::cortest.bartlett(correlation_matrix, n = nrow(X))

factorability <- data.frame(
  measure = c("Overall KMO", "Bartlett chi-square", "Bartlett df", "Bartlett p-value"),
  value = c(
    unname(kmo_result$MSA),
    unname(bartlett_result$chisq),
    unname(bartlett_result$df),
    unname(bartlett_result$p.value)
  )
)
write.csv(factorability, "outputs/tables/factorability_tests.csv", row.names = FALSE)

png("outputs/figures/parallel_analysis.png", width = 1200, height = 800, res = 140)
parallel_result <- psych::fa.parallel(
  X_scaled,
  fa = "fa",
  fm = "ml",
  n.iter = 100,
  main = "Parallel Analysis for Factor Retention"
)
dev.off()

n_factors <- parallel_result$nfact
if (is.null(n_factors) || is.na(n_factors) || n_factors < 1) {
  warning("Parallel analysis did not suggest a factor. Using one factor for exploration.")
  n_factors <- 1
}
n_factors <- min(as.integer(n_factors), ncol(X) - 1L)

factor_fit <- psych::fa(
  X_scaled,
  nfactors = n_factors,
  rotate = "varimax",
  fm = "ml",
  scores = "regression"
)

loadings <- as.data.frame(unclass(factor_fit$loadings))
loadings$variable <- rownames(loadings)
write.csv(loadings, "outputs/tables/factor_loadings.csv", row.names = FALSE)

factor_variance <- data.frame(
  factor = paste0("Factor_", seq_len(n_factors)),
  sum_of_squared_loadings = as.numeric(factor_fit$Vaccounted["SS loadings", ]),
  proportion_variance = as.numeric(factor_fit$Vaccounted["Proportion Var", ]),
  cumulative_variance = as.numeric(factor_fit$Vaccounted["Cumulative Var", ])
)
write.csv(factor_variance, "outputs/tables/factor_variance_explained.csv", row.names = FALSE)

factor_scores <- as.data.frame(factor_fit$scores)
names(factor_scores) <- paste0("Factor_", seq_len(n_factors))
write.csv(factor_scores, "outputs/tables/factor_scores.csv", row.names = FALSE)

# ---------------------------------------------------------------------------
# 4. Clustering on factor scores
#    Silhouette width is used to compare candidate cluster counts (2 to 6).
# ---------------------------------------------------------------------------
cluster_input <- scale(factor_scores)
candidate_k <- 2:min(6, nrow(cluster_input) - 1)
cluster_results <- lapply(candidate_k, function(k) {
  fit <- kmeans(cluster_input, centers = k, nstart = 50, iter.max = 100)
  sil <- cluster::silhouette(fit$cluster, dist(cluster_input))
  list(k = k, fit = fit, mean_silhouette = mean(sil[, "sil_width"]))
})
silhouette_summary <- data.frame(
  k = vapply(cluster_results, function(z) z$k, numeric(1)),
  mean_silhouette = vapply(cluster_results, function(z) z$mean_silhouette, numeric(1))
)
write.csv(silhouette_summary, "outputs/tables/clustering_silhouette.csv", row.names = FALSE)

best_cluster <- cluster_results[[which.max(silhouette_summary$mean_silhouette)]]
cluster_output <- data.frame(
  row_id = seq_len(nrow(wine)),
  quality = wine$quality,
  cluster = best_cluster$fit$cluster
)
write.csv(cluster_output, "outputs/tables/cluster_assignments.csv", row.names = FALSE)

# ---------------------------------------------------------------------------
# 5. Three-class discriminant analysis
#    Class cut-offs are explicit and retained consistently:
#    Poor <= 4, Average = 5-6, Good >= 7.
# ---------------------------------------------------------------------------
# Exact duplicate records can otherwise appear in both training and test sets.
# Keep the full data for descriptive, factor and clustering analyses, but use
# unique records for the holdout classification evaluation.
model_wine <- unique(wine)
model_wine$quality_group <- cut(
  model_wine$quality,
  breaks = c(-Inf, 4, 6, Inf),
  labels = c("Poor", "Average", "Good")
)
model_wine$quality_group <- factor(
  model_wine$quality_group,
  levels = c("Poor", "Average", "Good")
)

set.seed(2026)
class_rows <- split(seq_len(nrow(model_wine)), model_wine$quality_group)
train_rows <- unlist(lapply(class_rows, function(index) {
  sample(index, size = max(1, floor(0.70 * length(index))))
}), use.names = FALSE)
test_rows <- setdiff(seq_len(nrow(model_wine)), train_rows)

train_data <- model_wine[train_rows, c(predictor_names, "quality_group"), drop = FALSE]
test_data <- model_wine[test_rows, c(predictor_names, "quality_group"), drop = FALSE]

lda_fit <- MASS::lda(quality_group ~ ., data = train_data)
lda_prediction <- predict(lda_fit, newdata = test_data)$class

class_levels <- levels(model_wine$quality_group)
confusion <- table(
  Actual = factor(test_data$quality_group, levels = class_levels),
  Predicted = factor(lda_prediction, levels = class_levels)
)
write.csv(as.data.frame.matrix(confusion), "outputs/tables/lda_confusion_matrix.csv")

per_class <- do.call(rbind, lapply(class_levels, function(class_name) {
  tp <- confusion[class_name, class_name]
  fn <- sum(confusion[class_name, ]) - tp
  fp <- sum(confusion[, class_name]) - tp
  precision <- if ((tp + fp) == 0) NA_real_ else tp / (tp + fp)
  recall <- if ((tp + fn) == 0) NA_real_ else tp / (tp + fn)
  f1 <- if (is.na(precision) || is.na(recall) || (precision + recall) == 0) {
    NA_real_
  } else {
    2 * precision * recall / (precision + recall)
  }
  data.frame(
    class = class_name,
    support = sum(confusion[class_name, ]),
    precision = precision,
    recall = recall,
    f1_score = f1
  )
}))
write.csv(per_class, "outputs/tables/lda_class_metrics.csv", row.names = FALSE)

accuracy <- sum(diag(confusion)) / sum(confusion)
balanced_accuracy <- mean(per_class$recall, na.rm = TRUE)
macro_f1 <- mean(per_class$f1_score, na.rm = TRUE)
majority_class <- names(which.max(table(train_data$quality_group)))
majority_baseline <- mean(test_data$quality_group == majority_class)

model_metrics <- data.frame(
  metric = c("Accuracy", "Balanced accuracy", "Macro F1", "Majority-class baseline accuracy"),
  value = c(accuracy, balanced_accuracy, macro_f1, majority_baseline)
)
write.csv(model_metrics, "outputs/tables/lda_overall_metrics.csv", row.names = FALSE)

# ---------------------------------------------------------------------------
# 6. Session information for reproducibility
# ---------------------------------------------------------------------------
capture.output(sessionInfo(), file = "outputs/session_info.txt")

message("Unique records used for LDA: ", nrow(model_wine), " of ", nrow(wine), " original rows.")
message("Analysis complete. Review the CSV tables and PNG figures in outputs/.")
message("Holdout accuracy: ", round(accuracy, 3))
message("Holdout balanced accuracy: ", round(balanced_accuracy, 3))
message("Holdout macro F1: ", round(macro_f1, 3))
