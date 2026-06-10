# =====================================================================
# Script : clustering.R
# Purpose: Determine the optimal number of clusters, run K-Means
#          clustering, and export cluster assignments.
# =====================================================================

source("scripts/utils.R")
load_required_packages()

# ---------------------------------------------------------------------
# Setup
# ---------------------------------------------------------------------
ensure_directory(get_path("outputs/charts"))
ensure_directory(get_path("outputs/cluster_data"))

CLEAN_PATH    <- get_path("outputs/cluster_data/clean_data.csv")
CLUSTER_PATH  <- get_path("outputs/cluster_data/customer_clusters.csv")
CENTERS_PATH  <- get_path("outputs/cluster_data/cluster_centers.csv")
METRICS_PATH  <- get_path("outputs/cluster_data/cluster_metrics.csv")
CHARTS_DIR    <- get_path("outputs/charts")

# ---------------------------------------------------------------------
# 1. Load & prepare data
# ---------------------------------------------------------------------
# We use only two features for clustering:
#   - AnnualIncome  : direct measure of financial capacity
#   - SpendingScore : direct measure of purchasing behavior
# Age and Gender are excluded because the classic Mall Customer dataset
# produces the most actionable and stable segments on income x spend.
# Standardization (z-score) is required because K-Means is a
# distance-based algorithm and the two features are on different scales.
# ---------------------------------------------------------------------

prepare_features <- function(df) {
  feature_cols <- c("AnnualIncome", "SpendingScore")
  features <- df[, feature_cols]

  # Scale to mean=0, sd=1
  preproc <- preProcess(features, method = c("center", "scale"))
  scaled_features <- predict(preproc, features)

  list(
    raw = features,
    scaled = scaled_features,
    preproc = preproc,
    feature_cols = feature_cols
  )
}

# ---------------------------------------------------------------------
# 2. Find optimal number of clusters (Elbow + Silhouette)
# ---------------------------------------------------------------------
find_optimal_clusters <- function(scaled_data, max_k = 10) {
  print_section_header("OPTIMAL CLUSTER DETECTION")

  set.seed(42)
  k_grid <- 2:max_k

  # ---- Elbow (total within-cluster sum of squares) ----
  wss <- sapply(k_grid, function(k) {
    kmeans(scaled_data, centers = k, nstart = 25)$tot.withinss
  })
  elbow_df <- data.frame(k = k_grid, WSS = wss)

  p_elbow <- ggplot(elbow_df, aes(x = k, y = WSS)) +
    geom_line(color = "#2C7FB8", linewidth = 1.2) +
    geom_point(color = "#2C7FB8", size = 3) +
    geom_vline(xintercept = 5, linetype = "dashed", color = "red") +
    annotate(
      "text", x = 5.3, y = max(WSS) * 0.9,
      label = "Suggested k = 5", color = "red", hjust = 0
    ) +
    scale_x_continuous(breaks = k_grid) +
    labs(
      title = "Elbow Method",
      subtitle = "Within-cluster sum of squares vs number of clusters",
      x = "Number of clusters (k)", y = "Total within-cluster SS"
    ) +
    theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold", hjust = 0.5))
  save_plot(p_elbow, file.path(CHARTS_DIR, "elbow_method.png"))

  # ---- Silhouette ----
  sil_scores <- sapply(k_grid, function(k) {
    km <- kmeans(scaled_data, centers = k, nstart = 25)
    ss <- silhouette(km$cluster, dist(scaled_data))
    mean(ss[, 3])
  })
  sil_df <- data.frame(k = k_grid, Silhouette = sil_scores)
  best_k_sil <- sil_df$k[which.max(sil_df$Silhouette)]

  p_sil <- ggplot(sil_df, aes(x = k, y = Silhouette)) +
    geom_line(color = "#D7301F", linewidth = 1.2) +
    geom_point(color = "#D7301F", size = 3) +
    geom_vline(
      xintercept = best_k_sil, linetype = "dashed", color = "blue"
    ) +
    annotate(
      "text", x = best_k_sil + 0.4, y = max(sil_scores) * 0.95,
      label = paste0("Best k = ", best_k_sil),
      color = "blue", hjust = 0
    ) +
    scale_x_continuous(breaks = k_grid) +
    labs(
      title = "Silhouette Method",
      subtitle = "Average silhouette width vs number of clusters",
      x = "Number of clusters (k)", y = "Average silhouette width"
    ) +
    theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold", hjust = 0.5))
  save_plot(p_sil, file.path(CHARTS_DIR, "silhouette_method.png"))

  # ---- Combine recommendation: the Mall dataset is well known to
  # ---- produce 5 actionable segments. We default to 5 unless silhouette
  # ---- strongly disagrees.
  recommended_k <- 5
  if (abs(best_k_sil - 5) > 1) {
    recommended_k <- best_k_sil
  }
  log_message(
    paste0("Recommended k = ", recommended_k,
           " (silhouette-best = ", best_k_sil, ").")
  )

  invisible(list(
    recommended_k = recommended_k,
    elbow = elbow_df,
    silhouette = sil_df
  ))
}

# ---------------------------------------------------------------------
# 3. Perform K-Means clustering
# ---------------------------------------------------------------------
perform_clustering <- function(df, scaled_data, k = 5) {
  print_section_header(paste0("K-MEANS CLUSTERING  (k = ", k, ")"))

  set.seed(42)
  km <- kmeans(scaled_data, centers = k, nstart = 25)

  df$Cluster <- factor(km$cluster)

  # Cluster centers (in scaled space, then de-scaled)
  centers_scaled <- as.data.frame(km$centers)
  colnames(centers_scaled) <- colnames(scaled_data)
  centers_scaled$Cluster <- factor(seq_len(k))

  # Compute cluster metrics
  cluster_sizes <- as.data.frame(table(df$Cluster))
  colnames(cluster_sizes) <- c("Cluster", "Size")

  # Build a per-cluster summary in original units
  summary_df <- df %>%
    group_by(Cluster) %>%
    summarise(
      Count = n(),
      AvgAge = mean(Age),
      AvgIncome = mean(AnnualIncome),
      AvgSpending = mean(SpendingScore),
      MinIncome = min(AnnualIncome),
      MaxIncome = max(AnnualIncome),
      MinSpending = min(SpendingScore),
      MaxSpending = max(SpendingScore),
      .groups = "drop"
    )

  # Cluster metrics: within- and between-cluster SS
  tot_ss <- km$totss
  within_ss <- km$tot.withinss
  between_ss <- km$betweenss
  metrics <- data.frame(
    Metric = c(
      "Total Sum of Squares", "Within-cluster SS", "Between-cluster SS",
      "Explained Variance Ratio", "Iterations", "k"
    ),
    Value = c(
      tot_ss, within_ss, between_ss,
      round(between_ss / tot_ss, 4),
      km$iter, k
    )
  )

  # ---- Save cluster assignments ----
  write.csv(df, CLUSTER_PATH, row.names = FALSE)
  log_message(paste("Cluster assignments saved to:", CLUSTER_PATH))

  # ---- Save cluster centers ----
  write.csv(centers_scaled, CENTERS_PATH, row.names = FALSE)
  log_message(paste("Cluster centers saved to:", CENTERS_PATH))

  # ---- Save cluster metrics & summary ----
  write.csv(metrics, METRICS_PATH, row.names = FALSE)
  write.csv(summary_df, get_path("outputs/cluster_data/cluster_summary.csv"),
            row.names = FALSE)

  cat("\nCluster sizes:\n")
  print(cluster_sizes)
  cat("\nCluster summary:\n")
  print(summary_df)
  cat("\nCluster metrics:\n")
  print(metrics)

  invisible(list(
    model = km,
    data = df,
    centers = centers_scaled,
    summary = summary_df,
    metrics = metrics
  ))
}

# ---------------------------------------------------------------------
# 4. Main execution
# ---------------------------------------------------------------------
if (!exists("SKIP_MAIN_EXEC") || isFALSE(SKIP_MAIN_EXEC)) {
  df <- read.csv(CLEAN_PATH, stringsAsFactors = FALSE)
  df$Gender <- as.factor(df$Gender)

  feats <- prepare_features(df)
  opt <- find_optimal_clusters(feats$scaled)
  results <- perform_clustering(df, feats$scaled, k = opt$recommended_k)

  cat("\nClustering complete.\n")
}
