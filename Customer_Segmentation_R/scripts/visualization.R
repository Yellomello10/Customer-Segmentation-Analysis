# =====================================================================
# Script : visualization.R
# Purpose: Generate advanced cluster visualizations for portfolio.
# =====================================================================

source("scripts/utils.R")
load_required_packages()

# ---------------------------------------------------------------------
# Setup
# ---------------------------------------------------------------------
ensure_directory(get_path("outputs/charts"))

CLUSTER_PATH <- get_path("outputs/cluster_data/customer_clusters.csv")
CHARTS_DIR   <- get_path("outputs/charts")

# Consistent cluster color palette
CLUSTER_COLORS <- c(
  "#E41A1C", "#377EB8", "#4DAF4A", "#984EA3", "#FF7F00",
  "#1B9E77", "#D95F02", "#7570B3"
)

PUB_THEME <- theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    plot.subtitle = element_text(size = 11, hjust = 0.5, color = "grey30"),
    axis.title = element_text(face = "bold"),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

# ---------------------------------------------------------------------
# 1. Cluster scatter plot (Income vs Spending)
# ---------------------------------------------------------------------
plot_cluster_scatter <- function(df) {
  centroids <- df %>%
    group_by(Cluster) %>%
    summarise(
      AvgIncome = mean(AnnualIncome),
      AvgSpending = mean(SpendingScore),
      .groups = "drop"
    )

  p <- ggplot(df, aes(x = AnnualIncome, y = SpendingScore,
                      color = Cluster, shape = Cluster)) +
    geom_point(size = 3.5, alpha = 0.8) +
    geom_point(
      data = centroids,
      aes(x = AvgIncome, y = AvgSpending),
      color = "black", size = 7, shape = 8, stroke = 1.4,
      inherit.aes = FALSE
    ) +
    geom_label(
      data = centroids,
      aes(x = AvgIncome, y = AvgSpending, label = Cluster),
      hjust = 0.5, vjust = -1.2, color = "black", fill = "white",
      label.size = 0, fontface = "bold", inherit.aes = FALSE
    ) +
    scale_color_manual(values = CLUSTER_COLORS) +
    labs(
      title = "Customer Segments: Income vs Spending",
      subtitle = "Centroids marked with stars; cluster IDs labelled",
      x = "Annual Income (k$)", y = "Spending Score (1-100)"
    ) +
    PUB_THEME
  save_plot(p, file.path(CHARTS_DIR, "cluster_scatter.png"),
            width = 10, height = 7)
  invisible(p)
}

# ---------------------------------------------------------------------
# 2. Cluster density plot (2D density per cluster)
# ---------------------------------------------------------------------
plot_cluster_density <- function(df) {
  p <- ggplot(df, aes(x = AnnualIncome, y = SpendingScore)) +
    geom_point(color = "grey70", size = 1, alpha = 0.4) +
    stat_density_2d(
      aes(color = Cluster),
      linewidth = 0.8, bins = 8
    ) +
    scale_color_manual(values = CLUSTER_COLORS) +
    labs(
      title = "Cluster Density Map",
      subtitle = "2D density contours per customer segment",
      x = "Annual Income (k$)", y = "Spending Score (1-100)"
    ) +
    PUB_THEME
  save_plot(p, file.path(CHARTS_DIR, "cluster_density.png"),
            width = 10, height = 7)
  invisible(p)
}

# ---------------------------------------------------------------------
# 3. Income vs Spending map with cluster regions (factoextra-style)
# ---------------------------------------------------------------------
plot_income_spend_map <- function(df) {
  fviz_data <- df[, c("AnnualIncome", "SpendingScore", "Cluster")]
  p <- ggplot(fviz_data, aes(x = AnnualIncome, y = SpendingScore,
                             color = Cluster, fill = Cluster)) +
    geom_point(size = 3, alpha = 0.7) +
    geom_mark_ellipse(
      aes(fill = Cluster), alpha = 0.12, show.legend = FALSE
    ) +
    scale_color_manual(values = CLUSTER_COLORS) +
    scale_fill_manual(values = CLUSTER_COLORS) +
    labs(
      title = "Customer Segment Map",
      subtitle = "Income vs Spending Score with cluster regions",
      x = "Annual Income (k$)", y = "Spending Score (1-100)"
    ) +
    PUB_THEME
  save_plot(p, file.path(CHARTS_DIR, "income_spending_map.png"),
            width = 11, height = 7)
  invisible(p)
}

# ---------------------------------------------------------------------
# 4. Cluster distribution (bar chart of cluster sizes)
# ---------------------------------------------------------------------
plot_cluster_distribution <- function(df) {
  counts <- as.data.frame(table(df$Cluster))
  colnames(counts) <- c("Cluster", "Count")
  counts$Percent <- round(100 * counts$Count / sum(counts$Count), 1)
  counts$Label <- paste0(counts$Count, " (", counts$Percent, "%)")

  p <- ggplot(counts, aes(x = Cluster, y = Count, fill = Cluster)) +
    geom_col(color = "white", width = 0.7) +
    geom_text(aes(label = Label), vjust = -0.5, fontface = "bold") +
    scale_fill_manual(values = CLUSTER_COLORS) +
    labs(
      title = "Cluster Distribution",
      subtitle = "Number of customers and share of total per cluster",
      x = "Cluster", y = "Number of Customers"
    ) +
    PUB_THEME +
    theme(legend.position = "none")
  save_plot(p, file.path(CHARTS_DIR, "cluster_distribution.png"),
            width = 9, height = 6)
  invisible(p)
}

# ---------------------------------------------------------------------
# 5. Cluster summary dashboard
# ---------------------------------------------------------------------
plot_cluster_dashboard <- function(df) {
  # Panel A: Avg income per cluster
  p_income <- ggplot(df, aes(x = Cluster, y = AnnualIncome, fill = Cluster)) +
    geom_boxplot(alpha = 0.85) +
    scale_fill_manual(values = CLUSTER_COLORS) +
    labs(
      title = "Income by Cluster",
      x = "Cluster", y = "Annual Income (k$)"
    ) +
    PUB_THEME +
    theme(legend.position = "none")

  # Panel B: Avg spending per cluster
  p_spend <- ggplot(df, aes(x = Cluster, y = SpendingScore, fill = Cluster)) +
    geom_boxplot(alpha = 0.85) +
    scale_fill_manual(values = CLUSTER_COLORS) +
    labs(
      title = "Spending by Cluster",
      x = "Cluster", y = "Spending Score (1-100)"
    ) +
    PUB_THEME +
    theme(legend.position = "none")

  # Panel C: Avg age per cluster
  p_age <- ggplot(df, aes(x = Cluster, y = Age, fill = Cluster)) +
    geom_boxplot(alpha = 0.85) +
    scale_fill_manual(values = CLUSTER_COLORS) +
    labs(
      title = "Age by Cluster",
      x = "Cluster", y = "Age (years)"
    ) +
    PUB_THEME +
    theme(legend.position = "none")

  # Panel D: Gender mix per cluster
  gender_df <- df %>%
    group_by(Cluster, Gender) %>%
    summarise(Count = n(), .groups = "drop") %>%
    group_by(Cluster) %>%
    mutate(Percent = 100 * Count / sum(Count))
  p_gender <- ggplot(gender_df,
                     aes(x = Cluster, y = Percent, fill = Gender)) +
    geom_col(position = "fill", color = "white") +
    scale_y_continuous(labels = scales::percent_format()) +
    scale_fill_brewer(palette = "Set2") +
    labs(
      title = "Gender Mix by Cluster",
      x = "Cluster", y = "Share"
    ) +
    PUB_THEME

  # Combine
  png(file.path(CHARTS_DIR, "cluster_summary_dashboard.png"),
      width = 2800, height = 2200, res = 250)
  grid.arrange(p_income, p_spend, p_age, p_gender, ncol = 2, nrow = 2)
  dev.off()
  log_message("Saved cluster summary dashboard.")
}

# ---------------------------------------------------------------------
# 6. Run all
# ---------------------------------------------------------------------
generate_all_visualizations <- function(df) {
  print_section_header("GENERATING CLUSTER VISUALIZATIONS")
  plot_cluster_scatter(df)
  plot_cluster_density(df)
  plot_income_spend_map(df)
  plot_cluster_distribution(df)
  plot_cluster_dashboard(df)
  log_message("All visualizations generated.")
}

if (!exists("SKIP_MAIN_EXEC") || isFALSE(SKIP_MAIN_EXEC)) {
  df <- read.csv(CLUSTER_PATH, stringsAsFactors = FALSE)
  df$Cluster <- as.factor(df$Cluster)
  generate_all_visualizations(df)
  cat("\nVisualization complete.\n")
}
