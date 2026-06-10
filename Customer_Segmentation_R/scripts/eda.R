# =====================================================================
# Script : eda.R
# Purpose: Perform exploratory data analysis on the cleaned dataset
#          and save publication-quality visualizations.
# =====================================================================

source("scripts/utils.R")
source("scripts/data_cleaning.R")

# ---------------------------------------------------------------------
# Setup
# ---------------------------------------------------------------------
ensure_directory(get_path("outputs/charts"))
load_required_packages()

CLEAN_PATH <- get_path("outputs/cluster_data/clean_data.csv")
CHARTS_DIR <- get_path("outputs/charts")

# Common theme for all publication-quality plots
PUB_THEME <- theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    plot.subtitle = element_text(size = 11, hjust = 0.5, color = "grey30"),
    axis.title = element_text(face = "bold"),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

# ---------------------------------------------------------------------
# 1. Load data
# ---------------------------------------------------------------------
df <- read.csv(CLEAN_PATH, stringsAsFactors = FALSE)
df$Gender <- as.factor(df$Gender)
log_message(paste("EDA loaded", nrow(df), "rows."))

# ---------------------------------------------------------------------
# 2. Helper to build & save plots
# ---------------------------------------------------------------------
save_chart <- function(plot, name, w = 9, h = 6) {
  plot <- plot + PUB_THEME
  save_plot(plot, file.path(CHARTS_DIR, name), width = w, height = h)
}

# ---------------------------------------------------------------------
# 3. EDA function
# ---------------------------------------------------------------------
perform_eda <- function(df) {
  print_section_header("EXPLORATORY DATA ANALYSIS")

  # ---- 3.1 Gender distribution ----
  p_gender <- ggplot(df, aes(x = Gender, fill = Gender)) +
    geom_bar(color = "white") +
    geom_text(
      stat = "count", aes(label = ..count..),
      vjust = -0.5, fontface = "bold"
    ) +
    scale_fill_brewer(palette = "Set2") +
    labs(
      title = "Gender Distribution",
      subtitle = "Customer count by gender",
      x = "Gender", y = "Count"
    )
  save_chart(p_gender, "01_gender_distribution.png")

  # ---- 3.2 Age distribution ----
  p_age <- ggplot(df, aes(x = Age, fill = Gender)) +
    geom_histogram(binwidth = 5, color = "white", alpha = 0.85) +
    scale_fill_brewer(palette = "Set2") +
    labs(
      title = "Age Distribution",
      subtitle = "Customer count by age group and gender",
      x = "Age (years)", y = "Count"
    )
  save_chart(p_age, "02_age_distribution.png", w = 10)

  # ---- 3.3 Income distribution ----
  p_income <- ggplot(df, aes(x = AnnualIncome, fill = Gender)) +
    geom_histogram(binwidth = 5, color = "white", alpha = 0.85) +
    scale_fill_brewer(palette = "Set2") +
    labs(
      title = "Annual Income Distribution",
      subtitle = "Customer count by income bracket (k$)",
      x = "Annual Income (k$)", y = "Count"
    )
  save_chart(p_income, "03_income_distribution.png", w = 10)

  # ---- 3.4 Spending score distribution ----
  p_spend <- ggplot(df, aes(x = SpendingScore, fill = Gender)) +
    geom_histogram(binwidth = 5, color = "white", alpha = 0.85) +
    scale_fill_brewer(palette = "Set2") +
    labs(
      title = "Spending Score Distribution",
      subtitle = "Customer count by spending score (1-100)",
      x = "Spending Score (1-100)", y = "Count"
    )
  save_chart(p_spend, "04_spending_distribution.png", w = 10)

  # ---- 3.5 Correlation matrix ----
  numeric_df <- df[, c("Age", "AnnualIncome", "SpendingScore")]
  corr_mat <- cor(numeric_df)
  png(file.path(CHARTS_DIR, "05_correlation_matrix.png"),
      width = 2000, height = 1800, res = 300)
  corrplot(
    corr_mat,
    method = "color",
    type = "upper",
    addCoef.col = "black",
    tl.col = "black",
    number.cex = 1.1,
    col = colorRampPalette(c("#6D9EC1", "white", "#E46726"))(200),
    title = "Correlation Matrix of Numerical Features",
    mar = c(0, 0, 2, 0)
  )
  dev.off()
  log_message("Saved correlation matrix plot.")

  # ---- 3.6 Pair plot (GGally) ----
  png(file.path(CHARTS_DIR, "06_pair_plot.png"),
      width = 2400, height = 2400, res = 250)
  print(
    ggpairs(
      numeric_df,
      title = "Pair Plot of Customer Features",
      progress = FALSE
    ) + theme_minimal()
  )
  dev.off()
  log_message("Saved pair plot.")

  # ---- 3.7 Bonus: Income vs Spending colored by Gender ----
  p_income_spend <- ggplot(
    df, aes(x = AnnualIncome, y = SpendingScore, color = Gender)
  ) +
    geom_point(size = 3, alpha = 0.7) +
    geom_smooth(method = "lm", se = FALSE, linetype = "dashed") +
    scale_color_brewer(palette = "Set1") +
    labs(
      title = "Annual Income vs Spending Score",
      subtitle = "Relationship between income and spending behavior",
      x = "Annual Income (k$)", y = "Spending Score (1-100)"
    )
  save_chart(p_income_spend, "07_income_vs_spending.png")

  # ---- 3.8 Box plots for outlier overview ----
  df_long <- df %>%
    select(Age, AnnualIncome, SpendingScore) %>%
    pivot_longer(everything(), names_to = "Variable", values_to = "Value")
  p_box <- ggplot(df_long, aes(x = Variable, y = Value, fill = Variable)) +
    geom_boxplot(alpha = 0.8, outlier.color = "red", outlier.shape = 16) +
    scale_fill_brewer(palette = "Set3") +
    labs(
      title = "Outlier Overview (Box Plots)",
      subtitle = "Outliers highlighted in red",
      x = "Feature", y = "Value"
    ) +
    theme(legend.position = "none")
  save_chart(p_box, "08_outlier_boxplots.png", w = 10, h = 6)

  log_message("EDA complete. All charts saved to outputs/charts/.")
  invisible(df)
}

# ---------------------------------------------------------------------
# 4. Direct execution
# ---------------------------------------------------------------------
if (!exists("SKIP_MAIN_EXEC") || isFALSE(SKIP_MAIN_EXEC)) {
  perform_eda(df)
  cat("\nEDA complete.\n")
}
