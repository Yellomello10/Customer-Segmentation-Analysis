# =====================================================================
# Master Pipeline: Customer Segmentation Analysis
# =====================================================================
# Description: Runs the entire end-to-end pipeline:
#              1. Data cleaning
#              2. Exploratory data analysis
#              3. Optimal-K detection & K-Means clustering
#              4. Advanced cluster visualizations
#              5. Business insights report
#              6. R Markdown report (HTML)
#
# Usage:
#   source("run_project.R")
# =====================================================================

# Make sure we're running from the project root
setwd(dirname(sys.frame(1)$ofile %||% "."))

# Helper: NULL-coalesce
`%||%` <- function(x, y) if (is.null(x)) y else x

cat("\n============================================================\n")
cat("  CUSTOMER SEGMENTATION ANALYSIS - END-TO-END PIPELINE\n")
cat("============================================================\n\n")

# Set project root
PROJECT_ROOT <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
cat(sprintf("Project root: %s\n\n", PROJECT_ROOT))

# ---------------------------------------------------------------------
# 0. Ensure required packages are installed
# ---------------------------------------------------------------------
source(file.path(PROJECT_ROOT, "scripts/utils.R"))
ensure_directory(file.path(PROJECT_ROOT, "outputs/charts"))
ensure_directory(file.path(PROJECT_ROOT, "outputs/reports"))
ensure_directory(file.path(PROJECT_ROOT, "outputs/cluster_data"))
load_required_packages()

# ---------------------------------------------------------------------
# 1. Data Cleaning
# ---------------------------------------------------------------------
cat("\n[1/6] DATA CLEANING\n")
cat("------------------------------------------------------------\n")
source(file.path(PROJECT_ROOT, "scripts/data_cleaning.R"))
raw   <- load_customer_data(file.path(PROJECT_ROOT, "data/Mall_Customers.csv"))
clean <- clean_customer_data(raw)
cat("\n[1/6] DONE - Clean data saved to outputs/cluster_data/clean_data.csv\n")

# ---------------------------------------------------------------------
# 2. Exploratory Data Analysis
# ---------------------------------------------------------------------
cat("\n[2/6] EXPLORATORY DATA ANALYSIS\n")
cat("------------------------------------------------------------\n")
source(file.path(PROJECT_ROOT, "scripts/eda.R"))
perform_eda(clean)
cat("\n[2/6] DONE - EDA charts saved to outputs/charts/\n")

# ---------------------------------------------------------------------
# 3. Optimal-K Detection & K-Means Clustering
# ---------------------------------------------------------------------
cat("\n[3/6] CLUSTERING\n")
cat("------------------------------------------------------------\n")
source(file.path(PROJECT_ROOT, "scripts/clustering.R"))
feats <- prepare_features(clean)
opt   <- find_optimal_clusters(feats$scaled)
res   <- perform_clustering(clean, feats$scaled, k = opt$recommended_k)
clustered <- res$data
cat("\n[3/6] DONE - Customer clusters saved to outputs/cluster_data/\n")

# ---------------------------------------------------------------------
# 4. Advanced Visualizations
# ---------------------------------------------------------------------
cat("\n[4/6] VISUALIZATIONS\n")
cat("------------------------------------------------------------\n")
source(file.path(PROJECT_ROOT, "scripts/visualization.R"))
clustered$Cluster <- as.factor(clustered$Cluster)
generate_all_visualizations(clustered)
cat("\n[4/6] DONE - Visualizations saved to outputs/charts/\n")

# ---------------------------------------------------------------------
# 5. Business Insights
# ---------------------------------------------------------------------
cat("\n[5/6] BUSINESS INSIGHTS\n")
cat("------------------------------------------------------------\n")
source(file.path(PROJECT_ROOT, "scripts/business_insights.R"))
segs <- generate_business_insights(clustered)
cat("\n[5/6] DONE - Insights saved to outputs/reports/business_insights.txt\n")

# ---------------------------------------------------------------------
# 6. Render R Markdown report
# ---------------------------------------------------------------------
cat("\n[6/6] R MARKDOWN REPORT\n")
cat("------------------------------------------------------------\n")
rmd_path <- file.path(PROJECT_ROOT, "notebook/customer_segmentation.Rmd")
if (file.exists(rmd_path)) {
  out_dir  <- file.path(PROJECT_ROOT, "outputs/reports")
  ensure_directory(out_dir)
  tryCatch({
    rmarkdown::render(
      input         = rmd_path,
      output_format = "html_document",
      output_file   = "customer_segmentation_report.html",
      output_dir    = out_dir,
      quiet         = TRUE
    )
    cat("\n[6/6] DONE - HTML report saved to outputs/reports/\n")
  }, error = function(e) {
    cat(sprintf("\n[6/6] WARNING - Could not render R Markdown: %s\n", e$message))
  })
} else {
  cat("\n[6/6] SKIPPED - Rmd file not found\n")
}

cat("\n============================================================\n")
cat("  PIPELINE COMPLETE\n")
cat("============================================================\n")
cat("Outputs:\n")
cat("  - Clean data      : outputs/cluster_data/clean_data.csv\n")
cat("  - Clustered data  : outputs/cluster_data/customer_clusters.csv\n")
cat("  - Cluster summary : outputs/cluster_data/cluster_summary.csv\n")
cat("  - Charts          : outputs/charts/\n")
cat("  - Business report : outputs/reports/business_insights.txt\n")
cat("  - HTML report     : outputs/reports/customer_segmentation_report.html\n")
cat("============================================================\n")
