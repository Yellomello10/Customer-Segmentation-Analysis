# =====================================================================
# Script : data_cleaning.R
# Purpose: Load, validate, and clean the Mall Customers dataset.
# =====================================================================

# Source the utility functions
source("scripts/utils.R")

# ---------------------------------------------------------------------
# 1. Setup paths and packages
# ---------------------------------------------------------------------
ensure_directory(get_path("outputs/cluster_data"))
ensure_directory(get_path("outputs/charts"))
ensure_directory(get_path("outputs/reports"))
load_required_packages()

DATA_PATH <- get_path("data/Mall_Customers.csv")
OUTPUT_PATH <- get_path("outputs/cluster_data/clean_data.csv")

# ---------------------------------------------------------------------
# 2. Load customer data
# ---------------------------------------------------------------------
load_customer_data <- function(file_path = DATA_PATH) {
  print_section_header("LOADING CUSTOMER DATA")

  # Verify file exists
  check_file_exists(file_path)

  # Read the CSV
  df <- read.csv(file_path, stringsAsFactors = FALSE)
  log_message(paste("Loaded", nrow(df), "rows and", ncol(df), "columns."))

  # Validate expected schema
  expected_cols <- c("CustomerID", "Gender", "Age",
                     "Annual.Income..k..", "Spending.Score..1.100.")
  missing_cols <- setdiff(expected_cols, colnames(df))
  if (length(missing_cols) > 0) {
    stop(sprintf(
      "Missing expected columns: %s. Found: %s",
      paste(missing_cols, collapse = ", "),
      paste(colnames(df), collapse = ", ")
    ))
  }

  # Print dimensions
  cat("Dimensions:", dim(df), "\n")

  # Print column types
  cat("\nColumn types:\n")
  print(sapply(df, class))

  # Print summary statistics
  cat("\nSummary statistics:\n")
  print(summary(df))

  return(df)
}

# ---------------------------------------------------------------------
# 3. Clean customer data
# ---------------------------------------------------------------------
clean_customer_data <- function(df) {
  print_section_header("CLEANING CUSTOMER DATA")
  original_rows <- nrow(df)

  # Rename columns to a clean, R-friendly form
  colnames(df) <- c(
    "CustomerID", "Gender", "Age",
    "AnnualIncome", "SpendingScore"
  )

  # Convert Gender to factor
  df$Gender <- as.factor(df$Gender)

  # --- Missing value detection ---
  missing_counts <- colSums(is.na(df))
  cat("\nMissing values per column:\n")
  print(missing_counts)
  total_missing <- sum(missing_counts)
  if (total_missing > 0) {
    log_message(
      paste("Found", total_missing, "missing values. Removing affected rows."),
      "WARN"
    )
    df <- na.omit(df)
  } else {
    log_message("No missing values detected.")
  }

  # --- Duplicate detection and removal ---
  n_duplicates <- sum(duplicated(df))
  if (n_duplicates > 0) {
    log_message(
      paste("Removing", n_duplicates, "duplicate rows."), "WARN"
    )
    df <- df[!duplicated(df), ]
  } else {
    log_message("No duplicate rows detected.")
  }

  # --- Data type validation ---
  if (!is.numeric(df$Age)) stop("Age column must be numeric.")
  if (!is.numeric(df$AnnualIncome)) stop("AnnualIncome must be numeric.")
  if (!is.numeric(df$SpendingScore)) stop("SpendingScore must be numeric.")
  if (!is.factor(df$Gender)) stop("Gender must be a factor.")

  # --- Range validation ---
  if (any(df$Age < 0 | df$Age > 120)) {
    log_message("Invalid Age values found. Removing.", "WARN")
    df <- df[df$Age >= 0 & df$Age <= 120, ]
  }
  if (any(df$SpendingScore < 1 | df$SpendingScore > 100)) {
    log_message("Out-of-range SpendingScore values. Removing.", "WARN")
    df <- df[df$SpendingScore >= 1 & df$SpendingScore <= 100, ]
  }

  # --- Outlier identification (IQR method) ---
  cat("\nOutlier analysis (IQR method):\n")
  for (col in c("Age", "AnnualIncome", "SpendingScore")) {
    outlier_idx <- detect_outliers_iqr(df[[col]])
    cat(sprintf(
      "  %-12s -> %d outliers (%.2f%%)\n",
      col, length(outlier_idx),
      100 * length(outlier_idx) / nrow(df)
    ))
  }
  # We retain outliers for analysis; flag them in a new column
  df$IsOutlier <- apply(
    df[, c("Age", "AnnualIncome", "SpendingScore")], 1,
    function(row) any(row %in% unlist(lapply(
      df[, c("Age", "AnnualIncome", "SpendingScore")],
      function(x) x[detect_outliers_iqr(x)]
    )))
  )
  # Simpler safer approach: tag rows that are outliers in any single column
  df$IsOutlier <- FALSE
  for (col in c("Age", "AnnualIncome", "SpendingScore")) {
    idx <- detect_outliers_iqr(df[[col]])
    df$IsOutlier[idx] <- TRUE
  }

  cat(sprintf(
    "\nRows removed during cleaning: %d\n", original_rows - nrow(df)
  ))
  cat(sprintf("Final clean dataset: %d rows\n", nrow(df)))

  # --- Export clean dataset ---
  write.csv(df, OUTPUT_PATH, row.names = FALSE)
  log_message(paste("Clean dataset exported to:", OUTPUT_PATH))

  return(df)
}

# ---------------------------------------------------------------------
# 4. Main execution when run directly
# ---------------------------------------------------------------------
if (!exists("SKIP_MAIN_EXEC") || isFALSE(SKIP_MAIN_EXEC)) {
  raw_data <- load_customer_data()
  clean_data <- clean_customer_data(raw_data)
  cat("\nData cleaning complete.\n")
}
