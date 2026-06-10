# =====================================================================
# Utility Functions for Customer Segmentation Analysis
# =====================================================================
# Description: Reusable helper functions used across all scripts.
#              Provides logging, file checks, path management, and
#              common data utilities.
# =====================================================================

# ---------------------------------------------------------------------
# Function: log_message
# Purpose : Print timestamped log messages for pipeline transparency.
# ---------------------------------------------------------------------
log_message <- function(msg, level = "INFO") {
  timestamp <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  cat(sprintf("[%s] [%s] %s\n", timestamp, level, msg))
}

# ---------------------------------------------------------------------
# Function: ensure_directory
# Purpose : Create a directory if it does not already exist.
# ---------------------------------------------------------------------
ensure_directory <- function(dir_path) {
  if (!dir.exists(dir_path)) {
    dir.create(dir_path, recursive = TRUE, showWarnings = FALSE)
    log_message(paste("Created directory:", dir_path))
  }
  invisible(dir_path)
}

# ---------------------------------------------------------------------
# Function: check_file_exists
# Purpose : Verify that a required file exists; stop pipeline if missing.
# ---------------------------------------------------------------------
check_file_exists <- function(file_path) {
  if (!file.exists(file_path)) {
    stop(sprintf("Required file not found: %s", file_path))
  }
  log_message(paste("File verified:", file_path))
  invisible(TRUE)
}

# ---------------------------------------------------------------------
# Function: get_project_root
# Purpose : Return the absolute path to the project root directory.
# ---------------------------------------------------------------------
get_project_root <- function() {
  # If sourcing the script, this_dir points to scripts/
  this_dir <- tryCatch(
    dirname(sys.frame(1)$ofile),
    error = function(e) NULL
  )
  if (is.null(this_dir) || this_dir == "") {
    this_dir <- getwd()
  }
  # Walk up until we find the project root (contains 'data/' and 'scripts/')
  candidate <- normalizePath(this_dir, winslash = "/", mustWork = FALSE)
  for (i in 0:5) {
    if (dir.exists(file.path(candidate, "data")) &&
        dir.exists(file.path(candidate, "scripts"))) {
      return(candidate)
    }
    candidate <- dirname(candidate)
  }
  normalizePath(getwd(), winslash = "/", mustWork = FALSE)
}

# ---------------------------------------------------------------------
# Function: get_path
# Purpose : Resolve a path relative to the project root.
# ---------------------------------------------------------------------
get_path <- function(...) {
  file.path(get_project_root(), ...)
}

# ---------------------------------------------------------------------
# Function: load_required_packages
# Purpose : Install (if missing) and load all required R libraries.
# ---------------------------------------------------------------------
load_required_packages <- function() {
  pkgs <- c(
    "tidyverse", "dplyr", "ggplot2", "cluster", "factoextra",
    "caret", "scales", "gridExtra", "corrplot", "GGally",
    "knitr", "rmarkdown", "tidyr"
  )
  for (pkg in pkgs) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      log_message(paste("Installing missing package:", pkg), "WARN")
      tryCatch(
        install.packages(pkg, repos = "https://cran.r-project.org/"),
        error = function(e) log_message(
          paste("Failed to install", pkg, ":", e$message), "ERROR"
        )
      )
    }
    suppressPackageStartupMessages(library(pkg, character.only = TRUE))
  }
  log_message("All required packages loaded.")
}

# ---------------------------------------------------------------------
# Function: save_plot
# Purpose : Save a ggplot object to a PNG file with consistent styling.
# ---------------------------------------------------------------------
save_plot <- function(plot_obj, filename, width = 10, height = 7, dpi = 300) {
  dir_path <- dirname(filename)
  ensure_directory(dir_path)
  ggsave(
    filename = filename,
    plot = plot_obj,
    width = width,
    height = height,
    dpi = dpi,
    bg = "white"
  )
  log_message(paste("Plot saved:", filename))
  invisible(filename)
}

# ---------------------------------------------------------------------
# Function: write_text
# Purpose : Save a text report to a file.
# ---------------------------------------------------------------------
write_text <- function(text, filename) {
  ensure_directory(dirname(filename))
  writeLines(text, filename)
  log_message(paste("Text report saved:", filename))
  invisible(filename)
}

# ---------------------------------------------------------------------
# Function: print_section_header
# Purpose : Pretty-print a section header in the console.
# ---------------------------------------------------------------------
print_section_header <- function(title) {
  bar <- paste(rep("=", nchar(title) + 4), collapse = "")
  cat("\n", bar, "\n", "  ", title, "\n", bar, "\n", sep = "")
}

# ---------------------------------------------------------------------
# Function: detect_outliers_iqr
# Purpose : Identify outliers in a numeric vector using the IQR method.
# ---------------------------------------------------------------------
detect_outliers_iqr <- function(x) {
  q <- quantile(x, probs = c(0.25, 0.75), na.rm = TRUE)
  iqr <- q[2] - q[1]
  lower <- q[1] - 1.5 * iqr
  upper <- q[2] + 1.5 * iqr
  which(x < lower | x > upper)
}
