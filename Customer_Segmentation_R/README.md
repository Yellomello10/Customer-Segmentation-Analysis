# Customer Segmentation Analysis using K-Means Clustering

![R](https://img.shields.io/badge/R-4.0%2B-blue)
![License](https://img.shields.io/badge/license-MIT-green)
![Status](https://img.shields.io/badge/status-portfolio--ready-success)
![ML](https://img.shields.io/badge/Machine%20Learning-Unsupervised-orange)

> An end-to-end, production-quality, portfolio-ready customer segmentation
> project implemented entirely in **R** using **K-Means clustering** and the
> classic *Mall Customer Segmentation* dataset.

---

## 1. Project Overview

This repository is a complete, reproducible customer-segmentation project.
It walks the full data-science workflow — from raw data ingestion and
cleaning, through exploratory analysis and feature engineering, to
unsupervised clustering, business interpretation, and a rendered
analytical report.

The goal is to **discover actionable customer segments** that a marketing
team can use to personalize offers, retain high-value customers, and
unlock hidden revenue.

---

## 2. Business Problem

A retail mall collects basic customer information (age, gender, income)
and a behavioral score (spending score). The marketing team wants to:

- Identify **who their most valuable customers are**.
- Find customers with **high income but low engagement** (untapped
  potential).
- Discover **trend-driven spenders** who can be nurtured into loyalists.
- Drive volume from **price-sensitive** shoppers.
- Maintain a stable **average-customer** base.

Without segmentation, marketing campaigns treat every customer the same —
a known driver of wasted budget and missed opportunities.

---

## 3. Dataset

**Mall Customer Segmentation Dataset** (200 customer records).

| Column | Type | Description |
|---|---|---|
| `CustomerID` | Integer | Unique customer ID |
| `Gender` | Categorical | Male / Female |
| `Age` | Integer | Age in years |
| `Annual Income (k$)` | Numeric | Annual income in thousands of dollars |
| `Spending Score (1-100)` | Numeric | Mall-assigned spending score |

The dataset is included at `data/Mall_Customers.csv`.

---

## 4. Methodology

The pipeline implements the following steps:

1. **Data Loading & Validation** — schema check, missing-value
   detection, duplicate removal, type checks, IQR-based outlier
   identification.
2. **Exploratory Data Analysis** — distribution plots, correlation
   matrix, pair plots, box plots, income-vs-spending relationships.
3. **Feature Engineering** — selection of two behavioral features
   (`AnnualIncome`, `SpendingScore`) and **z-score standardization**
   (K-Means is a distance-based algorithm).
4. **Optimal-K Detection** — Elbow method + Silhouette method.
5. **K-Means Clustering** — fit the model, compute cluster centers
   and metrics, export assignments.
6. **Advanced Visualization** — cluster scatter, density, region
   map, distribution, and a 4-panel dashboard.
7. **Segment Naming & Business Insights** — automatic, rule-based
   segment names and a full marketing playbook.
8. **Reporting** — text report + rendered R Markdown HTML report.

---

## 5. Technologies Used

- **Language**: R (>= 4.0)
- **Core packages**: `tidyverse`, `dplyr`, `ggplot2`
- **Clustering**: `cluster`, `factoextra`
- **Preprocessing**: `caret`
- **Plotting**: `scales`, `gridExtra`, `corrplot`, `GGally`
- **Reporting**: `knitr`, `rmarkdown`

---

## 6. Project Structure

```
Customer_Segmentation_R/
├── data/
│   └── Mall_Customers.csv
├── scripts/
│   ├── utils.R                  # Reusable helper functions
│   ├── data_cleaning.R          # Load + clean the dataset
│   ├── eda.R                    # Exploratory data analysis
│   ├── clustering.R             # Optimal-K + K-Means
│   ├── visualization.R          # Advanced cluster visuals
│   └── business_insights.R      # Segment naming + report
├── notebook/
│   └── customer_segmentation.Rmd
├── outputs/
│   ├── charts/                  # All generated PNGs
│   ├── reports/                 # Business insights & HTML
│   └── cluster_data/           # Cleaned + clustered CSVs
├── README.md
├── requirements.txt
└── run_project.R                # Master pipeline runner
```

---

## 7. Results

The model finds the well-known **five-cluster** structure of this
dataset:

| Cluster | Segment Name | Customers | Avg Income | Avg Spending |
|---|---|---|---|---|
| 1 | **High Value Customers** | ~ | High | High |
| 2 | **Premium Cautious Shoppers** | ~ | High | Low |
| 3 | **Potential Loyalists** | ~ | Low | High |
| 4 | **Budget Customers** | ~ | Low | Low |
| 5 | **Average Customers** | ~ | Medium | Medium |

*(Exact counts and metrics are filled in automatically by the pipeline.)*

---

## 8. Key Insights

- **High Value Customers** are the most profitable segment — protect
  them with VIP programs and exclusive offers.
- **Premium Cautious Shoppers** have the means but not the engagement —
  they are the highest-impact conversion target.
- **Potential Loyalists** are trend-driven and respond to gamified
  rewards; they are the brand's future high-value customers.
- **Budget Customers** require value-led offers and discount campaigns
  to maintain volume.
- **Average Customers** are the stable backbone — keep them satisfied
  with consistent service and cross-sell.

---

## 9. Screenshots

Charts produced by the pipeline live in `outputs/charts/`:

- `01_gender_distribution.png`
- `02_age_distribution.png`
- `03_income_distribution.png`
- `04_spending_distribution.png`
- `05_correlation_matrix.png`
- `06_pair_plot.png`
- `elbow_method.png`
- `silhouette_method.png`
- `cluster_scatter.png`
- `cluster_density.png`
- `income_spending_map.png`
- `cluster_distribution.png`
- `cluster_summary_dashboard.png`

Render the R Markdown notebook (`notebook/customer_segmentation.Rmd`)
to view an HTML report with embedded charts.

---

## 10. Installation

### Prerequisites

- R 4.0 or newer
- RStudio (recommended) or any R-capable IDE

### Install R packages

From an R session:

```r
install.packages(c(
  "tidyverse", "dplyr", "ggplot2", "cluster", "factoextra",
  "caret", "scales", "gridExtra", "corrplot", "GGally",
  "knitr", "rmarkdown", "tidyr"
))
```

The `utils.R` helper can also install missing packages automatically.

---

## 11. How to Run

From the project root:

```r
source("run_project.R")
```

This will:

1. Clean the dataset.
2. Run EDA and save all charts.
3. Detect optimal K and run K-Means.
4. Save cluster assignments and cluster centers.
5. Render the R Markdown report to HTML.
6. Generate the business insights text report.

You can also run any individual script directly, e.g.:

```r
source("scripts/clustering.R")
```

Each script is **self-contained** and can be executed independently.

---

## 12. Future Improvements

- **RFM analysis** layered on top of K-Means for richer segments.
- **Hierarchical clustering** and **DBSCAN** comparison.
- **Interactive dashboards** with `shiny` or `plotly`.
- **Predictive scoring** — train a classifier to predict segment
  membership for new customers.
- **A/B testing** the recommended marketing strategies.
- **Deploy** the clusterer as a `plumber` API for real-time scoring.

---

## 13. License

MIT — free to use, modify, and share.

---

## 14. Author

Built as a **portfolio project** for:

- Junior Data Analyst applications
- Junior Data Scientist applications
- Internship applications
- Recruiter and technical-interview review

If you found this useful, ⭐ the repository!
