# =====================================================================
# Script : business_insights.R
# Purpose: Generate business-friendly segment names, profiles,
#          marketing strategies and a full text report.
# =====================================================================

source("scripts/utils.R")
load_required_packages()

# ---------------------------------------------------------------------
# Setup
# ---------------------------------------------------------------------
ensure_directory(get_path("outputs/reports"))

CLUSTER_PATH  <- get_path("outputs/cluster_data/customer_clusters.csv")
SUMMARY_PATH  <- get_path("outputs/cluster_data/cluster_summary.csv")
REPORT_PATH   <- get_path("outputs/reports/business_insights.txt")

# ---------------------------------------------------------------------
# 1. Naming rules based on Income & Spending percentiles
# ---------------------------------------------------------------------
# We classify each cluster relative to the overall medians:
#   - High/Low income vs. median income
#   - High/Low spending vs. median spending
# These four combinations map to canonical marketing segments.
# ---------------------------------------------------------------------
assign_segment_name <- function(avg_income, avg_spending,
                                income_threshold, spending_threshold) {
  high_income  <- avg_income  >= income_threshold
  high_spend   <- avg_spending >= spending_threshold

  if (high_income && high_spend) {
    return(list(
      name = "High Value Customers",
      description = paste(
        "Customers with high income and high spending — the most",
        "profitable and brand-loyal segment."
      )
    ))
  }
  if (high_income && !high_spend) {
    return(list(
      name = "Premium Cautious Shoppers",
      description = paste(
        "High-income but low-spending — selective buyers.",
        "Strong conversion potential with the right offer."
      )
    ))
  }
  if (!high_income && high_spend) {
    return(list(
      name = "Potential Loyalists",
      description = paste(
        "Lower-income but high-spending — trend-driven, aspirational",
        "shoppers with high lifetime value if nurtured."
      )
    ))
  }
  return(list(
    name = "Budget Customers",
    description = paste(
      "Lower-income and lower-spending — price-sensitive",
      "customers who respond to value offers."
    )
  ))
}

# ---------------------------------------------------------------------
# 2. Build cluster summary with segment names
# ---------------------------------------------------------------------
build_segment_profiles <- function(df) {
  # Overall medians (used as naming thresholds)
  income_thr  <- median(df$AnnualIncome)
  spend_thr   <- median(df$SpendingScore)

  segments <- df %>%
    group_by(Cluster) %>%
    summarise(
      Count = n(),
      AvgAge = round(mean(Age), 1),
      AvgIncome = round(mean(AnnualIncome), 1),
      AvgSpending = round(mean(SpendingScore), 1),
      FemaleShare = round(100 * mean(Gender == "Female"), 1),
      MaleShare   = round(100 * mean(Gender == "Male"), 1),
      .groups = "drop"
    ) %>%
    arrange(Cluster) %>%
    rowwise() %>%
    mutate(
      SegmentName = assign_segment_name(
        AvgIncome, AvgSpending, income_thr, spend_thr
      )$name,
      SegmentDescription = assign_segment_name(
        AvgIncome, AvgSpending, income_thr, spend_thr
      )$description
    ) %>%
    ungroup() %>%
    mutate(Share = round(100 * Count / sum(Count), 1))

  segments
}

# ---------------------------------------------------------------------
# 3. Marketing playbook per segment type
# ---------------------------------------------------------------------
marketing_playbook <- function(segment_name) {
  switch(
    segment_name,
    "High Value Customers" = list(
      profile = paste(
        "Affluent, high-spending customers. Typically 30-50 years old,",
        "balanced gender mix. They already trust the brand and",
        "generate disproportionate revenue per visit."
      ),
      business_value = paste(
        "Highest Customer Lifetime Value (CLV). Small in number but",
        "contributes a major share of revenue. Low price sensitivity."
      ),
      marketing_strategy = paste(
        "Reward with VIP programs, exclusive early access, premium",
        "product lines, personalized concierge service."
      ),
      retention_strategy = paste(
        "Tiered loyalty rewards, dedicated relationship manager,",
        "invitation-only events, priority support."
      ),
      actions = paste(
        "- Launch 'Black Tier' loyalty program\n",
        "- Offer exclusive previews of new collections\n",
        "- Provide free premium shipping and returns\n",
        "- Invite to brand experiences and launches"
      )
    ),
    "Premium Cautious Shoppers" = list(
      profile = paste(
        "High-income customers who spend conservatively. They have",
        "the means but are not yet engaged with the brand."
      ),
      business_value = paste(
        "Unrealized revenue potential. Highly convertible with the",
        "right value proposition."
      ),
      marketing_strategy = paste(
        "Highlight quality, craftsmanship, exclusivity and status.",
        "Use premium branding cues; emphasize ROI of purchase."
      ),
      retention_strategy = paste(
        "Personalized recommendations, lifestyle-focused content,",
        "long-term value framing (e.g., durability, sustainability)."
      ),
      actions = paste(
        "- Targeted lookbook emails with premium positioning\n",
        "- Showcase craftsmanship, heritage, and brand story\n",
        "- Offer 'first purchase' VIP consultation\n",
        "- Run limited-time premium experiences"
      )
    ),
    "Potential Loyalists" = list(
      profile = paste(
        "Lower-income but high-spending, often younger customers",
        "who actively engage with the brand and follow trends."
      ),
      business_value = paste(
        "Strong short-term revenue. Excellent candidates to grow into",
        "high-value customers as their income rises."
      ),
      marketing_strategy = paste(
        "Loyalty incentives, social media engagement, gamified",
        "rewards, referral programs."
      ),
      retention_strategy = paste(
        "Build brand community, recognize milestones, offer",
        "progression tiers toward premium benefits."
      ),
      actions = paste(
        "- Implement points-based rewards program\n",
        "- Run referral contests with high-value prizes\n",
        "- Promote user-generated content and reviews\n",
        "- Offer 'loyalty-to-premium' upgrade pathway"
      )
    ),
    "Budget Customers" = list(
      profile = paste(
        "Lower-income, lower-spending customers. They shop",
        "occasionally and are highly price-sensitive."
      ),
      business_value = paste(
        "Stable volume base. Contribute to traffic and inventory",
        "turnover; potential to up-sell with bundles and offers."
      ),
      marketing_strategy = paste(
        "Discount-led campaigns, value bundles, clearance events,",
        "affordable essentials."
      ),
      retention_strategy = paste(
        "Win-back discounts, low-cost re-engagement emails,",
        "seasonal offers, low minimum-spend loyalty perks."
      ),
      actions = paste(
        "- Promote 'value-of-the-week' deals\n",
        "- Offer budget-friendly bundles\n",
        "- Run clearance and seasonal events\n",
        "- Use SMS/email re-engagement with small incentives"
      )
    ),
    "Average Customers" = list(
      profile = paste(
        "Customers near the median on both income and spending.",
        "Stable, mainstream segment."
      ),
      business_value = paste(
        "Reliable baseline revenue. Can be grown through cross-sell",
        "and personalized recommendations."
      ),
      marketing_strategy = paste(
        "Balanced assortment, regular promotions, seasonal",
        "campaigns, cross-sell offers."
      ),
      retention_strategy = paste(
        "Personalized email, birthday rewards, standard loyalty",
        "program, helpful customer service."
      ),
      actions = paste(
        "- Standard loyalty program enrollment\n",
        "- Seasonal promotion calendar\n",
        "- Cross-sell recommendations on receipts\n",
        "- Customer satisfaction surveys and follow-ups"
      )
    ),
    list(
      profile = "Customers with a mixed profile.",
      business_value = "Stable segment requiring balanced treatment.",
      marketing_strategy = "Standard campaigns and promotions.",
      retention_strategy = "Maintain service quality and communication.",
      actions = "- Continue standard engagement campaigns."
    )
  )
}

# ---------------------------------------------------------------------
# 4. Generate full business insights report
# ---------------------------------------------------------------------
generate_business_insights <- function(df) {
  print_section_header("BUSINESS INSIGHTS ENGINE")

  segments <- build_segment_profiles(df)
  write.csv(segments,
            get_path("outputs/cluster_data/segment_profiles.csv"),
            row.names = FALSE)

  total_customers <- nrow(df)
  avg_income <- mean(df$AnnualIncome)
  avg_spend  <- mean(df$SpendingScore)

  # ---- Build the report ----
  lines <- c()
  add <- function(...) lines <<- c(lines, paste0(...))

  add("============================================================")
  add("   CUSTOMER SEGMENTATION  -  BUSINESS INSIGHTS REPORT")
  add(paste("   Generated:", format(Sys.time(), "%Y-%m-%d %H:%M:%S")))
  add("============================================================")
  add("")
  add("------------------------------------------------------------")
  add("EXECUTIVE SUMMARY")
  add("------------------------------------------------------------")
  add(sprintf(
    "This report presents the results of an unsupervised customer",
    ""))
  add(sprintf(
    "segmentation of %d mall customers using K-Means clustering on",
    total_customers
  ))
  add(sprintf(
    "two key behavioral features: Annual Income and Spending Score."
  ))
  add(sprintf(
    "The analysis produced %d distinct, actionable customer",
    nrow(segments)
  ))
  add("segments suitable for targeted marketing and strategic planning.")
  add("")
  add(sprintf(
    "  - Total customers analyzed : %d", total_customers
  ))
  add(sprintf(
    "  - Average annual income   : $%.1fk", avg_income
  ))
  add(sprintf(
    "  - Average spending score  : %.1f / 100", avg_spend
  ))
  add("")

  add("------------------------------------------------------------")
  add("KEY FINDINGS")
  add("------------------------------------------------------------")
  largest <- segments %>% slice_max(Count, n = 1)
  smallest <- segments %>% slice_min(Count, n = 1)
  add(sprintf(
    "  * Largest segment  : %s (Cluster %s) - %d customers (%.1f%%)",
    largest$SegmentName, largest$Cluster, largest$Count, largest$Share
  ))
  add(sprintf(
    "  * Smallest segment : %s (Cluster %s) - %d customers (%.1f%%)",
    smallest$SegmentName, smallest$Cluster, smallest$Count, smallest$Share
  ))

  hv <- segments %>% filter(SegmentName == "High Value Customers")
  if (nrow(hv) > 0) {
    add(sprintf(
      "  * High-Value customers contribute %.1f%% of the customer base,",
      hv$Share
    ))
    add("    and should be the primary focus of retention investments.")
  }
  add("")

  add("------------------------------------------------------------")
  add("DETAILED SEGMENT PROFILES")
  add("------------------------------------------------------------")
  for (i in seq_len(nrow(segments))) {
    s <- segments[i, ]
    play <- marketing_playbook(s$SegmentName)
    add("")
    add(sprintf(
      "SEGMENT %s : %s", s$Cluster, toupper(s$SegmentName)
    ))
    add("------------------------------------------------------------")
    add(sprintf("  Customers            : %d  (%.1f%% of base)",
                s$Count, s$Share))
    add(sprintf("  Avg Age              : %.1f years", s$AvgAge))
    add(sprintf("  Avg Annual Income    : $%.1fk", s$AvgIncome))
    add(sprintf("  Avg Spending Score   : %.1f / 100", s$AvgSpending))
    add(sprintf("  Gender mix (F / M)   : %.1f%% / %.1f%%",
                s$FemaleShare, s$MaleShare))
    add("")
    add("  Description :")
    add(paste0("    ", s$SegmentDescription))
    add("")
    add("  Customer Profile :")
    add(paste0("    ", play$profile))
    add("")
    add("  Business Value :")
    add(paste0("    ", play$business_value))
    add("")
    add("  Marketing Strategy :")
    add(paste0("    ", play$marketing_strategy))
    add("")
    add("  Retention Strategy :")
    add(paste0("    ", play$retention_strategy))
    add("")
    add("  Recommended Actions :")
    add(paste("    ", gsub("\n", "\n     ", play$actions)))
  }

  add("")
  add("------------------------------------------------------------")
  add("CONCLUSION")
  add("------------------------------------------------------------")
  add(
    "The five-cluster solution provides a robust, business-friendly"
  )
  add(
    "view of the mall's customer base. By tailoring engagement",
    ""
  )
  add(
    "strategies to each segment's profile and value, the business"
  )
  add(
    "can: (1) protect high-value revenue, (2) unlock hidden",
    ""
  )
  add(
    "potential in cautious high-income buyers, (3) nurture",
    ""
  )
  add(
    "trend-driven spenders into long-term loyalists, (4) drive",
    ""
  )
  add(
    "volume from price-sensitive buyers, and (5) maintain the",
    ""
  )
  add(
    "average customer base with consistent service quality."
  )
  add("")
  add(
    "Implementing these segment-specific playbooks is expected to",
    ""
  )
  add(
    "increase marketing ROI, improve customer retention, and",
    ""
  )
  add(
    "support sustainable revenue growth."
  )
  add("")
  add("============================================================")
  add("END OF REPORT")
  add("============================================================")

  write_text(lines, REPORT_PATH)
  cat("\nBusiness insights written to:", REPORT_PATH, "\n")
  invisible(segments)
}

# ---------------------------------------------------------------------
# 5. Main execution
# ---------------------------------------------------------------------
if (!exists("SKIP_MAIN_EXEC") || isFALSE(SKIP_MAIN_EXEC)) {
  df <- read.csv(CLUSTER_PATH, stringsAsFactors = FALSE)
  df$Cluster <- as.factor(df$Cluster)
  df$Gender  <- as.factor(df$Gender)
  segs <- generate_business_insights(df)
  print(segs)
}
