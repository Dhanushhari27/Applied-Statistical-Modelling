# Effect sizes

# ANOVA: Eta-squared
if (requireNamespace("effectsize", quietly = TRUE)) {
  library(effectsize)
  cat("\nEta-squared (from effectsize package):\n")
  print(eta_squared(anova_region, partial = FALSE))
} else {
  # Manual eta-squared calculation
  cat("\nEta-squared (manual):\n")
  anova_summary <- summary(anova_region)[[1]]
  ss_between <- anova_summary["region", "Sum Sq"]
  ss_total   <- sum(anova_summary[, "Sum Sq"])
  eta_sq <- ss_between / ss_total
  print(eta_sq)
}

# Chi-square: Cramer's V
if (requireNamespace("rcompanion", quietly = TRUE)) {
  library(rcompanion)
  cat("\nCramer's V (from rcompanion package):\n")
  print(cramerV(tbl))
} else {
  # Manual Cramer's V calculation
  cat("\nCramer's V (manual):\n")
  chisq <- suppressWarnings(chisq.test(tbl))
  n <- sum(tbl)
  cramers_v <- sqrt(chisq$statistic / (n * (min(dim(tbl)) - 1)))
  print(cramers_v)
}
