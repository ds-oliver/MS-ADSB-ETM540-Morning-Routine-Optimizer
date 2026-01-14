# Filename: scripts/estimation_v2.R
# Purpose:
#   Lower-variance re-fit using coarse bins:
#     Meditation: [1-10], [11-30]
#     Exercise:   [1-30], [31-60], [61-90], [91-120]
#   Then expand bin-level per-minute effects back to 10-min blocks (solver-ready),
#   enforce diminishing returns, and save the same RDS structure the solver expects.

suppressPackageStartupMessages({
  library(dplyr); library(readr)
  library(ggplot2); library(gridExtra); library(tidyr)
  library(kableExtra); library(viridis)
})

options(digits = 6)

# Visualization flag & helper
generate_plots <- TRUE
save_plot <- function(p, filename, width = 8, height = 6) {
  if (!generate_plots) return(invisible(NULL))
  dir.create("output/figures", showWarnings = FALSE, recursive = TRUE)
  ggsave(filename, plot = p, width = width, height = height, dpi = 300)
  cat(sprintf("Saved: %s\n", filename))
}

stamp <- function() format(Sys.time(), "%Y-%m-%d %H:%M:%S")
hdr  <- function(t) cat(sprintf("\n=== %s - %s ===\n", t, stamp()))
kv   <- function(k,v) cat(sprintf("%-28s %s\n", paste0(k, ":"), v))

require_or_stop <- function(df, cols){
  miss <- setdiff(cols, names(df))
  if (length(miss)) stop("Missing required columns: ", paste(miss, collapse = ", "))
}

label_blocks <- function(n, step = 10) {
  s <- seq(1, by = step, length.out = n); e <- s + step - 1
  paste0("[", s, "-", e, "]")
}

mono_decreasing <- function(v, tiny_neg = 0.02){
  if (!length(v)) return(v)
  out <- v
  for (i in 2:length(out)) out[i] <- min(out[i], out[i-1])
  out[out < 0 & abs(out) < tiny_neg] <- 0
  out
}

# ---------- 1) load ----------
in_path  <- "output/clean_features_standardized.csv"
out_path <- "output/estimated_values_for_optimization.rds"

hdr("Load data")
df <- readr::read_csv(in_path, show_col_types = FALSE)
kv("Rows", nrow(df)); kv("Cols", ncol(df))
require_or_stop(df, c("productivity_score","sleep_hours","journaling_flag",
                      "meditation_mins","exercise_mins","breakfast_type"))

# Check if mood is available for collinearity analysis
has_mood <- "mood" %in% names(df)
if (has_mood) {
  df$mood <- factor(df$mood, levels = c("Neutral", "Happy", "Sad"))
}

# ---------- 2) Input data distributions ----------
if (generate_plots) {
  hdr("Input data distributions")
  
  # A. Key continuous variables
  dist_df <- df %>%
    select(sleep_hours, meditation_mins, exercise_mins, productivity_score) %>%
    pivot_longer(cols = everything(), names_to = "variable", values_to = "value")
  
  p_dist <- ggplot(dist_df, aes(x = value)) +
    geom_histogram(bins = 30, fill = "steelblue", alpha = 0.7, color = "black") +
    facet_wrap(~variable, scales = "free", ncol = 2) +
    labs(
      title = "Distribution of Key Input Variables",
      subtitle = sprintf("N = %d observations", nrow(df)),
      x = "Value",
      y = "Count"
    ) +
    theme_minimal(base_size = 12)
  
  save_plot(p_dist, "output/figures/estimation_input_distributions.png", width = 10, height = 8)
  
  # B. Window minutes distribution (if available)
  if ("window_minutes" %in% names(df)) {
    p_window <- ggplot(df, aes(x = window_minutes)) +
      geom_histogram(bins = 30, fill = "darkgreen", alpha = 0.7, color = "black") +
      geom_vline(aes(xintercept = median(window_minutes, na.rm = TRUE)), 
                 linetype = "dashed", color = "red", size = 1) +
      geom_vline(aes(xintercept = mean(window_minutes, na.rm = TRUE)), 
                 linetype = "dotted", color = "blue", size = 1) +
      labs(
        title = "Distribution of Morning Time Window",
        subtitle = sprintf("Median = %.0f min (red), Mean = %.0f min (blue)", 
                          median(df$window_minutes, na.rm = TRUE),
                          mean(df$window_minutes, na.rm = TRUE)),
        x = "Available Minutes (Wake to Work)",
        y = "Count"
      ) +
      theme_minimal(base_size = 12)
    
    save_plot(p_window, "output/figures/estimation_window_distribution.png", width = 10, height = 6)
  }
  
  # C. Breakfast type distribution
  p_breakfast <- ggplot(df, aes(x = breakfast_type)) +
    geom_bar(fill = "coral", alpha = 0.7, color = "black") +
    geom_text(stat = "count", aes(label = after_stat(count)), vjust = -0.5, size = 4) +
    labs(
      title = "Distribution of Breakfast Types",
      x = "Breakfast Type",
      y = "Count"
    ) +
    theme_minimal(base_size = 12) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  
  save_plot(p_breakfast, "output/figures/estimation_breakfast_distribution.png", width = 8, height = 6)
  
  # D. Bivariate: Sleep vs Productivity
  p_sleep_prod <- ggplot(df, aes(x = sleep_hours, y = productivity_score)) +
    geom_point(alpha = 0.4, color = "steelblue") +
    geom_smooth(method = "loess", se = TRUE, color = "red") +
    labs(
      title = "Sleep Hours vs Productivity Score",
      subtitle = "Smooth line shows LOESS trend",
      x = "Sleep Hours",
      y = "Productivity Score"
    ) +
    theme_minimal(base_size = 12)
  
  save_plot(p_sleep_prod, "output/figures/estimation_sleep_vs_productivity.png", width = 8, height = 6)
  
  kv("Input distributions", "4 plots generated")
}

# ---------- 2) coarse-bin features ----------
hdr("Feature engineering (coarse bins)")

# Meditation bins: [1-10], [11-30]
med_b1 <- pmin(df$meditation_mins, 10)                         # 0..10
med_b2 <- pmax(0, pmin(df$meditation_mins, 30) - 10)           # 0..20

# Exercise bins: [1-30], [31-60], [61-90], [91-120]
ex_b1 <- pmin(df$exercise_mins, 30)                            # 0..30
ex_b2 <- pmax(0, pmin(df$exercise_mins, 60) - 30)              # 0..30
ex_b3 <- pmax(0, pmin(df$exercise_mins, 90) - 60)              # 0..30
ex_b4 <- pmax(0, pmin(df$exercise_mins, 120) - 90)             # 0..30

# Breakfast
df$breakfast_type <- factor(df$breakfast_type)
if ("Skipped" %in% levels(df$breakfast_type))
  df$breakfast_type <- stats::relevel(df$breakfast_type, ref = "Skipped")
X_bfast <- model.matrix(~ breakfast_type, data = df)[, -1, drop = FALSE]

mod_df <- tibble(
  productivity    = df$productivity_score,
  sleep_hours     = df$sleep_hours,
  journaling_flag = df$journaling_flag,
  med_b1 = med_b1, med_b2 = med_b2,
  ex_b1 = ex_b1, ex_b2 = ex_b2, ex_b3 = ex_b3, ex_b4 = ex_b4
) %>% cbind(X_bfast) %>% as.data.frame()

# ---------- 3) Descriptive statistics ----------
hdr("Descriptive statistics: modeling dataset")

# A. Missing value counts
missing_counts <- colSums(is.na(mod_df))
if (any(missing_counts > 0)) {
  cat("\nMissing values per variable:\n")
  print(missing_counts[missing_counts > 0])
} else {
  cat("No missing values in modeling dataset.\n")
}

# B. Summary statistics for all variables in mod_df
summary_stats <- data.frame(
  Variable = names(mod_df),
  N = sapply(mod_df, function(x) sum(!is.na(x))),
  Mean = sapply(mod_df, function(x) mean(x, na.rm = TRUE)),
  SD = sapply(mod_df, function(x) sd(x, na.rm = TRUE)),
  Min = sapply(mod_df, function(x) min(x, na.rm = TRUE)),
  Median = sapply(mod_df, function(x) median(x, na.rm = TRUE)),
  Max = sapply(mod_df, function(x) max(x, na.rm = TRUE))
)
rownames(summary_stats) <- NULL

cat("\nSummary statistics (modeling dataset):\n")
print(summary_stats, digits = 3, row.names = FALSE)

# Save to CSV
if (generate_plots) {
  dir.create("output/figures", showWarnings = FALSE, recursive = TRUE)
  write.csv(summary_stats, "output/figures/estimation_summary_stats.csv", row.names = FALSE)
  cat("Saved: output/figures/estimation_summary_stats.csv\n")
}

# C. Value counts for discrete/categorical variables
hdr("Value counts: raw input variables")

cat("\nBreakfast type distribution:\n")
bf_counts <- table(df$breakfast_type)
bf_props <- prop.table(bf_counts) * 100
bf_table <- data.frame(
  Breakfast = names(bf_counts),
  Count = as.numeric(bf_counts),
  Percent = sprintf("%.1f%%", bf_props)
)
print(bf_table, row.names = FALSE)

cat("\nJournaling flag distribution:\n")
j_counts <- table(df$journaling_flag)
j_props <- prop.table(j_counts) * 100
j_table <- data.frame(
  Journaled = names(j_counts),
  Count = as.numeric(j_counts),
  Percent = sprintf("%.1f%%", j_props)
)
print(j_table, row.names = FALSE)

# Window minutes distribution (if available)
if ("window_minutes" %in% names(df)) {
  cat("\nWindow minutes (wake -> work):\n")
  cat(sprintf("  Mean:   %.1f min\n", mean(df$window_minutes, na.rm = TRUE)))
  cat(sprintf("  Median: %.1f min\n", median(df$window_minutes, na.rm = TRUE)))
  cat(sprintf("  SD:     %.1f min\n", sd(df$window_minutes, na.rm = TRUE)))
  cat(sprintf("  Range:  %.0f - %.0f min\n", 
              min(df$window_minutes, na.rm = TRUE), 
              max(df$window_minutes, na.rm = TRUE)))
  
  # Quartiles
  q <- quantile(df$window_minutes, probs = c(0.25, 0.5, 0.75), na.rm = TRUE)
  cat(sprintf("  Q1/Q2/Q3: %.0f / %.0f / %.0f min\n", q[1], q[2], q[3]))
}

# Activity minutes distributions
cat("\nMeditation minutes:\n")
cat(sprintf("  Mean:   %.1f min\n", mean(df$meditation_mins, na.rm = TRUE)))
cat(sprintf("  Median: %.1f min\n", median(df$meditation_mins, na.rm = TRUE)))
cat(sprintf("  SD:     %.1f min\n", sd(df$meditation_mins, na.rm = TRUE)))
cat(sprintf("  Range:  %.0f - %.0f min\n", 
            min(df$meditation_mins, na.rm = TRUE), 
            max(df$meditation_mins, na.rm = TRUE)))
cat(sprintf("  %% Zero: %.1f%%\n", 100 * mean(df$meditation_mins == 0, na.rm = TRUE)))

cat("\nExercise minutes:\n")
cat(sprintf("  Mean:   %.1f min\n", mean(df$exercise_mins, na.rm = TRUE)))
cat(sprintf("  Median: %.1f min\n", median(df$exercise_mins, na.rm = TRUE)))
cat(sprintf("  SD:     %.1f min\n", sd(df$exercise_mins, na.rm = TRUE)))
cat(sprintf("  Range:  %.0f - %.0f min\n", 
            min(df$exercise_mins, na.rm = TRUE), 
            max(df$exercise_mins, na.rm = TRUE)))
cat(sprintf("  %% Zero: %.1f%%\n", 100 * mean(df$exercise_mins == 0, na.rm = TRUE)))

cat("\nSleep hours:\n")
cat(sprintf("  Mean:   %.2f hrs\n", mean(df$sleep_hours, na.rm = TRUE)))
cat(sprintf("  Median: %.2f hrs\n", median(df$sleep_hours, na.rm = TRUE)))
cat(sprintf("  SD:     %.2f hrs\n", sd(df$sleep_hours, na.rm = TRUE)))
cat(sprintf("  Range:  %.1f - %.1f hrs\n", 
            min(df$sleep_hours, na.rm = TRUE), 
            max(df$sleep_hours, na.rm = TRUE)))

cat("\nProductivity score:\n")
cat(sprintf("  Mean:   %.2f\n", mean(df$productivity_score, na.rm = TRUE)))
cat(sprintf("  Median: %.2f\n", median(df$productivity_score, na.rm = TRUE)))
cat(sprintf("  SD:     %.2f\n", sd(df$productivity_score, na.rm = TRUE)))
cat(sprintf("  Range:  %.1f - %.1f\n", 
            min(df$productivity_score, na.rm = TRUE), 
            max(df$productivity_score, na.rm = TRUE)))

# D. Productivity-Mood Collinearity Check
if (has_mood) {
  hdr("Productivity-Mood Collinearity Analysis")
  
  # Summary stats by mood
  prod_by_mood <- df %>%
    group_by(mood) %>%
    summarise(
      N = n(),
      Mean = mean(productivity_score, na.rm = TRUE),
      SD = sd(productivity_score, na.rm = TRUE),
      Median = median(productivity_score, na.rm = TRUE),
      Min = min(productivity_score, na.rm = TRUE),
      Max = max(productivity_score, na.rm = TRUE),
      .groups = "drop"
    )
  
  cat("\nProductivity score by mood category:\n")
  print(prod_by_mood, digits = 3)
  
  # ANOVA test
  anova_result <- aov(productivity_score ~ mood, data = df)
  anova_summary <- summary(anova_result)
  f_stat <- anova_summary[[1]]$`F value`[1]
  p_value <- anova_summary[[1]]$`Pr(>F)`[1]
  
  cat("\nANOVA: productivity ~ mood\n")
  cat(sprintf("  F-statistic: %.2f\n", f_stat))
  cat(sprintf("  p-value: %s\n", if (p_value < 0.001) "<0.001" else sprintf("%.4f", p_value)))
  cat(sprintf("  Interpretation: %s\n", 
              if (p_value < 0.001) "Highly significant - mood strongly associated with productivity"
              else if (p_value < 0.05) "Significant - mood associated with productivity"
              else "Not significant - mood not strongly associated with productivity"))
  
  # Effect size (eta-squared)
  ss_between <- anova_summary[[1]]$`Sum Sq`[1]
  ss_total <- sum(anova_summary[[1]]$`Sum Sq`)
  eta_sq <- ss_between / ss_total
  cat(sprintf("  Eta-squared (effect size): %.3f (%.1f%% variance explained)\n", eta_sq, 100*eta_sq))
  
  # Cross-tabulation: productivity terciles x mood
  df$prod_tercile <- cut(df$productivity_score, 
                          breaks = quantile(df$productivity_score, probs = c(0, 1/3, 2/3, 1)),
                          labels = c("Low", "Medium", "High"),
                          include.lowest = TRUE)
  
  cat("\nCross-tab: Productivity terciles x Mood (row %)\n")
  ct <- table(df$prod_tercile, df$mood)
  ct_pct <- prop.table(ct, margin = 1) * 100
  print(round(ct_pct, 1))
  
  # Interpretation guide
  cat("\nInterpretation:\n")
  cat("  - If eta-sq < 0.10: Weak relationship -> mood and productivity are distinct constructs\n")
  cat("  - If eta-sq 0.10-0.30: Moderate relationship -> some overlap but guardrail adds value\n")
  cat("  - If eta-sq > 0.30: Strong relationship -> mood and productivity may be measuring similar things\n")
  
  if (eta_sq < 0.10) {
    cat("\n[OK] Mood and productivity appear to be DISTINCT constructs.\n")
    cat("  Using mood as a guardrail (separate from objective) is justified.\n")
  } else if (eta_sq < 0.30) {
    cat("\n[NOTE] Moderate overlap between mood and productivity.\n")
    cat("  Mood guardrail still adds value but constructs are related.\n")
  } else {
    cat("\n[NOTE] Strong overlap - mood and productivity may be measuring the same thing.\n")
    cat("  Consider whether mood guardrail adds value beyond productivity optimization.\n")
  }
  
  # Visualization: boxplot
  p_prod_mood <- ggplot(df, aes(x = mood, y = productivity_score, fill = mood)) +
    geom_boxplot(alpha = 0.7) +
    geom_jitter(alpha = 0.2, width = 0.2) +
    scale_fill_manual(values = c("Neutral" = "#95A5A6", "Happy" = "#2ECC71", "Sad" = "#E74C3C")) +
    stat_summary(fun = mean, geom = "point", shape = 23, size = 4, fill = "white", color = "black") +
    labs(
      title = "Productivity Score by Mood Category",
      subtitle = sprintf("ANOVA F(2,897)=%.2f, p%s, eta-sq=%.3f", 
                        f_stat, 
                        if (p_value < 0.001) "<0.001" else sprintf("=%.3f", p_value),
                        eta_sq),
      x = "Mood",
      y = "Productivity Score (1-10)",
      caption = "White diamonds = group means"
    ) +
    theme_minimal(base_size = 12) +
    theme(legend.position = "none")
  
  save_plot(p_prod_mood, "output/figures/estimation_productivity_by_mood.png", width = 8, height = 6)
  
  # Save summary table
  write.csv(prod_by_mood, "output/figures/estimation_productivity_mood_summary.csv", row.names = FALSE)
  cat("Saved: output/figures/estimation_productivity_mood_summary.csv\n")
  
  kv("Productivity-Mood analysis", "Complete")
}

# E. Correlation matrix of key predictors
hdr("Correlation matrix: key predictors")
cor_vars <- c("productivity", "sleep_hours", "journaling_flag", 
              "med_b1", "med_b2", "ex_b1", "ex_b2", "ex_b3", "ex_b4")
cor_subset <- mod_df[, cor_vars]
cor_matrix <- cor(cor_subset, use = "pairwise.complete.obs")

cat("\nCorrelation matrix (rounded to 2 decimals):\n")
print(round(cor_matrix, 2))

# Save correlation matrix
if (generate_plots) {
  write.csv(round(cor_matrix, 3), "output/figures/estimation_correlation_matrix.csv")
  cat("Saved: output/figures/estimation_correlation_matrix.csv\n")
}

# E. Sample of modeling dataset (first and last rows)
hdr("Sample rows: modeling dataset")
cat("\nFirst 5 rows:\n")
print(head(mod_df, 5))
cat("\nLast 5 rows:\n")
print(tail(mod_df, 5))

# Save sample
if (generate_plots) {
  write.csv(head(mod_df, 20), "output/figures/estimation_sample_data.csv", row.names = FALSE)
  cat("Saved: output/figures/estimation_sample_data.csv (first 20 rows)\n")
}

# ---------- 4) fit ----------
hdr("Fit OLS: productivity ~ coarse bins")
fit <- lm(productivity ~ ., data = mod_df)
s  <- summary(fit)
rmse <- sqrt(mean(s$residuals^2))
kv("R-squared (adj.)", sprintf("%.3f (%.3f)", s$r.squared, s$adj.r.squared))
kv("RMSE", sprintf("%.3f", rmse))
kv("N, p", sprintf("%d, %d", nrow(mod_df), length(coef(fit)) - 1))

coefs <- coef(fit)

# Safe extract (default 0 if missing)
g <- function(nm){ v <- suppressWarnings(unname(coefs[nm])); if (length(v)==0 || is.na(v)) 0 else v }

# Per-minute betas (features are minutes-in-bin)
med_beta <- c(g("med_b1"), g("med_b2"))
ex_beta  <- c(g("ex_b1"), g("ex_b2"), g("ex_b3"), g("ex_b4"))

# Enforce diminishing returns across bins
med_beta <- mono_decreasing(med_beta)
ex_beta  <- mono_decreasing(ex_beta)

# ---------- 4) expand to 10-min block per-minute vectors ----------
# Meditation: 2 bins ([1-10], [11-30]) -> 3 blocks ([1-10], [11-20], [21-30])
med_block_pm <- numeric(3)
med_block_pm[1]   <- med_beta[1]   # [1-10] from bin 1
med_block_pm[2]   <- med_beta[2]   # [11-20] from bin 2
med_block_pm[3]   <- med_beta[2]   # [21-30] from bin 2

# Exercise blocks (12): 4 bins x 3 blocks each
ex_block_pm <- numeric(12)
ex_block_pm[1:3]   <- ex_beta[1]   # [1-30]
ex_block_pm[4:6]   <- ex_beta[2]   # [31-60]
ex_block_pm[7:9]   <- ex_beta[3]   # [61-90]
ex_block_pm[10:12] <- ex_beta[4]   # [91-120]

# Final smoothing across 10-min blocks
med_block_pm <- mono_decreasing(med_block_pm)
ex_block_pm  <- mono_decreasing(ex_block_pm)

# Other coefs
coef_jour  <- g("journaling_flag")
intercept  <- g("(Intercept)")
beta_sleep <- g("sleep_hours")
bf_raw <- coefs[grep("breakfast_type", names(coefs), value = TRUE)]
# Strip backticks from names
names(bf_raw) <- gsub("`", "", names(bf_raw))
if (length(bf_raw) == 0) bf_raw <- c()

# Debug print breakfast coefficients
cat("\nBreakfast coefficients extracted:\n")
print(bf_raw)

# Debug print
cat("\nMeditation per-minute by 10-min blocks:\n")
names(med_block_pm) <- label_blocks(length(med_block_pm))
print(round(med_block_pm, 4))
cat("\nExercise per-minute by 10-min blocks:\n")
names(ex_block_pm) <- label_blocks(length(ex_block_pm))
print(round(ex_block_pm, 4))

# ---------- 5) save ----------
out <- list(
  med_block_values = unname(med_block_pm),
  ex_block_values  = unname(ex_block_pm),
  journaling_value = coef_jour,
  breakfast_values = c(`baseline` = 0, bf_raw),
  intercept        = intercept,
  beta_sleep       = beta_sleep
)

stopifnot(!any(is.na(out$med_block_values)),
          !any(is.na(out$ex_block_values)))

saveRDS(out, out_path)
hdr("Saved")
kv("Path", out_path)
kv("Vectors (med/ex)", sprintf("%d / %d", length(out$med_block_values), length(out$ex_block_values)))
kv("Breakfast effects", length(out$breakfast_values))
cat("Ready for solver: objective = sum(block_gains*choices) + journaling + breakfast.\n")
cat("Note: solver multiplies per-minute gains by 10 to get per-block value.\n")

# ============================================
# VISUALIZATIONS
# ============================================
if (generate_plots) {
  hdr("Generate visualizations")
  
  # --- A. Diminishing returns curves ---
  med_block_df <- data.frame(
    block = seq_along(med_block_pm),
    per_min_gain = med_block_pm,
    activity = "Meditation"
  )
  ex_block_df <- data.frame(
    block = seq_along(ex_block_pm),
    per_min_gain = ex_block_pm,
    activity = "Exercise"
  )
  dr_df <- rbind(med_block_df, ex_block_df)
  
  p_dr <- ggplot(dr_df, aes(x = block, y = per_min_gain, color = activity)) +
    geom_line(size = 1.2) +
    geom_point(size = 3) +
    scale_color_viridis_d(begin = 0.2, end = 0.8) +
    labs(
      title = "Diminishing Returns: Per-Minute Gains by 10-Min Block",
      subtitle = "Monotone non-increasing pattern enforced across blocks",
      x = "10-Minute Block",
      y = "Per-Minute Productivity Gain",
      color = "Activity"
    ) +
    theme_minimal(base_size = 12) +
    theme(legend.position = "top")
  
  save_plot(p_dr, "output/figures/estimation_diminishing_returns.png", width = 10, height = 6)
  
  # --- B. Data coverage histogram ---
  coverage_df <- df %>%
    select(meditation_mins, exercise_mins) %>%
    pivot_longer(cols = everything(), names_to = "activity", values_to = "minutes")
  
  # Compute sample sizes per bin
  med_bins <- c(
    paste0("[1-10]: n=", sum(df$meditation_mins >= 1 & df$meditation_mins <= 10)),
    paste0("[11-30]: n=", sum(df$meditation_mins > 10 & df$meditation_mins <= 30)),
    paste0("[31+]: n=", sum(df$meditation_mins > 30))
  )
  ex_bins <- c(
    paste0("[1-30]: n=", sum(df$exercise_mins >= 1 & df$exercise_mins <= 30)),
    paste0("[31-60]: n=", sum(df$exercise_mins > 30 & df$exercise_mins <= 60)),
    paste0("[61-90]: n=", sum(df$exercise_mins > 60 & df$exercise_mins <= 90)),
    paste0("[91-120]: n=", sum(df$exercise_mins > 90 & df$exercise_mins <= 120)),
    paste0("[120+]: n=", sum(df$exercise_mins > 120))
  )
  
  p_coverage <- ggplot(coverage_df, aes(x = minutes)) +
    geom_histogram(binwidth = 5, fill = "steelblue", alpha = 0.7, color = "black") +
    geom_vline(
      data = data.frame(activity = "meditation_mins", xint = c(10, 30)),
      aes(xintercept = xint), linetype = "dashed", color = "red", size = 1
    ) +
    geom_vline(
      data = data.frame(activity = "exercise_mins", xint = c(30, 60, 90, 120)),
      aes(xintercept = xint), linetype = "dashed", color = "red", size = 1
    ) +
    facet_wrap(~activity, scales = "free", ncol = 1) +
    labs(
      title = "Data Coverage: Justifying Coarse Bin Choices",
      subtitle = "Red lines = bin boundaries; annotations show sample sizes",
      x = "Minutes",
      y = "Count"
    ) +
    theme_minimal(base_size = 12)
  
  save_plot(p_coverage, "output/figures/estimation_data_coverage.png", width = 10, height = 8)
  
  # --- C. Coefficient table ---
  coef_summary <- summary(fit)$coefficients
  coef_df <- data.frame(
    Coefficient = rownames(coef_summary),
    Estimate = coef_summary[, "Estimate"],
    Std_Error = coef_summary[, "Std. Error"],
    t_value = coef_summary[, "t value"],
    p_value = coef_summary[, "Pr(>|t|)"]
  )
  
  # Add model fit stats
  fit_stats <- data.frame(
    Metric = c("R-sq", "Adj. R-sq", "RMSE", "N", "p"),
    Value = c(
      sprintf("%.3f", s$r.squared),
      sprintf("%.3f", s$adj.r.squared),
      sprintf("%.3f", rmse),
      as.character(nrow(mod_df)),
      as.character(length(coef(fit)) - 1)
    )
  )
  
  # Save coefficient table as CSV
  write.csv(coef_df, "output/figures/estimation_coefficients.csv", row.names = FALSE)
  write.csv(fit_stats, "output/figures/estimation_fit_stats.csv", row.names = FALSE)
  
  # Create a formatted table image using kableExtra
  coef_table <- coef_df %>%
    mutate(
      Estimate = sprintf("%.4f", Estimate),
      Std_Error = sprintf("%.4f", Std_Error),
      t_value = sprintf("%.2f", t_value),
      p_value = ifelse(p_value < 0.001, "<0.001", sprintf("%.3f", p_value))
    ) %>%
    kbl(
      caption = "OLS Coefficients: Productivity ~ Coarse Bins",
      align = c("l", "r", "r", "r", "r")
    ) %>%
    kable_styling(bootstrap_options = c("striped", "hover"), full_width = FALSE) %>%
    footnote(general = paste0(
      "R-sq = ", sprintf("%.3f", s$r.squared),
      ", Adj. R-sq = ", sprintf("%.3f", s$adj.r.squared),
      ", RMSE = ", sprintf("%.3f", rmse),
      ", N = ", nrow(mod_df)
    ))
  
  # Save as HTML then convert to image (requires webshot/webshot2)
  tryCatch({
    kable_out_file <- "output/figures/estimation_coefficient_table.html"
    save_kable(coef_table, kable_out_file)
    cat(sprintf("Saved: %s\n", kable_out_file))
  }, error = function(e) {
    cat("Note: Could not save coefficient table as HTML. CSV saved instead.\n")
  })
  
  kv("Visualizations", "3 plots generated")
}
