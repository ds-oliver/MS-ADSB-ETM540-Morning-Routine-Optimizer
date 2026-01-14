# Filename: scripts/mood_estimation.R
# Goal: estimate how activities affect mood (to add constraints in optimizer)
# Model: multinomial logistic regression P(mood in {Neutral, Happy, Sad} | features)

suppressPackageStartupMessages({
  library(dplyr); library(readr); library(nnet)
  library(ggplot2); library(gridExtra); library(tidyr)
  library(viridis); library(scales)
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

# ---------- small utils ----------
stamp <- function() format(Sys.time(), "%Y-%m-%d %H:%M:%S")
hdr  <- function(title) cat(sprintf("\n=== %s - %s ===\n", title, stamp()))
kv   <- function(k, v) cat(sprintf("%-28s %s\n", paste0(k, ":"), v))
pct  <- function(x) sprintf("%.0f%%", 100 * x)

require_or_stop <- function(df, cols) {
  miss <- setdiff(cols, names(df))
  if (length(miss)) stop("Missing required columns: ", paste(miss, collapse = ", "))
}

label_blocks <- function(n, step = 10, start = 1) {
  s <- seq(start, by = step, length.out = n)
  e <- s + step - 1
  paste0("[", s, "-", e, "]")
}

make_pw_cols <- function(x_minutes, max_minutes) {
  stopifnot(is.numeric(x_minutes))
  n_blocks <- ceiling(max_minutes / 10)
  out <- vector("list", n_blocks); prev <- 0
  for (b in seq_len(n_blocks)) {
    seg <- pmax(0, pmin(10, x_minutes - prev))
    out[[b]] <- seg
    names(out)[b] <- sprintf("seg_%d_%d", prev + 1, prev + 10)
    prev <- prev + 10
  }
  as.data.frame(out)
}

top_k <- function(x, k = 5, decreasing = TRUE) {
  x <- sort(x, decreasing = decreasing)
  if (length(x) > k) x[seq_len(k)] else x
}

# ---------- 1) load data ----------
in_path  <- "output/clean_features_standardized.csv"
out_path <- "output/mood_model.rds"

hdr("Load data")
df <- readr::read_csv(in_path, show_col_types = FALSE)
kv("Rows", nrow(df)); kv("Cols", ncol(df))

require_or_stop(df, c("mood","sleep_hours","journaling_flag",
                      "meditation_mins","exercise_mins","breakfast_type"))

# Optional date span
if ("date" %in% names(df)) {
  d <- suppressWarnings(as.Date(df$date))
  if (any(!is.na(d))) kv("Date span", sprintf("%s -> %s", min(d, na.rm = TRUE), max(d, na.rm = TRUE)))
}

# Class balance & baseline accuracy
hdr("Class balance")
df$mood <- factor(df$mood, levels = c("Neutral", "Happy", "Sad"))
tab <- prop.table(table(df$mood))
kv("Class mix", paste(paste0(names(tab), " ", pct(as.numeric(tab))), collapse = " | "))
kv("Majority-class baseline acc.", pct(max(tab)))

# ---------- Mood data distributions ----------
if (generate_plots) {
  hdr("Mood data visualizations")
  
  # A. Mood distribution (bar chart with percentages)
  mood_counts <- as.data.frame(table(df$mood))
  names(mood_counts) <- c("Mood", "Count")
  mood_counts$Percent <- mood_counts$Count / sum(mood_counts$Count) * 100
  
  p_mood_dist <- ggplot(mood_counts, aes(x = Mood, y = Count, fill = Mood)) +
    geom_col(color = "black", size = 0.5) +
    geom_text(aes(label = sprintf("%d\n(%.1f%%)", Count, Percent)), 
              vjust = -0.3, size = 4, fontface = "bold") +
    scale_fill_manual(values = c("Neutral" = "#95A5A6", "Happy" = "#2ECC71", "Sad" = "#E74C3C")) +
    labs(
      title = "Distribution of Mood Outcomes",
      subtitle = sprintf("N = %d observations", nrow(df)),
      x = "Mood",
      y = "Count"
    ) +
    theme_minimal(base_size = 12) +
    theme(legend.position = "none")
  
  save_plot(p_mood_dist, "output/figures/mood_distribution.png", width = 8, height = 6)
  
  # B. Sleep hours by mood (boxplot)
  p_sleep_mood <- ggplot(df, aes(x = mood, y = sleep_hours, fill = mood)) +
    geom_boxplot(alpha = 0.7) +
    geom_jitter(alpha = 0.2, width = 0.2) +
    scale_fill_manual(values = c("Neutral" = "#95A5A6", "Happy" = "#2ECC71", "Sad" = "#E74C3C")) +
    labs(
      title = "Sleep Hours by Mood",
      subtitle = "Boxplot with jittered points",
      x = "Mood",
      y = "Sleep Hours"
    ) +
    theme_minimal(base_size = 12) +
    theme(legend.position = "none")
  
  save_plot(p_sleep_mood, "output/figures/mood_sleep_by_mood.png", width = 8, height = 6)
  
  # C. Activity minutes by mood
  activity_mood_df <- df %>%
    select(mood, meditation_mins, exercise_mins) %>%
    pivot_longer(cols = c(meditation_mins, exercise_mins), 
                 names_to = "Activity", values_to = "Minutes") %>%
    mutate(Activity = recode(Activity, 
                            "meditation_mins" = "Meditation",
                            "exercise_mins" = "Exercise"))
  
  p_activity_mood <- ggplot(activity_mood_df, aes(x = mood, y = Minutes, fill = mood)) +
    geom_boxplot(alpha = 0.7) +
    facet_wrap(~Activity, scales = "free_y") +
    scale_fill_manual(values = c("Neutral" = "#95A5A6", "Happy" = "#2ECC71", "Sad" = "#E74C3C")) +
    labs(
      title = "Activity Duration by Mood",
      subtitle = "Do different moods associate with different activity patterns?",
      x = "Mood",
      y = "Minutes"
    ) +
    theme_minimal(base_size = 12) +
    theme(legend.position = "none")
  
  save_plot(p_activity_mood, "output/figures/mood_activity_by_mood.png", width = 10, height = 6)
  
  # D. Breakfast type by mood (stacked bar)
  breakfast_mood_df <- df %>%
    group_by(mood, breakfast_type) %>%
    summarise(count = n(), .groups = "drop") %>%
    group_by(mood) %>%
    mutate(prop = count / sum(count))
  
  p_breakfast_mood <- ggplot(breakfast_mood_df, aes(x = mood, y = prop, fill = breakfast_type)) +
    geom_col(position = "fill", color = "black", size = 0.3) +
    scale_y_continuous(labels = scales::percent) +
    scale_fill_viridis_d() +
    labs(
      title = "Breakfast Type Distribution by Mood",
      subtitle = "Proportion of each breakfast type within each mood category",
      x = "Mood",
      y = "Proportion",
      fill = "Breakfast Type"
    ) +
    theme_minimal(base_size = 12) +
    theme(legend.position = "top")
  
  save_plot(p_breakfast_mood, "output/figures/mood_breakfast_by_mood.png", width = 8, height = 6)
  
  # E. Journaling by mood
  journal_mood_df <- df %>%
    group_by(mood, journaling_flag) %>%
    summarise(count = n(), .groups = "drop") %>%
    group_by(mood) %>%
    mutate(prop = count / sum(count))
  
  p_journal_mood <- ggplot(journal_mood_df, aes(x = mood, y = prop, fill = factor(journaling_flag))) +
    geom_col(position = "dodge", color = "black", size = 0.5) +
    scale_y_continuous(labels = scales::percent) +
    scale_fill_manual(values = c("0" = "#E74C3C", "1" = "#2ECC71"),
                      labels = c("0" = "No Journal", "1" = "Journaled")) +
    labs(
      title = "Journaling Rate by Mood",
      subtitle = "Do people journal more when in certain moods?",
      x = "Mood",
      y = "Proportion",
      fill = "Journaling"
    ) +
    theme_minimal(base_size = 12) +
    theme(legend.position = "top")
  
  save_plot(p_journal_mood, "output/figures/mood_journaling_by_mood.png", width = 8, height = 6)
  
  kv("Mood visualizations", "5 plots generated")
}

# ---------- 2) features (same design as productivity model) ----------
hdr("Feature engineering")
med_pw <- make_pw_cols(df$meditation_mins, 30)   # 3 x 10-min blocks
ex_pw  <- make_pw_cols(df$exercise_mins,   60)   # 6 x 10-min blocks
names(med_pw) <- paste0("med_", names(med_pw))
names(ex_pw)  <- paste0("ex_",  names(ex_pw))

# Breakfast baseline & mix
df$breakfast_type <- factor(df$breakfast_type)
if ("Skipped" %in% levels(df$breakfast_type)) {
  df$breakfast_type <- stats::relevel(df$breakfast_type, ref = "Skipped")
}
bf_tab <- prop.table(table(df$breakfast_type))
kv("Breakfast baseline", levels(df$breakfast_type)[1])
kv("Breakfast mix", paste(paste0(names(bf_tab), " ", pct(as.numeric(bf_tab))), collapse = " | "))

X_bfast <- model.matrix(~ breakfast_type, data = df)[, -1, drop = FALSE]

mod_df <- cbind(
  mood            = df$mood,
  sleep_hours     = df$sleep_hours,
  med_pw, ex_pw,
  journaling_flag = df$journaling_flag,
  X_bfast
) %>% as.data.frame()

# ---------- 3) fit multinomial ----------
hdr("Fit model: multinom(mood ~ features)")
mood_fit <- multinom(mood ~ ., data = mod_df, trace = FALSE)

# Tight diagnostics
pred_class <- predict(mood_fit, type = "class")
acc <- mean(pred_class == mod_df$mood)

cm <- table(Predicted = pred_class, Actual = mod_df$mood)
# balanced accuracy (macro recall)
recall_by_class <- diag(prop.table(cm, 2))
bal_acc <- mean(recall_by_class)

kv("Overall accuracy", sprintf("%.1f%%", 100*acc))
kv("Balanced accuracy (macro recall)", sprintf("%.1f%%", 100*bal_acc))
kv("N (rows), p (features)", sprintf("%d, %d", nrow(mod_df), ncol(mod_df) - 1))

cat("\nConfusion matrix (rows=Pred, cols=Actual):\n")
print(cm)

if (Sys.getenv("VERBOSE", "0") == "1") {
  cat("\n-- multinom() summary (VERBOSE=1) --\n")
  print(summary(mood_fit))
}

# ---------- 4) extract coefficients for solver ----------
hdr("Coefficient extraction (solver inputs)")
coefs <- coef(mood_fit)              # rows: Happy, Sad (vs Neutral)
have_sad   <- "Sad"   %in% rownames(coefs)
have_happy <- "Happy" %in% rownames(coefs)

coef_sad   <- if (have_sad)   coefs["Sad", ]   else NULL
coef_happy <- if (have_happy) coefs["Happy", ] else NULL

# Key bits solver depends on for Sad guardrails:
if (have_sad) {
  # Friendly labels for segment coefficients
  pretty_names <- function(nms) {
    nms <- sub("^med_seg_", "med_", nms)
    nms <- sub("^ex_seg_",  "ex_",  nms)
    # turn med_[1_10] into med_[1-10]
    nms <- gsub("([0-9]+)_([0-9]+)", "\\1-\\2", nms)
    nms
  }

  # Top drivers (log-odds) by magnitude
  sad_pos <- coef_sad[coef_sad > 0]
  sad_neg <- coef_sad[coef_sad < 0]
  sad_pos5 <- top_k(sad_pos, 5, decreasing = TRUE)
  sad_neg5 <- top_k(sad_neg, 5, decreasing = FALSE) # most negative first

  cat("\nTop + drivers for P(Sad) (log-odds, up Sad):\n")
  names(sad_pos5) <- pretty_names(names(sad_pos5))
  print(round(sad_pos5, 3))

  cat("\nTop - drivers for P(Sad) (log-odds, down Sad):\n")
  names(sad_neg5) <- pretty_names(names(sad_neg5))
  print(round(sad_neg5, 3))

  # Intercept & sleep coefficient (needed to compute daily baseline log-odds)
  sad_intercept <- unname(coef_sad["(Intercept)"])
  sad_beta_sleep <- if ("sleep_hours" %in% names(coef_sad)) unname(coef_sad["sleep_hours"]) else 0
  kv("Sad intercept", sprintf("%.3f", sad_intercept))
  kv("Sad beta_sleep",   sprintf("%.3f", sad_beta_sleep))

  # Segment coverage sanity (are we extrapolating?)
  med_sad <- coef_sad[grep("^med_", names(coef_sad))]
  ex_sad  <- coef_sad[grep("^ex_",  names(coef_sad))]
  if (length(med_sad)) {
    names(med_sad) <- label_blocks(length(med_sad))
    cat("\nSad coeffs - Meditation segments (log-odds delta per 10-min block):\n")
    print(round(med_sad, 3))
  }
  if (length(ex_sad)) {
    names(ex_sad) <- label_blocks(length(ex_sad))
    cat("\nSad coeffs - Exercise segments (log-odds delta per 10-min block):\n")
    print(round(ex_sad, 3))
  }
}

# ---------- 5) save ----------
saveRDS(list(
  mood_model    = mood_fit,
  coef_sad      = if (have_sad)   coef_sad   else NULL,
  coef_happy    = if (have_happy) coef_happy else NULL,
  feature_names = if (have_sad) names(coef_sad) else colnames(model.matrix(~ . - mood, data = mod_df))
), out_path)

hdr("Saved")
kv("Path", out_path)
if (have_sad) {
  kv("Fields saved", "mood_model, coef_sad, coef_happy, feature_names")
  kv("Num. features in coef_sad", length(coef_sad))
}
cat("Use (Intercept) and beta_sleep from coef_sad to compute a daily baseline log-odds, then\n")
cat("add activity and breakfast log-odds deltas to impose P(Sad) caps in the solver.\n")
