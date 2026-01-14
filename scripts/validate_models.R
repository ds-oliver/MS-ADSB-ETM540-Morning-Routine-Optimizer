# Filename: scripts/validate_models.R
# Purpose: Train/test validation to assess overfitting
suppressPackageStartupMessages({
  library(dplyr); library(readr); library(nnet)
})

set.seed(42)  # reproducibility
df <- readr::read_csv("output/clean_features_standardized.csv", show_col_types = FALSE)

# --------------------------------------------------------
# Helper function: Build piecewise columns (copied from estimation.R)
# --------------------------------------------------------
make_pw_cols <- function(x, knots) {
  out <- list()
  prev <- 0
  for (k in knots) {
    seg <- pmax(0, pmin(10, x - prev))
    out[[paste0("seg_", prev+1, "_", prev+10)]] <- seg
    prev <- prev + 10
    if (prev >= max(knots)) break
  }
  as.data.frame(out)
}

# --------------------------------------------------------
# 80/20 train/test split
# --------------------------------------------------------
n <- nrow(df)
train_idx <- sample(1:n, floor(0.8 * n))
train <- df[train_idx, ]
test <- df[-train_idx, ]

cat("\n=== Data Split ===\n")
cat(sprintf("Train: %d rows | Test: %d rows\n", nrow(train), nrow(test)))

# ========================================================
# PRODUCTIVITY MODEL
# ========================================================

# Build features for train set
med_pw_train <- make_pw_cols(train$meditation_mins, seq(0, 30, by = 10))
ex_pw_train  <- make_pw_cols(train$exercise_mins, seq(0, 60, by = 10))
names(med_pw_train) <- paste0("med_", names(med_pw_train))
names(ex_pw_train)  <- paste0("ex_", names(ex_pw_train))

train$breakfast_type <- factor(train$breakfast_type)
if ("Skipped" %in% levels(train$breakfast_type)) {
  train$breakfast_type <- relevel(train$breakfast_type, ref = "Skipped")
}

train_features <- cbind(
  productivity = train$productivity_score,
  sleep_hours  = train$sleep_hours,
  med_pw_train, ex_pw_train,
  journaling_flag = train$journaling_flag,
  model.matrix(~ breakfast_type, data = train)[, -1, drop = FALSE]
) %>% as.data.frame()

# Train model
fit_prod <- lm(productivity ~ ., data = train_features)
r2_train <- summary(fit_prod)$r.squared

# Build features for test set (using same factor levels as train)
med_pw_test <- make_pw_cols(test$meditation_mins, seq(0, 30, by = 10))
ex_pw_test  <- make_pw_cols(test$exercise_mins, seq(0, 60, by = 10))
names(med_pw_test) <- paste0("med_", names(med_pw_test))
names(ex_pw_test)  <- paste0("ex_", names(ex_pw_test))

test$breakfast_type <- factor(test$breakfast_type, 
                               levels = levels(train$breakfast_type))

test_features <- cbind(
  productivity = test$productivity_score,
  sleep_hours  = test$sleep_hours,
  med_pw_test, ex_pw_test,
  journaling_flag = test$journaling_flag,
  model.matrix(~ breakfast_type, data = test)[, -1, drop = FALSE]
) %>% as.data.frame()

# Predict on test set
pred_prod <- predict(fit_prod, newdata = test_features)
ss_tot <- sum((test$productivity_score - mean(train$productivity_score))^2)
ss_res <- sum((test$productivity_score - pred_prod)^2)
r2_test <- 1 - (ss_res / ss_tot)

cat("\n=== Productivity Model ===\n")
cat(sprintf("Train R-sq: %.3f | Test R-sq: %.3f\n", r2_train, r2_test))
cat(sprintf("Gap: %.3f ", r2_test - r2_train))
if (r2_test - r2_train < -0.10) {
  cat("[WARNING] OVERFITTING DETECTED\n")
} else {
  cat("[OK] Good generalization\n")
}

rmse_train <- sqrt(mean(residuals(fit_prod)^2))
rmse_test <- sqrt(mean((test$productivity_score - pred_prod)^2))
cat(sprintf("Train RMSE: %.3f | Test RMSE: %.3f\n", rmse_train, rmse_test))

# ========================================================
# MOOD MODEL
# ========================================================

# Build features for train set
med_pw_train <- make_pw_cols(train$meditation_mins, seq(0, 30, by = 10))
ex_pw_train  <- make_pw_cols(train$exercise_mins, seq(0, 60, by = 10))
names(med_pw_train) <- paste0("med_", names(med_pw_train))
names(ex_pw_train)  <- paste0("ex_", names(ex_pw_train))

train$mood <- factor(train$mood, levels = c("Neutral", "Happy", "Sad"))

train_mood <- cbind(
  mood = train$mood,
  sleep_hours = train$sleep_hours,
  med_pw_train, ex_pw_train,
  journaling_flag = train$journaling_flag,
  model.matrix(~ breakfast_type, data = train)[, -1, drop = FALSE]
) %>% as.data.frame()

# Train model
fit_mood <- multinom(mood ~ ., data = train_mood, trace = FALSE)

# Build features for test set
med_pw_test <- make_pw_cols(test$meditation_mins, seq(0, 30, by = 10))
ex_pw_test  <- make_pw_cols(test$exercise_mins, seq(0, 60, by = 10))
names(med_pw_test) <- paste0("med_", names(med_pw_test))
names(ex_pw_test)  <- paste0("ex_", names(ex_pw_test))

test$mood <- factor(test$mood, levels = c("Neutral", "Happy", "Sad"))

test_mood <- cbind(
  mood = test$mood,
  sleep_hours = test$sleep_hours,
  med_pw_test, ex_pw_test,
  journaling_flag = test$journaling_flag,
  model.matrix(~ breakfast_type, data = test)[, -1, drop = FALSE]
) %>% as.data.frame()

# Predict on both sets
pred_mood_train <- predict(fit_mood, train_mood)
pred_mood_test <- predict(fit_mood, test_mood)

acc_train <- mean(pred_mood_train == train$mood)
acc_test <- mean(pred_mood_test == test$mood)

cat("\n=== Mood Model ===\n")
cat(sprintf("Train Accuracy: %.1f%% | Test Accuracy: %.1f%%\n", 
            acc_train * 100, acc_test * 100))
cat(sprintf("Gap: %.1f%% ", (acc_test - acc_train) * 100))
if (acc_test - acc_train < -0.10) {
  cat("[WARNING] OVERFITTING DETECTED\n")
} else {
  cat("[OK] Good generalization\n")
}

# Baseline comparison (always predict mode)
baseline_pred <- names(which.max(table(train$mood)))
baseline_acc <- mean(test$mood == baseline_pred)
cat(sprintf("Baseline (always '%s'): %.1f%%\n", baseline_pred, baseline_acc * 100))
cat(sprintf("Improvement over baseline: %.1f%%\n", 
            (acc_test - baseline_acc) * 100))

cat("\nTest Confusion Matrix:\n")
print(table(Predicted = pred_mood_test, Actual = test$mood))

# Summary
cat("\n=== Summary ===\n")
if (r2_test > 0.60 && acc_test > 0.70 && 
    (r2_test - r2_train) > -0.10 && (acc_test - acc_train) > -0.10) {
  cat("[OK] Models appear to generalize well!\n")
  cat("[OK] Safe to use for optimization.\n")
} else {
  cat("[WARNING] WARNING: Models may be overfitting or underperforming.\n")
  cat("Consider: regularization, simpler models, or more data.\n")
}
