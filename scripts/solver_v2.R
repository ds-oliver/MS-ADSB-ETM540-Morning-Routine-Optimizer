# Filename: scripts/solver_v2.R
#############################################
# STEP 3 - MORNING PLAN OPTIMIZER (EXTENDED)
# Binary MIP with ompr + GLPK
#############################################

suppressPackageStartupMessages({
  library(ompr); library(ompr.roi); library(ROI); library(ROI.plugin.glpk)
  library(dplyr); library(readr); library(stringr); library(tibble)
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
hdr   <- function(title) cat(sprintf("\n=== %s - %s ===\n", title, stamp()))
kv    <- function(k, v) cat(sprintf("%-26s %s\n", paste0(k, ":"), v))
pct   <- function(x) sprintf("%.0f%%", 100*x)
near0 <- function(x, tol = 1e-8) abs(x) < tol
`%||%` <- function(a,b) if (is.null(a)) b else a

# Conservative tail padding for extra 10-min blocks beyond what we estimated
extend_blocks <- function(v, max_blocks, decay = 0.6) {
  v <- as.numeric(v)
  if (length(v) >= max_blocks) return(v[seq_len(max_blocks)])
  if (!length(v)) return(rep(0, max_blocks))
  tail_val <- v[length(v)]
  pad <- rep(tail_val * decay, max_blocks - length(v))
  c(v, pad)
}

# Same for mood logit coefficients aligned to blocks
extend_mood_blocks <- function(v, max_blocks, decay = 0.6) {
  v <- as.numeric(v)
  if (length(v) >= max_blocks) return(v[seq_len(max_blocks)])
  if (!length(v)) return(rep(0, max_blocks))
  tail_val <- v[length(v)]
  pad <- rep(tail_val * decay, max_blocks - length(v))
  c(v, pad)
}

# ------------------------
# 0) Parameters (edit me)
# ------------------------
paths <- list(
  std_csv = "output/clean_features_standardized.csv",
  coeffs  = "output/estimated_values_for_optimization.rds",
  mood    = "output/mood_model.rds"
)

block_len_min   <- 10   # minutes per block
t_journal_min   <- 10
t_breakfast_min <- c(
  "Skipped"      = 0,
  "Protein-rich" = 15,
  "Carb-rich"    = 15,
  "Light"        = 10,
  "Heavy"        = 20
)

plan_for_date <- NULL   # e.g., "2024-10-31"; NULL -> last row

# --- NEW: allow >90 windows safely --------------------------
W_cap             <- Inf   # set to Inf to disable clamping; or e.g., 180
desired_med_min   <- 30    # allow solver up to 30 min meditation
desired_ex_min    <- 120   # allow solver up to 120 min exercise
tail_decay_value  <- 0.00  # value tail decay per extra 10-min block
tail_decay_sad    <- 0.00  # mood tail decay (conservative)
# ------------------------------------------------------------

p_sad_max     <- 0.25

# ----------------------------------------
# 1) Load standardized data & pick a day
# ----------------------------------------
hdr("Load inputs")
df_all <- readr::read_csv(paths$std_csv, show_col_types = FALSE)
kv("Rows", nrow(df_all)); kv("Cols", ncol(df_all))

if (!is.null(plan_for_date)) {
  pick <- which(startsWith(as.character(df_all$date), plan_for_date))
  if (length(pick) == 0) stop("No row found for plan_for_date = ", plan_for_date)
  df_today <- df_all[pick[1], ]
} else {
  df_today <- df_all %>% tail(1)
}

W <- suppressWarnings(as.numeric(df_today$window_minutes[1]))
if (is.na(W)) stop("window_minutes is NA for selected row; re-run data prep to compute it.")

# Optional CLI overrides: Rscript scripts/solver_v2.R W=120 p_sad=0.30 sleep=7.5
args <- commandArgs(trailingOnly = TRUE)

W_override <- suppressWarnings(as.numeric(gsub("^W=", "", args[grepl("^W=", args)])))
if (length(W_override) == 1 && !is.na(W_override)) W <- W_override

p_sad_override <- suppressWarnings(as.numeric(gsub("^p_sad=", "", args[grepl("^p_sad=", args)])))
if (length(p_sad_override) == 1 && !is.na(p_sad_override)) p_sad_max <- p_sad_override

sleep_override <- suppressWarnings(as.numeric(gsub("^sleep=", "", args[grepl("^sleep=", args)])))
if (length(sleep_override) == 1 && !is.na(sleep_override)) df_today$sleep_hours[1] <- sleep_override

# Optional clamp (disabled if W_cap=Inf)
W <- min(W, W_cap)

# Quick context about windows in your data
q25 <- quantile(df_all$window_minutes, 0.25, na.rm = TRUE)
q75 <- quantile(df_all$window_minutes, 0.75, na.rm = TRUE)
kv("Window minutes (25-75%)", sprintf("%d-%d", as.integer(q25), as.integer(q75)))

# Echo today's inputs
hdr("Run context")
kv("Chosen date", if ("date" %in% names(df_today)) as.character(df_today$date[1]) else "(last row)")
kv("Sleep (hrs)", sprintf("%.1f", as.numeric(df_today$sleep_hours[1])))
kv("Time window (min)", W)
kv("Sadness cap", sprintf("<= %s", pct(p_sad_max)))
if (length(W_override))     kv("Override W",     ifelse(is.na(W_override), "-", W_override))
if (length(p_sad_override)) kv("Override p_sad", ifelse(is.na(p_sad_override), "-", p_sad_override))
if (length(sleep_override)) kv("Override sleep", ifelse(is.na(sleep_override), "-", sleep_override))

# --------------------------------------
# 2) Load coefficients (as estimated)
# --------------------------------------
hdr("Load coefficients")
vals <- readRDS(paths$coeffs)

v_journal <- if (!is.null(vals$journaling_value)) as.numeric(vals$journaling_value) else 0
v_med_raw <- if (!is.null(vals$med_block_values)) as.numeric(vals$med_block_values) * block_len_min else numeric(0)
v_ex_raw  <- if (!is.null(vals$ex_block_values))  as.numeric(vals$ex_block_values)  * block_len_min else numeric(0)

bf_raw <- vals$breakfast_values
if (is.null(bf_raw)) bf_raw <- c(baseline = 0)
nm <- names(bf_raw)
nm_clean <- ifelse(nm == "baseline", "Skipped", sub("^breakfast_type", "", nm))
names(bf_raw) <- nm_clean

bf_keys <- intersect(names(t_breakfast_min), names(bf_raw))
if (length(bf_keys) == 0) { bf_keys <- "Skipped"; bf_raw <- c("Skipped" = 0) }

v_bf <- as.numeric(bf_raw[bf_keys]); names(v_bf) <- bf_keys
t_bf <- t_breakfast_min[bf_keys]

# --- NEW: extend activity value vectors for >30/60 minutes ----------
desired_med_blocks <- ceiling(desired_med_min / block_len_min)
desired_ex_blocks  <- ceiling(desired_ex_min  / block_len_min)

v_med <- extend_blocks(v_med_raw, desired_med_blocks, decay = tail_decay_value)
v_ex  <- extend_blocks(v_ex_raw,  desired_ex_blocks,  decay = tail_decay_value)

# After v_med <- extend_blocks(...); v_ex <- extend_blocks(...)
v_med[is.na(v_med)] <- 0
v_ex[is.na(v_ex)]  <- 0
# --------------------------------------------------------------------

kv("Blocks (med/ex)", sprintf("%d / %d", length(v_med), length(v_ex)))
kv("Breakfast opts", paste(names(v_bf), collapse = ", "))

# --------------------------------------
# 3) Load mood model coefficients
# --------------------------------------
sad_med <- NULL; sad_ex <- NULL; sad_journal <- 0
sad_bfast_aligned <- NULL; sad_intercept <- 0
coef_sleep_sad <- 0
use_mood_constraint <- FALSE

if (file.exists(paths$mood)) {
  mood_obj <- readRDS(paths$mood)
  coef_sad <- mood_obj$coef_sad

  if (!is.null(coef_sad)) {
    sad_med_raw <- coef_sad[grep("^med_", names(coef_sad))]
    sad_ex_raw  <- coef_sad[grep("^ex_",  names(coef_sad))]
    sad_journal <- if(!is.na(coef_sad["journaling_flag"])) coef_sad["journaling_flag"] else 0
    sad_bfast_raw <- coef_sad[grep("^breakfast_type", names(coef_sad))]
    sad_intercept <- coef_sad["(Intercept)"]
    coef_sleep_sad <- if ("sleep_hours" %in% names(coef_sad)) coef_sad["sleep_hours"] else 0

    # scale to per-block (10-min) and extend conservatively
    K_m <- length(v_med); K_e <- length(v_ex)
    sad_med_scaled <- as.numeric(sad_med_raw[seq_len(min(K_m, length(sad_med_raw)))]) * block_len_min
    sad_ex_scaled  <- as.numeric(sad_ex_raw[ seq_len(min(K_e, length(sad_ex_raw )) )]) * block_len_min

    sad_med <- extend_mood_blocks(sad_med_scaled, K_m, decay = tail_decay_sad)
    sad_ex  <- extend_mood_blocks(sad_ex_scaled,  K_e, decay = tail_decay_sad)

    nm_sad <- names(sad_bfast_raw)
    nm_sad_clean <- gsub("`", "", nm_sad)  # Strip backticks
    nm_sad_clean <- sub("^breakfast_type", "", nm_sad_clean)
    names(sad_bfast_raw) <- nm_sad_clean
    sad_bfast_aligned <- setNames(numeric(length(v_bf)), names(v_bf))
    for (bkey in names(v_bf)) {
      sad_bfast_aligned[bkey] <- if (bkey == "Skipped") 0 else (sad_bfast_raw[bkey] %||% 0)
    }
    # Replace any remaining NAs with 0 (neutral mood effect)
    sad_bfast_aligned[is.na(sad_bfast_aligned)] <- 0
    use_mood_constraint <- TRUE
  }
}

kv("Mood guardrail", if (use_mood_constraint) "ACTIVE" else "OFF")

# Index helpers
idx_m <- if (length(v_med) > 0) seq_along(v_med) else integer(0)
idx_e <- if (length(v_ex)  > 0) seq_along(v_ex)  else integer(0)
idx_b <- if (length(v_bf)  > 0) seq_along(v_bf)  else stop("No breakfast options available.")

# --------------------------------------
# 4) Build the MIP
# --------------------------------------
hdr("Build & solve optimization")
model <- MIPModel()
if (length(idx_m)) model <- model %>% add_variable(m[k], k = idx_m, type = "binary")
if (length(idx_e)) model <- model %>% add_variable(e[k], k = idx_e, type = "binary")
model <- model %>% add_variable(J, type = "binary")
model <- model %>% add_variable(B[t], t = idx_b, type = "binary")

# Precedence (no holes)
if (length(idx_m) > 1) model <- model %>% add_constraint(m[k] <= m[k-1], k = 2:length(idx_m))
if (length(idx_e) > 1) model <- model %>% add_constraint(e[k] <= e[k-1], k = 2:length(idx_e))

# Exactly one breakfast
model <- model %>% add_constraint(sum_expr(B[t], t = idx_b) == 1)

# Time budget
model <- model %>% add_constraint(
  (if (length(idx_m)) block_len_min * sum_expr(m[k], k = idx_m) else 0) +
  (if (length(idx_e)) block_len_min * sum_expr(e[k], k = idx_e) else 0) +
  t_journal_min * J +
  sum_expr(t_bf[t] * B[t], t = idx_b) <= W
)

# Mood guardrail
# Here we add the mood guardrail to the model. This is the constraint that ensures that the sadness probability is less than the maximum acceptable probability. We do this by adding the following constraint:
# baseline_sad_logodds +
# (if (length(idx_m)) sum_expr(sad_med[k] * m[k], k = idx_m) else 0) +
# (if (length(idx_e)) sum_expr(sad_ex[k]  * e[k], k = idx_e) else 0) +
# sad_journal * J +
# sum_expr(sad_bfast_aligned[t] * B[t], t = idx_b)
# <= sad_logit_max
# Where sad_logit_max is the maximum acceptable sadness probability.

sleep_today <- as.numeric(df_today$sleep_hours[1]); if (is.na(sleep_today)) sleep_today <- 7
if (use_mood_constraint) {
  baseline_sad_logodds <- sad_intercept + coef_sleep_sad * sleep_today
  sad_logit_max <- qlogis(p_sad_max)
  model <- model %>% add_constraint(
    baseline_sad_logodds +
    (if (length(idx_m)) sum_expr(sad_med[k] * m[k], k = idx_m) else 0) +
    (if (length(idx_e)) sum_expr(sad_ex[k]  * e[k], k = idx_e) else 0) +
    sad_journal * J +
    sum_expr(sad_bfast_aligned[t] * B[t], t = idx_b)
    <= sad_logit_max
  )
}

# Objective
model <- model %>% set_objective(
  (if (length(idx_m)) sum_expr(v_med[k] * m[k], k = idx_m) else 0) +
  (if (length(idx_e)) sum_expr(v_ex[k]  * e[k], k = idx_e) else 0) +
  v_journal * J + sum_expr(v_bf[t] * B[t], t = idx_b),
  sense = "max"
)

# --------------------------------------
# 5) Solve
# --------------------------------------
result <- solve_model(model, with_ROI(solver = "glpk", verbose = FALSE))
status <- solver_status(result)
obj    <- objective_value(result)

kv("Solver status", status)
if (is.na(obj)) {
  cat("\nNo feasible routine. Consider: increase W, relax p_sad, or reduce task set.\n\n")
  quit(status = 1)
}

# --------------------------------------
# 6) Extract solution
# --------------------------------------
med_minutes <- 0L; ex_minutes <- 0L
bf_choice   <- names(v_bf)[1]; do_journal <- FALSE

if (length(idx_m)) {
  opt_m <- get_solution(result, m[k]) %>% arrange(k)
  med_minutes <- block_len_min * sum(opt_m$value > 0.5)
}
if (length(idx_e)) {
  opt_e <- get_solution(result, e[k]) %>% arrange(k)
  ex_minutes <- block_len_min * sum(opt_e$value > 0.5)
}

opt_J <- get_solution(result, J)
if (is.data.frame(opt_J) && "value" %in% names(opt_J)) {
  do_journal <- opt_J$value[1] > 0.5
} else if (is.numeric(opt_J)) {
  do_journal <- as.numeric(opt_J) > 0.5
}

opt_B <- get_solution(result, B[t]) %>% arrange(t)
bf_choice <- names(v_bf)[which.max(opt_B$value)]
used_time <- med_minutes + ex_minutes + (if (do_journal) t_journal_min else 0) + t_bf[bf_choice]

# --------------------------------------
# 7) Report Recommendation
# --------------------------------------
hdr("Recommendation")
kv("Meditation (min)", med_minutes)
kv("Exercise (min)",   ex_minutes)
kv("Journaling",       ifelse(do_journal, "Yes (10 min)", "No"))
kv("Breakfast",        sprintf("%s (%d min)", bf_choice, t_bf[bf_choice]))
kv("Time use",         sprintf("%d / %d (%s)", used_time, W, pct(used_time/W)))
kv("Objective (+prod)", sprintf("%.3f", obj))

# Contribution breakdown
n_med_blocks <- if (length(idx_m)) med_minutes / block_len_min else 0
n_ex_blocks  <- if (length(idx_e)) ex_minutes  / block_len_min else 0
obj_med <- if (n_med_blocks > 0) sum(v_med[seq_len(n_med_blocks)]) else 0
obj_ex  <- if (n_ex_blocks  > 0) sum(v_ex[ seq_len(n_ex_blocks)])  else 0
obj_j   <- if (do_journal) v_journal else 0
obj_bf  <- v_bf[bf_choice]

cat("\nBreakdown (objective points):\n")
kv("- Meditation", sprintf("%.3f", obj_med))
kv("- Exercise",   sprintf("%.3f", obj_ex))
kv("- Journaling", sprintf("%.3f", obj_j))
kv("- Breakfast",  sprintf("%.3f", obj_bf))

# Mood check & binding diagnostics
if (use_mood_constraint) {
  baseline_sad_logodds <- sad_intercept + coef_sleep_sad * sleep_today
  bf_idx <- which(names(v_bf) == bf_choice)
  sad_lhs <- baseline_sad_logodds +
    (if (n_med_blocks > 0) sum(sad_med[1:n_med_blocks]) else 0) +
    (if (n_ex_blocks  > 0) sum(sad_ex[ 1:n_ex_blocks])  else 0) +
    sad_journal * as.integer(do_journal) +
    sad_bfast_aligned[bf_idx]
  pred_sad_prob <- plogis(sad_lhs)
  kv("Sadness risk (pred.)", sprintf("%s (cap %s)", pct(pred_sad_prob), pct(p_sad_max)))
  sad_bind <- (sad_lhs - qlogis(p_sad_max))
  kv("Mood constraint", if (near0(sad_bind, 1e-4) || sad_bind > 0) "BINDING/ACTIVE" else "SLACK")
}

# Time constraint check
time_binding <- (used_time >= W - 0.5)  # within 0.5 min = binding
kv("Time constraint", if (time_binding) "BINDING" else "SLACK")

# ============================================
# VISUALIZATIONS
# ============================================
if (generate_plots) {
  hdr("Generate visualizations")
  
  # --- A. Timeline/Gantt visualization ---
  timeline_list <- list()
  current_time <- 0
  
  if (med_minutes > 0) {
    timeline_list[[length(timeline_list) + 1]] <- data.frame(
      Activity = "Meditation",
      Start    = current_time,
      End      = current_time + med_minutes,
      stringsAsFactors = FALSE
    )
    current_time <- current_time + med_minutes
  }
  
  if (ex_minutes > 0) {
    timeline_list[[length(timeline_list) + 1]] <- data.frame(
      Activity = "Exercise",
      Start    = current_time,
      End      = current_time + ex_minutes,
      stringsAsFactors = FALSE
    )
    current_time <- current_time + ex_minutes
  }
  
  if (do_journal) {
    timeline_list[[length(timeline_list) + 1]] <- data.frame(
      Activity = "Journaling",
      Start    = current_time,
      End      = current_time + t_journal_min,
      stringsAsFactors = FALSE
    )
    current_time <- current_time + t_journal_min
  }
  
  if (t_bf[bf_choice] > 0) {
    timeline_list[[length(timeline_list) + 1]] <- data.frame(
      Activity = paste0("Breakfast: ", bf_choice),
      Start    = current_time,
      End      = current_time + t_bf[bf_choice],
      stringsAsFactors = FALSE
    )
    current_time <- current_time + t_bf[bf_choice]
  }
  
  # Add slack time if any
  if (current_time < W) {
    timeline_list[[length(timeline_list) + 1]] <- data.frame(
      Activity = "Slack/Buffer",
      Start    = current_time,
      End      = W,
      stringsAsFactors = FALSE
    )
  }
  
  # Combine all timeline entries
  timeline_data <- do.call(rbind, timeline_list)
  rownames(timeline_data) <- NULL
  
  # Order activities (top to bottom on y-axis)
  timeline_data$Activity <- factor(
    timeline_data$Activity,
    levels = rev(c("Slack/Buffer",
                   "Meditation",
                   "Exercise",
                   "Journaling",
                   paste0("Breakfast: ", bf_choice)))
  )
  
  # Add duration column for labeling
  timeline_data$Duration <- timeline_data$End - timeline_data$Start
  
  p_timeline <- ggplot(
    timeline_data,
    aes(x = Start, xend = End, y = Activity, yend = Activity, color = Activity)
  ) +
    geom_segment(linewidth = 14, lineend = "butt") +
    # Labels for wide bars (>= 20 min) - inside the bar
    geom_text(
      data = subset(timeline_data, Duration >= 20),
      aes(x = (Start + End) / 2,
          y = Activity,
          label = sprintf("%d min", as.integer(Duration))),
      color = "white",
      fontface = "bold",
      size = 4
    ) +
    # Labels for narrow bars (< 20 min) - centered inside, white text
    geom_text(
      data = subset(timeline_data, Duration < 20 & Duration > 0),
      aes(x = (Start + End) / 2,
          y = Activity,
          label = sprintf("%d min", as.integer(Duration))),
      color = "white",
      fontface = "bold",
      size = 3.5
    ) +
    scale_color_viridis_d(begin = 0.1, end = 0.9) +
    scale_x_continuous(
      breaks = unique(c(seq(0, W, by = 30), W)),
      limits = c(0, W)
    ) +
    labs(
      title    = "Recommended Morning Routine Timeline",
      subtitle = sprintf("Scenario: %d minute window (W = %d min, used %d min)", W, W, used_time),
      x        = "Time (minutes from wake)",
      y        = NULL,
      color    = "Activity"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      legend.position = "right",
      axis.text.y     = element_text(size = 11, face = "bold"),
      panel.grid.major.y = element_blank(),
      panel.grid.minor   = element_blank()
    )
  
  save_plot(p_timeline, "output/figures/solver_timeline.png", width = 10, height = 6)
  
  # --- Dark theme version ---
  p_timeline_dark <- ggplot(
    timeline_data,
    aes(x = Start, xend = End, y = Activity, yend = Activity, color = Activity)
  ) +
    geom_segment(linewidth = 14, lineend = "butt") +
    # Labels for wide bars (>= 20 min) - inside the bar
    geom_text(
      data = subset(timeline_data, Duration >= 20),
      aes(x = (Start + End) / 2,
          y = Activity,
          label = sprintf("%d min", as.integer(Duration))),
      color = "white",
      fontface = "bold",
      size = 4
    ) +
    # Labels for narrow bars (< 20 min) - centered inside, white text
    geom_text(
      data = subset(timeline_data, Duration < 20 & Duration > 0),
      aes(x = (Start + End) / 2,
          y = Activity,
          label = sprintf("%d min", as.integer(Duration))),
      color = "white",
      fontface = "bold",
      size = 3.5
    ) +
    scale_color_viridis_d(begin = 0.25, end = 0.75, option = "mako", direction = -1) +
    scale_x_continuous(
      breaks = unique(c(seq(0, W, by = 30), W)),
      limits = c(0, W)
    ) +
    labs(
      title    = "Recommended Morning Routine Timeline",
      subtitle = sprintf("Scenario: %d minute window (W = %d min, used %d min)", W, W, used_time),
      x        = "Time (minutes from wake)",
      y        = NULL,
      color    = "Activity"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      # Dark background
      plot.background = element_rect(fill = "#1a1a1a", color = NA),
      panel.background = element_rect(fill = "#1a1a1a", color = NA),
      legend.background = element_rect(fill = "#1a1a1a", color = NA),
      legend.key = element_rect(fill = "#1a1a1a", color = NA),
      
      # Light text
      text = element_text(color = "#e0e0e0"),
      axis.text = element_text(color = "#e0e0e0"),
      axis.text.y = element_text(size = 11, face = "bold", color = "#e0e0e0"),
      axis.title = element_text(color = "#e0e0e0"),
      plot.title = element_text(color = "#ffffff", face = "bold"),
      plot.subtitle = element_text(color = "#b0b0b0"),
      legend.text = element_text(color = "#e0e0e0"),
      legend.title = element_text(color = "#e0e0e0"),
      
      # Grid
      panel.grid.major.x = element_line(color = "#404040", linewidth = 0.3),
      panel.grid.major.y = element_blank(),
      panel.grid.minor = element_blank(),
      
      # Legend
      legend.position = "right"
    )
  
  save_plot(p_timeline_dark, "output/figures/solver_timeline_dark.png", width = 10, height = 6)
  
  # --- B. Constraint binding diagnostics ---
  constraint_data <- data.frame(
    Constraint = character(),
    Status = character(),
    Details = character(),
    stringsAsFactors = FALSE
  )
  
  # Time constraint
  constraint_data <- rbind(constraint_data, data.frame(
    Constraint = "Time Budget",
    Status = if (time_binding) "BINDING" else "SLACK",
    Details = sprintf("%d / %d min used (%s)", used_time, W, pct(used_time/W))
  ))
  
  # Mood constraint
  if (use_mood_constraint) {
    baseline_sad_logodds <- sad_intercept + coef_sleep_sad * sleep_today
    bf_idx <- which(names(v_bf) == bf_choice)
    sad_lhs <- baseline_sad_logodds +
      (if (n_med_blocks > 0) sum(sad_med[1:n_med_blocks]) else 0) +
      (if (n_ex_blocks  > 0) sum(sad_ex[ 1:n_ex_blocks])  else 0) +
      sad_journal * as.integer(do_journal) +
      sad_bfast_aligned[bf_idx]
    pred_sad_prob <- plogis(sad_lhs)
    sad_bind <- (sad_lhs - qlogis(p_sad_max))
    mood_status <- if (abs(sad_bind) < 1e-4 || sad_bind > 0) "BINDING" else "SLACK"
    
    constraint_data <- rbind(constraint_data, data.frame(
      Constraint = "Mood Guardrail",
      Status = mood_status,
      Details = sprintf("P(Sad) = %s (cap %s)", pct(pred_sad_prob), pct(p_sad_max))
    ))
  } else {
    constraint_data <- rbind(constraint_data, data.frame(
      Constraint = "Mood Guardrail",
      Status = "INACTIVE",
      Details = "Not used in this run"
    ))
  }
  
  # Create visual
  constraint_data$Status_Color <- ifelse(constraint_data$Status == "BINDING", "red", 
                                         ifelse(constraint_data$Status == "SLACK", "green", "gray"))
  
  p_constraints <- ggplot(constraint_data, aes(x = Constraint, y = 1, fill = Status)) +
    geom_tile(color = "black", size = 1, width = 0.8, height = 0.5) +
    geom_text(aes(label = paste0(Status, "\n", Details)), size = 4, fontface = "bold") +
    scale_fill_manual(values = c("BINDING" = "#E74C3C", "SLACK" = "#2ECC71", "INACTIVE" = "#95A5A6")) +
    labs(
      title = "Constraint Binding Diagnostics",
      subtitle = "Shows which constraints are limiting the solution",
      x = "",
      y = ""
    ) +
    theme_minimal(base_size = 12) +
    theme(
      legend.position = "none",
      axis.text.y = element_blank(),
      axis.ticks = element_blank(),
      panel.grid = element_blank()
    )
  
  save_plot(p_constraints, "output/figures/solver_constraint_diagnostics.png", width = 10, height = 4)
  
  kv("Visualizations", "3 plots generated (timelines + constraint diagnostics)")
  
  # --- D. Sensitivity Analysis ---
  hdr("Sensitivity analysis")
  cat("Running solver across parameter grids (this may take a minute)...\n")
  
  # Helper function to solve for given W and p_sad
  solve_for_params <- function(W_val, p_sad_val) {
    # Build model with new parameters
    model_sens <- MIPModel()
    if (length(idx_m)) model_sens <- model_sens %>% add_variable(m[k], k = idx_m, type = "binary")
    if (length(idx_e)) model_sens <- model_sens %>% add_variable(e[k], k = idx_e, type = "binary")
    model_sens <- model_sens %>% add_variable(J, type = "binary")
    model_sens <- model_sens %>% add_variable(B[t], t = idx_b, type = "binary")
    
    if (length(idx_m) > 1) model_sens <- model_sens %>% add_constraint(m[k] <= m[k-1], k = 2:length(idx_m))
    if (length(idx_e) > 1) model_sens <- model_sens %>% add_constraint(e[k] <= e[k-1], k = 2:length(idx_e))
    model_sens <- model_sens %>% add_constraint(sum_expr(B[t], t = idx_b) == 1)
    
    model_sens <- model_sens %>% add_constraint(
      (if (length(idx_m)) block_len_min * sum_expr(m[k], k = idx_m) else 0) +
      (if (length(idx_e)) block_len_min * sum_expr(e[k], k = idx_e) else 0) +
      t_journal_min * J +
      sum_expr(t_bf[t] * B[t], t = idx_b) <= W_val
    )
    
    if (use_mood_constraint) {
      baseline_sad_logodds <- sad_intercept + coef_sleep_sad * sleep_today
      sad_logit_max <- qlogis(p_sad_val)
      model_sens <- model_sens %>% add_constraint(
        baseline_sad_logodds +
        (if (length(idx_m)) sum_expr(sad_med[k] * m[k], k = idx_m) else 0) +
        (if (length(idx_e)) sum_expr(sad_ex[k]  * e[k], k = idx_e) else 0) +
        sad_journal * J +
        sum_expr(sad_bfast_aligned[t] * B[t], t = idx_b)
        <= sad_logit_max
      )
    }
    
    model_sens <- model_sens %>% set_objective(
      (if (length(idx_m)) sum_expr(v_med[k] * m[k], k = idx_m) else 0) +
      (if (length(idx_e)) sum_expr(v_ex[k]  * e[k], k = idx_e) else 0) +
      v_journal * J + sum_expr(v_bf[t] * B[t], t = idx_b),
      sense = "max"
    )
    
    result_sens <- tryCatch({
      solve_model(model_sens, with_ROI(solver = "glpk", verbose = FALSE))
    }, error = function(e) NULL)
    
    if (is.null(result_sens)) return(list(med = NA, ex = NA, obj = NA, status = "error"))
    
    status_sens <- solver_status(result_sens)
    obj_sens <- objective_value(result_sens)
    
    if (is.na(obj_sens)) return(list(med = NA, ex = NA, obj = NA, status = status_sens))
    
    med_mins <- 0
    ex_mins <- 0
    if (length(idx_m)) {
      opt_m_sens <- get_solution(result_sens, m[k])
      med_mins <- block_len_min * sum(opt_m_sens$value > 0.5)
    }
    if (length(idx_e)) {
      opt_e_sens <- get_solution(result_sens, e[k])
      ex_mins <- block_len_min * sum(opt_e_sens$value > 0.5)
    }
    
    # Extract journaling
    opt_J_sens <- get_solution(result_sens, J)
    do_journal_sens <- FALSE
    if (is.data.frame(opt_J_sens) && "value" %in% names(opt_J_sens)) {
      do_journal_sens <- opt_J_sens$value[1] > 0.5
    } else if (is.numeric(opt_J_sens)) {
      do_journal_sens <- as.numeric(opt_J_sens) > 0.5
    }
    
    # Extract breakfast
    opt_B_sens <- get_solution(result_sens, B[t])
    bf_choice_sens <- names(v_bf)[which.max(opt_B_sens$value)]
    
    list(med = med_mins, ex = ex_mins, journal = ifelse(do_journal_sens, "Yes", "No"), 
         breakfast = bf_choice_sens, obj = obj_sens, status = status_sens)
  }
  
  # Grid 1: Vary W (holding p_sad at current value)
  W_grid <- c(60, 90, 120, 150, 180)
  sens_W_results <- data.frame(W = W_grid, med = NA, ex = NA, obj = NA)
  for (i in seq_along(W_grid)) {
    res <- solve_for_params(W_grid[i], p_sad_max)
    sens_W_results$med[i] <- res$med
    sens_W_results$ex[i] <- res$ex
    sens_W_results$obj[i] <- res$obj
  }
  
  # Grid 2: Vary p_sad (holding W at current value)
  p_sad_grid <- c(0.15, 0.20, 0.25, 0.30)
  sens_psad_results <- data.frame(p_sad = p_sad_grid, med = NA, ex = NA, obj = NA)
  for (i in seq_along(p_sad_grid)) {
    res <- solve_for_params(W, p_sad_grid[i])
    sens_psad_results$med[i] <- res$med
    sens_psad_results$ex[i] <- res$ex
    sens_psad_results$obj[i] <- res$obj
  }
  
  # Plot sensitivity to W
  sens_W_long <- sens_W_results %>%
    select(W, med, ex) %>%
    pivot_longer(cols = c(med, ex), names_to = "Activity", values_to = "Minutes")
  
  p_sens_W <- ggplot(sens_W_long, aes(x = W, y = Minutes, color = Activity, group = Activity)) +
    geom_line(size = 1.2) +
    geom_point(size = 3) +
    scale_color_viridis_d(begin = 0.2, end = 0.8, labels = c("Exercise", "Meditation")) +
    labs(
      title = "Sensitivity to Time Window (W)",
      subtitle = sprintf("Holding P(Sad) cap = %s", pct(p_sad_max)),
      x = "Available Time Window (minutes)",
      y = "Optimal Activity Duration (minutes)",
      color = "Activity"
    ) +
    theme_minimal(base_size = 12) +
    theme(legend.position = "top")
  
  save_plot(p_sens_W, "output/figures/solver_sensitivity_W.png", width = 10, height = 6)
  
  # Plot sensitivity to p_sad
  sens_psad_long <- sens_psad_results %>%
    select(p_sad, med, ex) %>%
    pivot_longer(cols = c(med, ex), names_to = "Activity", values_to = "Minutes")
  
  p_sens_psad <- ggplot(sens_psad_long, aes(x = p_sad, y = Minutes, color = Activity, group = Activity)) +
    geom_line(size = 1.2) +
    geom_point(size = 3) +
    scale_color_viridis_d(begin = 0.2, end = 0.8, labels = c("Exercise", "Meditation")) +
    scale_x_continuous(labels = scales::percent) +
    labs(
      title = "Sensitivity to Mood Risk Cap",
      subtitle = sprintf("Holding time window W = %d min", W),
      x = "Maximum P(Sad) Allowed",
      y = "Optimal Activity Duration (minutes)",
      color = "Activity"
    ) +
    theme_minimal(base_size = 12) +
    theme(legend.position = "top")
  
  save_plot(p_sens_psad, "output/figures/solver_sensitivity_psad.png", width = 10, height = 6)
  
  # Also plot objective values
  p_obj_W <- ggplot(sens_W_results, aes(x = W, y = obj)) +
    geom_line(size = 1.2, color = "steelblue") +
    geom_point(size = 3, color = "steelblue") +
    labs(
      title = "Objective Value vs Time Window",
      subtitle = "Shows diminishing returns as more time becomes available",
      x = "Available Time Window (minutes)",
      y = "Objective Value"
    ) +
    theme_minimal(base_size = 12)
  
  save_plot(p_obj_W, "output/figures/solver_sensitivity_W_objective.png", width = 8, height = 6)
  
  kv("Sensitivity plots", "3 additional plots generated")
  
  # --- F. Scenario validation: short / medium / long windows ---
  hdr("Scenario validation: short / medium / long windows")
  cat("Validating model behavior at realistic morning windows (60 / 120 / 180 min)...\n")
  
  # Define the three core scenarios
  scenario_windows <- c(60, 120, 180)
  scenario_labels  <- c("Short (60 min)", "Medium (120 min)", "Long (180 min)")
  
  scenario_results <- tibble(
    Scenario = scenario_labels,
    W        = scenario_windows,
    med_min  = NA_real_,
    ex_min   = NA_real_,
    obj      = NA_real_,
    status   = NA_character_
  )
  
  # Use the existing helper solve_for_params(W_val, p_sad_val)
  for (i in seq_along(scenario_windows)) {
    W_val <- scenario_windows[i]
    res   <- solve_for_params(W_val, p_sad_max)
    
    scenario_results$med_min[i] <- res$med
    scenario_results$ex_min[i]  <- res$ex
    scenario_results$obj[i]     <- res$obj
    scenario_results$status[i]  <- res$status
  }
  
  cat("\nScenario validation results (by window length):\n")
  print(scenario_results)
  
  # Save to CSV for reporting / slides
  write_csv(scenario_results, "output/figures/solver_scenario_validation_windows.csv")
  cat("Saved: output/figures/solver_scenario_validation_windows.csv\n")
  
  # Plot: how activity minutes and objective change with W
  scenario_long <- scenario_results %>%
    pivot_longer(
      cols = c(med_min, ex_min),
      names_to = "Activity",
      values_to = "Minutes"
    ) %>%
    mutate(
      Activity = recode(Activity,
                        med_min = "Meditation",
                        ex_min  = "Exercise")
    )
  
  p_scen_minutes <- ggplot(scenario_long,
                           aes(x = factor(W),
                               y = Minutes,
                               fill = Activity)) +
    geom_col(position = "dodge", color = "black", size = 0.5) +
    geom_text(aes(label = sprintf("%.0f", Minutes)),
              position = position_dodge(width = 0.9),
              vjust = -0.3,
              size = 3.5,
              fontface = "bold") +
    scale_fill_viridis_d(begin = 0.1, end = 0.9) +
    labs(
      title = "Scenario Validation: Optimal Activity Minutes by Window",
      subtitle = sprintf("P(Sad) cap = %s", pct(p_sad_max)),
      x = "Available Morning Window (minutes)",
      y = "Optimal Minutes",
      fill = "Activity"
    ) +
    theme_minimal(base_size = 12) +
    theme(legend.position = "top")
  
  save_plot(p_scen_minutes, "output/figures/solver_scenario_validation_minutes.png", width = 10, height = 6)
  
  # Plot: objective vs window (diminishing returns check)
  p_scen_obj <- ggplot(scenario_results,
                       aes(x = W, y = obj)) +
    geom_line(size = 1.2) +
    geom_point(size = 3) +
    labs(
      title = "Scenario Validation: Objective vs Window Length",
      subtitle = "Checks for sensible diminishing returns as more time is available",
      x = "Available Morning Window (minutes)",
      y = "Objective Value (predicted productivity gain)"
    ) +
    theme_minimal(base_size = 12)
  
  save_plot(p_scen_obj, "output/figures/solver_scenario_validation_objective.png", width = 8, height = 6)
  
  kv("Scenario validation", "3 windows (60/120/180) evaluated")
  
  # --- G. Fine-grained window sweep (5-min increments) ---
  hdr("Fine-grained window sweep: 5-min increments")
  cat("Testing every 5-minute window from 60 to 180 minutes...\n")
  
  window_sweep <- seq(60, 180, by = 5)
  sweep_results <- tibble(
    W = window_sweep,
    med_min = NA_real_,
    ex_min = NA_real_,
    journal = NA,
    breakfast = NA_character_,
    obj = NA_real_,
    status = NA_character_
  )
  
  for (i in seq_along(window_sweep)) {
    W_val <- window_sweep[i]
    res <- solve_for_params(W_val, p_sad_max)
    
    sweep_results$med_min[i] <- res$med
    sweep_results$ex_min[i] <- res$ex
    sweep_results$journal[i] <- res$journal
    sweep_results$breakfast[i] <- res$breakfast
    sweep_results$obj[i] <- res$obj
    sweep_results$status[i] <- res$status
  }
  
  cat("\nWindow sweep complete. Sample results:\n")
  print(sweep_results %>% filter(W %in% c(60, 90, 95, 120, 150, 180)))
  
  # Save full results
  write_csv(sweep_results, "output/figures/solver_window_sweep_5min.csv")
  cat("Saved: output/figures/solver_window_sweep_5min.csv\n")
  
  # Find optimal window
  optimal_idx <- which.max(sweep_results$obj)
  optimal_window <- sweep_results$W[optimal_idx]
  optimal_obj <- sweep_results$obj[optimal_idx]
  
  cat(sprintf("\n=== OPTIMAL WINDOW ===\n"))
  cat(sprintf("Window: %d minutes\n", optimal_window))
  cat(sprintf("Objective: %.3f\n", optimal_obj))
  cat(sprintf("Meditation: %d min\n", sweep_results$med_min[optimal_idx]))
  cat(sprintf("Exercise: %d min\n", sweep_results$ex_min[optimal_idx]))
  cat(sprintf("Journaling: %s\n", sweep_results$journal[optimal_idx]))
  cat(sprintf("Breakfast: %s\n", sweep_results$breakfast[optimal_idx]))
  
  # Plot 1: Objective vs Window
  p_sweep_obj <- ggplot(sweep_results, aes(x = W, y = obj)) +
    geom_line(size = 1.2, color = "steelblue") +
    geom_point(size = 2, color = "steelblue") +
    geom_vline(xintercept = optimal_window, linetype = "dashed", color = "red", size = 1) +
    geom_hline(yintercept = optimal_obj, linetype = "dotted", color = "red", size = 0.8) +
    annotate("text", x = optimal_window + 10, y = optimal_obj - 0.05, 
             label = sprintf("Optimal: %d min\nObj = %.3f", optimal_window, optimal_obj),
             hjust = 0, size = 4, color = "red", fontface = "bold") +
    labs(
      title = "Productivity vs. Available Morning Time",
      subtitle = "Every 5-minute increment from 60 to 180 minutes",
      x = "Available Time Window (minutes)",
      y = "Objective Value (predicted productivity)"
    ) +
    theme_minimal(base_size = 12)
  
  save_plot(p_sweep_obj, "output/figures/solver_window_sweep_objective.png", width = 10, height = 6)
  
  # Dark theme version
  p_sweep_obj_dark <- ggplot(sweep_results, aes(x = W, y = obj)) +
    geom_line(size = 1.2, color = "#4fc3f7") +
    geom_point(size = 2, color = "#4fc3f7") +
    geom_vline(xintercept = optimal_window, linetype = "dashed", color = "#ff6b6b", size = 1) +
    geom_hline(yintercept = optimal_obj, linetype = "dotted", color = "#ff6b6b", size = 0.8) +
    annotate("text", x = optimal_window + 10, y = optimal_obj - 0.05, 
             label = sprintf("Optimal: %d min\nObj = %.3f", optimal_window, optimal_obj),
             hjust = 0, size = 4, color = "#ff6b6b", fontface = "bold") +
    labs(
      title = "Productivity vs. Available Morning Time",
      subtitle = "Every 5-minute increment from 60 to 180 minutes",
      x = "Available Time Window (minutes)",
      y = "Objective Value (predicted productivity)"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      # Dark background
      plot.background = element_rect(fill = "#1a1a1a", color = NA),
      panel.background = element_rect(fill = "#1a1a1a", color = NA),
      
      # Light text
      text = element_text(color = "#e0e0e0"),
      axis.text = element_text(color = "#e0e0e0"),
      axis.title = element_text(color = "#e0e0e0"),
      plot.title = element_text(color = "#ffffff", face = "bold"),
      plot.subtitle = element_text(color = "#b0b0b0"),
      
      # Grid
      panel.grid.major = element_line(color = "#404040", linewidth = 0.3),
      panel.grid.minor = element_blank()
    )
  
  save_plot(p_sweep_obj_dark, "output/figures/solver_window_sweep_objective_dark.png", width = 10, height = 6)
  
  # --- Objective breakdown for optimal window ---
  optimal_med_min <- sweep_results$med_min[optimal_idx]
  optimal_ex_min <- sweep_results$ex_min[optimal_idx]
  optimal_journal <- sweep_results$journal[optimal_idx]
  optimal_breakfast <- sweep_results$breakfast[optimal_idx]
  
  # Calculate contributions
  optimal_n_med_blocks <- optimal_med_min / block_len_min
  optimal_n_ex_blocks <- optimal_ex_min / block_len_min
  
  optimal_obj_med <- if (optimal_n_med_blocks > 0) sum(v_med[seq_len(optimal_n_med_blocks)]) else 0
  optimal_obj_ex <- if (optimal_n_ex_blocks > 0) sum(v_ex[seq_len(optimal_n_ex_blocks)]) else 0
  optimal_obj_j <- if (optimal_journal == "Yes") v_journal else 0
  optimal_obj_bf <- v_bf[optimal_breakfast]
  
  breakdown_optimal <- data.frame(
    Component = c("Meditation", "Exercise", "Journaling", "Breakfast"),
    Value = c(optimal_obj_med, optimal_obj_ex, optimal_obj_j, optimal_obj_bf)
  )
  
  p_breakdown_optimal <- ggplot(breakdown_optimal, aes(x = reorder(Component, Value), y = Value, fill = Component)) +
    geom_col(color = "black", linewidth = 0.5) +
    geom_text(aes(label = sprintf("%.3f", Value)), hjust = -0.1, size = 4, fontface = "bold") +
    scale_fill_viridis_d(begin = 0.1, end = 0.9) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
    coord_flip() +
    labs(
      title = "Objective Value Breakdown",
      subtitle = sprintf("Optimal Window: %d min | Total Objective = %.3f", optimal_window, optimal_obj),
      x = "",
      y = "Contribution to Objective"
    ) +
    theme_minimal(base_size = 12) +
    theme(legend.position = "none")
  
  save_plot(p_breakdown_optimal, "output/figures/solver_objective_breakdown.png", width = 8, height = 6)
  
  # Dark theme version
  p_breakdown_optimal_dark <- ggplot(breakdown_optimal, aes(x = reorder(Component, Value), y = Value, fill = Component)) +
    geom_col(color = "#404040", linewidth = 0.5) +
    geom_text(aes(label = sprintf("%.3f", Value)), hjust = -0.1, size = 4, fontface = "bold", color = "#e0e0e0") +
    scale_fill_viridis_d(begin = 0.25, end = 0.75, option = "mako", direction = -1) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
    coord_flip() +
    labs(
      title = "Objective Value Breakdown",
      subtitle = sprintf("Optimal Window: %d min | Total Objective = %.3f", optimal_window, optimal_obj),
      x = "",
      y = "Contribution to Objective"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      # Dark background
      plot.background = element_rect(fill = "#1a1a1a", color = NA),
      panel.background = element_rect(fill = "#1a1a1a", color = NA),
      
      # Light text
      text = element_text(color = "#e0e0e0"),
      axis.text = element_text(color = "#e0e0e0"),
      axis.title = element_text(color = "#e0e0e0"),
      plot.title = element_text(color = "#ffffff", face = "bold"),
      plot.subtitle = element_text(color = "#b0b0b0"),
      
      # Grid
      panel.grid.major.x = element_line(color = "#404040", linewidth = 0.3),
      panel.grid.major.y = element_blank(),
      panel.grid.minor = element_blank(),
      
      # Legend
      legend.position = "none"
    )
  
  save_plot(p_breakdown_optimal_dark, "output/figures/solver_objective_breakdown_dark.png", width = 8, height = 6)
  
  # Plot 2: Activity allocation over windows
  sweep_long <- sweep_results %>%
    select(W, med_min, ex_min) %>%
    pivot_longer(cols = c(med_min, ex_min), names_to = "Activity", values_to = "Minutes") %>%
    mutate(Activity = recode(Activity, med_min = "Meditation", ex_min = "Exercise"))
  
  p_sweep_activities <- ggplot(sweep_long, aes(x = W, y = Minutes, color = Activity)) +
    geom_line(size = 1.2) +
    geom_point(size = 2) +
    scale_color_viridis_d(begin = 0.2, end = 0.8) +
    labs(
      title = "Activity Allocation Across Window Sizes",
      subtitle = "How meditation and exercise minutes change with available time",
      x = "Available Time Window (minutes)",
      y = "Optimal Activity Duration (minutes)",
      color = "Activity"
    ) +
    theme_minimal(base_size = 12) +
    theme(legend.position = "top")
  
  save_plot(p_sweep_activities, "output/figures/solver_window_sweep_activities.png", width = 10, height = 6)
  
  # Plot 3: Breakfast choice over windows
  p_sweep_breakfast <- ggplot(sweep_results, aes(x = W, y = 1, fill = breakfast)) +
    geom_tile(height = 0.8) +
    scale_fill_viridis_d(begin = 0.1, end = 0.9) +
    labs(
      title = "Optimal Breakfast Choice by Window Size",
      subtitle = "How breakfast recommendation changes with available time",
      x = "Available Time Window (minutes)",
      y = "",
      fill = "Breakfast"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      axis.text.y = element_blank(),
      axis.ticks.y = element_blank(),
      panel.grid = element_blank(),
      legend.position = "top"
    )
  
  save_plot(p_sweep_breakfast, "output/figures/solver_window_sweep_breakfast.png", width = 10, height = 4)
  
  kv("Window sweep", "25 windows tested, 5 plots generated (including optimal breakdown)")
  
  # --- H. Side-by-side scenario comparison ---
  hdr("Side-by-side scenario comparison")
  cat("Creating visual comparison of key scenarios...\n")
  
  # Pick representative scenarios
  comparison_windows <- c(60, 80, 95, 120)
  comparison_labels <- c("Tight (60 min)", "Medium (80 min)", "Optimal (95 min)", "Slack (120 min)")
  
  # Build timeline data for each scenario
  timeline_list_all <- list()
  
  for (i in seq_along(comparison_windows)) {
    W_comp <- comparison_windows[i]
    res_comp <- solve_for_params(W_comp, p_sad_max)
    
    if (!is.na(res_comp$obj)) {
      timeline_temp <- data.frame(
        Scenario = character(),
        Activity = character(),
        Start = numeric(),
        End = numeric(),
        stringsAsFactors = FALSE
      )
      
      current_t <- 0
      
      # Add meditation
      if (res_comp$med > 0) {
        timeline_temp <- rbind(timeline_temp, data.frame(
          Scenario = comparison_labels[i],
          Activity = "Meditation",
          Start = current_t,
          End = current_t + res_comp$med
        ))
        current_t <- current_t + res_comp$med
      }
      
      # Add exercise
      if (res_comp$ex > 0) {
        timeline_temp <- rbind(timeline_temp, data.frame(
          Scenario = comparison_labels[i],
          Activity = "Exercise",
          Start = current_t,
          End = current_t + res_comp$ex
        ))
        current_t <- current_t + res_comp$ex
      }
      
      # Add journaling
      if (res_comp$journal == "Yes") {
        timeline_temp <- rbind(timeline_temp, data.frame(
          Scenario = comparison_labels[i],
          Activity = "Journaling",
          Start = current_t,
          End = current_t + t_journal_min
        ))
        current_t <- current_t + t_journal_min
      }
      
      # Add breakfast
      bf_time <- t_bf[res_comp$breakfast]
      if (bf_time > 0) {
        timeline_temp <- rbind(timeline_temp, data.frame(
          Scenario = comparison_labels[i],
          Activity = paste0("Breakfast: ", res_comp$breakfast),
          Start = current_t,
          End = current_t + bf_time
        ))
        current_t <- current_t + bf_time
      }
      
      # Add slack if any
      if (current_t < W_comp) {
        timeline_temp <- rbind(timeline_temp, data.frame(
          Scenario = comparison_labels[i],
          Activity = "Slack/Buffer",
          Start = current_t,
          End = W_comp
        ))
      }
      
      timeline_temp$W <- W_comp
      timeline_temp$Obj <- res_comp$obj
      timeline_list_all[[i]] <- timeline_temp
    }
  }
  
  timeline_comparison <- do.call(rbind, timeline_list_all)
  timeline_comparison$Duration <- timeline_comparison$End - timeline_comparison$Start
  
  # Create faceted timeline
  timeline_comparison$Scenario <- factor(timeline_comparison$Scenario, 
                                          levels = comparison_labels)
  
  # Create activity order for consistent coloring
  timeline_comparison$Activity_Base <- gsub("Breakfast: .*", "Breakfast", timeline_comparison$Activity)
  
  p_comparison <- ggplot(
    timeline_comparison,
    aes(x = Start, xend = End, y = Activity_Base, yend = Activity_Base, color = Activity_Base)
  ) +
    geom_segment(linewidth = 12, lineend = "butt") +
    # Duration labels inside bars (all activities)
    geom_text(
      data = subset(timeline_comparison, Duration >= 15),
      aes(x = (Start + End) / 2, y = Activity_Base, label = sprintf("%d min", as.integer(Duration))),
      color = "white", fontface = "bold", size = 3
    ) +
    geom_text(
      data = subset(timeline_comparison, Duration < 15 & Duration > 0),
      aes(x = (Start + End) / 2, y = Activity_Base, label = sprintf("%d min", as.integer(Duration))),
      color = "white", fontface = "bold", size = 2.5
    ) +
    # Breakfast type labels ABOVE the breakfast bars
    geom_text(
      data = subset(timeline_comparison, Activity_Base == "Breakfast"),
      aes(x = (Start + End) / 2, y = Activity_Base, 
          label = gsub("Breakfast: ", "", Activity)),
      color = "white", fontface = "bold", size = 3,
      vjust = -1.5  # Position above the bar
    ) +
    scale_color_viridis_d(begin = 0.1, end = 0.9) +
    facet_wrap(~Scenario, ncol = 2, scales = "free_x") +
    labs(
      title = "Morning Routine Comparison Across Time Windows",
      subtitle = "How optimal activities change with available time",
      x = "Time (minutes from wake)",
      y = NULL,
      color = "Activity"
    ) +
    theme_minimal(base_size = 11) +
    theme(
      legend.position = "bottom",
      strip.text = element_text(face = "bold", size = 11),
      axis.text.y = element_text(size = 10),
      panel.grid.major.y = element_blank(),
      panel.grid.minor = element_blank()
    )
  
  save_plot(p_comparison, "output/figures/solver_scenario_comparison.png", width = 12, height = 8)
  
  # Create summary table for the comparison
  comparison_summary <- timeline_comparison %>%
    group_by(Scenario, W, Obj) %>%
    summarise(
      Activities = paste(unique(Activity_Base[Activity_Base != "Slack/Buffer"]), collapse = ", "),
      Total_Used = sum(Duration[Activity_Base != "Slack/Buffer"]),
      Slack = sum(Duration[Activity_Base == "Slack/Buffer"]),
      .groups = "drop"
    )
  
  cat("\nScenario comparison summary:\n")
  print(comparison_summary)
  
  write_csv(comparison_summary, "output/figures/solver_scenario_comparison_summary.csv")
  
  # Dark theme version
  p_comparison_dark <- ggplot(
    timeline_comparison,
    aes(x = Start, xend = End, y = Activity_Base, yend = Activity_Base, color = Activity_Base)
  ) +
    geom_segment(linewidth = 12, lineend = "butt") +
    # Duration labels inside bars (all activities)
    geom_text(
      data = subset(timeline_comparison, Duration >= 15),
      aes(x = (Start + End) / 2, y = Activity_Base, label = sprintf("%d min", as.integer(Duration))),
      color = "white", fontface = "bold", size = 3
    ) +
    geom_text(
      data = subset(timeline_comparison, Duration < 15 & Duration > 0),
      aes(x = (Start + End) / 2, y = Activity_Base, label = sprintf("%d min", as.integer(Duration))),
      color = "white", fontface = "bold", size = 2.5
    ) +
    # Breakfast type labels ABOVE the breakfast bars
    geom_text(
      data = subset(timeline_comparison, Activity_Base == "Breakfast"),
      aes(x = (Start + End) / 2, y = Activity_Base, 
          label = gsub("Breakfast: ", "", Activity)),
      color = "white", fontface = "bold", size = 3,
      vjust = -2.5  # Position above the bar
    ) +
    scale_color_viridis_d(begin = 0.25, end = 0.75, option = "mako", direction = -1) +
    facet_wrap(~Scenario, ncol = 2, scales = "free_x") +
    labs(
      title = "Morning Routine Comparison Across Time Windows",
      subtitle = "How optimal activities change with available time",
      x = "Time (minutes from wake)",
      y = NULL,
      color = "Activity"
    ) +
    theme_minimal(base_size = 11) +
    theme(
      # Dark background
      plot.background = element_rect(fill = "#1a1a1a", color = NA),
      panel.background = element_rect(fill = "#1a1a1a", color = NA),
      strip.background = element_rect(fill = "#2a2a2a", color = NA),
      legend.background = element_rect(fill = "#1a1a1a", color = NA),
      legend.key = element_rect(fill = "#1a1a1a", color = NA),
      
      # Light text
      text = element_text(color = "#e0e0e0"),
      axis.text = element_text(color = "#e0e0e0"),
      axis.text.y = element_text(size = 10, color = "#e0e0e0"),
      axis.title = element_text(color = "#e0e0e0"),
      plot.title = element_text(color = "#ffffff", face = "bold"),
      plot.subtitle = element_text(color = "#b0b0b0"),
      strip.text = element_text(face = "bold", size = 11, color = "#ffffff"),
      legend.text = element_text(color = "#e0e0e0"),
      legend.title = element_text(color = "#e0e0e0"),
      
      # Grid
      panel.grid.major.x = element_line(color = "#404040", linewidth = 0.3),
      panel.grid.major.y = element_blank(),
      panel.grid.minor = element_blank(),
      
      # Legend
      legend.position = "bottom"
    )
  
  save_plot(p_comparison_dark, "output/figures/solver_scenario_comparison_dark.png", width = 12, height = 8)
  
  kv("Scenario comparison", "4 scenarios visualized (60/80/95/120 min)")
  
  # --- E. Mood x Productivity Heatmap ---
  hdr("Mood-Productivity relationship heatmap")
  cat("Analyzing mood-productivity mapping from full dataset...\n")
  
  # Check if we have the necessary columns
  if ("productivity_score" %in% names(df_all) && "mood" %in% names(df_all)) {
    # Create productivity categories (Low/Medium/High)
    df_heatmap <- df_all %>%
      filter(!is.na(productivity_score) & !is.na(mood)) %>%
      mutate(
        prod_cat = case_when(
          productivity_score <= quantile(productivity_score, 0.33, na.rm = TRUE) ~ "Low",
          productivity_score <= quantile(productivity_score, 0.67, na.rm = TRUE) ~ "Medium",
          TRUE ~ "High"
        ),
        mood_cat = case_when(
          mood == 0 ~ "Sad",
          mood == 1 ~ "Neutral",
          mood == 2 ~ "Happy",
          TRUE ~ as.character(mood)
        )
      )
    
    # Ensure factor ordering
    df_heatmap$prod_cat <- factor(df_heatmap$prod_cat, levels = c("Low", "Medium", "High"))
    df_heatmap$mood_cat <- factor(df_heatmap$mood_cat, levels = c("Sad", "Neutral", "Happy"))
    
    # Create contingency table with percentages
    mood_prod_table <- df_heatmap %>%
      count(mood_cat, prod_cat) %>%
      mutate(
        pct = n / sum(n) * 100,
        label = sprintf("%.1f%%\n(n=%d)", pct, n)
      )
    
    # Generate heatmap
    p_mood_prod_heatmap <- ggplot(mood_prod_table, aes(x = prod_cat, y = mood_cat, fill = pct)) +
      geom_tile(color = "white", size = 1.5) +
      geom_text(aes(label = label), size = 5, fontface = "bold", color = "white") +
      scale_fill_viridis_c(option = "plasma", begin = 0.1, end = 0.95, 
                           name = "% of Days", 
                           labels = function(x) paste0(x, "%")) +
      labs(
        title = "Mood x Productivity Mapping",
        subtitle = "Shows near-deterministic relationship: optimizing productivity implicitly selects mood",
        x = "Productivity Category",
        y = "Mood State"
      ) +
      theme_minimal(base_size = 14) +
      theme(
        panel.grid = element_blank(),
        axis.text = element_text(face = "bold", size = 12),
        legend.position = "right",
        plot.title = element_text(face = "bold", size = 16),
        plot.subtitle = element_text(size = 11, color = "gray30")
      ) +
      coord_fixed(ratio = 1)
    
    save_plot(p_mood_prod_heatmap, "output/figures/solver_mood_productivity_heatmap.png", 
              width = 10, height = 7)
    
    kv("Mood-Prod heatmap", "1 plot generated")
    
    # Print summary statistics
    cat("\nMood-Productivity Mapping Summary:\n")
    mood_prod_summary <- mood_prod_table %>%
      arrange(desc(pct)) %>%
      head(3)
    for (i in seq_len(nrow(mood_prod_summary))) {
      cat(sprintf("  %s x %s: %.1f%% of days\n", 
                  mood_prod_summary$mood_cat[i], 
                  mood_prod_summary$prod_cat[i], 
                  mood_prod_summary$pct[i]))
    }
  } else {
    cat("Skipping mood-productivity heatmap: required columns (productivity, mood) not found in data.\n")
    cat("Available columns: ", paste(names(df_all), collapse = ", "), "\n")
  }
}

cat("\nDone.\n")
