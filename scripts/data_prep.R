#############################################
# STEP 1 — PREP & STANDARDIZE COLUMN NAMES #
# Output: standardized, OR-ready features   #
#############################################

# ---------------------------
# 0) Load helpful libraries
# ---------------------------
suppressPackageStartupMessages({
  library(readr)     # CSV I/O
  library(dplyr)     # data manipulation verbs
  library(stringr)   # string utilities
  library(purrr)     # iteration helpers (light use)
  library(tibble)    # tidy tibble printing
})

# ----------------------------------------
# 1) Point to your CSV (relative paths)
# ----------------------------------------
path <- "data/Morning_Routine_Productivity_Dataset.csv"

# ----------------------------------------
# 2) Read the CSV
# ----------------------------------------
df_raw <- readr::read_csv(path, show_col_types = FALSE)

# ----------------------------------------------------------
# 3a) Helper to normalize time strings BEFORE parsing
#     - Replace non-breaking/narrow spaces with normal space
#     - Squash duplicate spaces, trim
#     - Uppercase AM/PM
# ----------------------------------------------------------
normalize_time_str <- function(x) {
  x <- as.character(x)
  x <- stringr::str_replace_all(x, "[\u00A0\u202F]", " ")  # NBSP / narrow NBSP -> space
  x <- stringr::str_squish(x)                              # collapse multiple spaces
  x <- toupper(x)                                          # am/pm -> AM/PM
  x
}

# ----------------------------------------------------------
# 3b) Robust parser: try multiple common formats
# ----------------------------------------------------------
parse_to_minutes <- function(x) {
  xc <- normalize_time_str(x)

  try_fmt <- function(fmt) {
    suppressWarnings(strptime(xc, format = fmt, tz = "UTC"))
  }

  t <- try_fmt("%I:%M %p")                     # 5:30 AM
  na <- is.na(t); if (any(na)) t[na] <- try_fmt("%I:%M:%S %p")[na]  # 5:30:00 AM
  na <- is.na(t); if (any(na)) t[na] <- try_fmt("%H:%M")[na]        # 05:30
  na <- is.na(t); if (any(na)) t[na] <- try_fmt("%H:%M:%S")[na]     # 05:30:00

  mins <- ifelse(is.na(t), NA_real_,
                 as.numeric(format(t, "%H"))*60 + as.numeric(format(t, "%M")))
  as.numeric(mins)
}

# -----------------------------------------------------------------
# 4) Derive OR features, then STANDARDIZE column names
# -----------------------------------------------------------------
df_std <- df_raw %>%
  # Derive internal helper columns for time math
  mutate(
    wake_min = parse_to_minutes(`Wake-up Time`),
    work_min = parse_to_minutes(`Work Start Time`),
    window_minutes = {
      w <- work_min - wake_min
      ifelse(!is.na(w) & w < 0, w + 24*60, w)  # wrap-around protection
    },
    journaling_flag = case_when(
      str_to_lower(`Journaling (Y/N)`) %in% c("y","yes") ~ 1,
      str_to_lower(`Journaling (Y/N)`) %in% c("n","no")  ~ 0,
      TRUE ~ NA_real_
    )
  ) %>%
  # Keep only the fields we need, then rename to standardized names
  transmute(
    date              = `Date`,
    wake_up_time      = `Wake-up Time`,
    work_start_time   = `Work Start Time`,
    window_minutes    = window_minutes,
    sleep_hours       = `Sleep Duration (hrs)`,
    meditation_mins   = `Meditation (mins)`,
    exercise_mins     = `Exercise (mins)`,
    breakfast_type    = `Breakfast Type`,
    journaling_flag   = journaling_flag,
    productivity_score= `Productivity Score (1-10)`,
    mood              = `Mood`,
    notes             = `Notes`
  )

# ------------------------------------------------------
# 5) Quick audit
# ------------------------------------------------------
audit_fields <- c("window_minutes","sleep_hours","meditation_mins","exercise_mins",
                  "breakfast_type","journaling_flag","productivity_score")
audit <- purrr::map_dfr(audit_fields, function(v){
  s <- df_std[[v]]
  tibble(
    field = v,
    dtype = class(s)[1],
    missing_pct = round(mean(is.na(s))*100, 2),
    unique_values = if (is.numeric(s)) length(unique(s[!is.na(s)])) else length(unique(as.character(s[!is.na(s)]))),
    range_or_type = if (is.numeric(s) && any(!is.na(s))) {
      r <- range(s, na.rm = TRUE); sprintf("%.2f to %.2f", r[1], r[2])
    } else if (!is.numeric(s)) "text" else "NA"
  )
})

cat("\n=== Standardized column names ===\n")
print(names(df_std))

cat("\n=== Audit of key standardized fields ===\n")
print(audit, n = Inf)

# -------------------------------------------------------
# 6) Save the standardized, OR-ready dataset
# -------------------------------------------------------
out_path <- "output/clean_features_standardized.csv"
readr::write_csv(df_std, out_path)
cat(sprintf("\nSaved standardized data to: %s\n", out_path))
