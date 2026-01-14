# Morning Routine Optimizer

A mixed-integer programming (MIP) optimization pipeline for designing personalized morning routines that maximize productivity while constraining mood risk.

## Overview

This project uses data-driven optimization to recommend how to spend your morning time (meditation, exercise, journaling, breakfast) based on:
- **Productivity estimation**: OLS regression with coarse bins and diminishing returns
- **Mood guardrail**: Multinomial logistic regression to cap P(Sad) 
- **Time budget constraint**: Binary MIP solved with GLPK

## Project Structure

```
morning_routine_optimizer/
|-- data/
|   |-- Morning_Routine_Productivity_Dataset.csv   # Raw input dataset
|
|-- scripts/
|   |-- data_prep.R           # Step 1: Clean and standardize raw data
|   |-- estimation_v2.R       # Step 2a: Estimate productivity model
|   |-- mood_estimation.R     # Step 2b: Estimate mood model (guardrail)
|   |-- validate_models.R     # Step 2c: Train/test validation
|   |-- solver_v2.R           # Step 3: MIP optimizer
|
|-- output/
|   |-- clean_features_standardized.csv            # Cleaned data (generated)
|   |-- estimated_values_for_optimization.rds      # Productivity coefficients (generated)
|   |-- mood_model.rds                             # Mood model (generated)
|   |-- figures/                                   # Visualizations (generated)
```

## Pipeline Execution

Run scripts in order from the repo root:

```bash
# Step 1: Data preparation
Rscript scripts/data_prep.R

# Step 2a: Estimate productivity model
Rscript scripts/estimation_v2.R

# Step 2b: Estimate mood model
Rscript scripts/mood_estimation.R

# Step 2c: Validate models (optional)
Rscript scripts/validate_models.R

# Step 3: Run optimizer
Rscript scripts/solver_v2.R

# With overrides:
Rscript scripts/solver_v2.R W=120 p_sad=0.30 sleep=7.5
```

## Requirements

### R Packages

```r
# Core packages
install.packages(c("dplyr", "readr", "stringr", "purrr", "tibble", "tidyr"))

# Modeling
install.packages(c("nnet"))

# Optimization
install.packages(c("ompr", "ompr.roi", "ROI", "ROI.plugin.glpk"))

# Visualization
install.packages(c("ggplot2", "gridExtra", "viridis", "scales", "kableExtra"))
```

## Key Features

### Productivity Model
- **Coarse bins** to reduce variance: Meditation [1-10], [11-30]; Exercise [1-30], [31-60], [61-90], [91-120]
- **Diminishing returns** enforced across bins
- **10-minute block expansion** for solver compatibility

### Mood Guardrail
- Multinomial logistic: P(mood | features) for Neutral/Happy/Sad
- Constraint: `log-odds(Sad) <= qlogis(p_sad_max)` (default 25%)
- Uses same feature structure as productivity model

### Optimizer
- **Decision variables**: Binary indicators for each 10-min block of meditation/exercise, journaling (Y/N), breakfast type
- **Precedence constraints**: No holes in activity blocks
- **Time budget**: Total activity time <= available window W
- **Objective**: Maximize weighted sum of activity contributions to productivity

## Outputs

### Generated Artifacts
- `output/clean_features_standardized.csv`: Cleaned dataset with standardized columns
- `output/estimated_values_for_optimization.rds`: Productivity model coefficients
- `output/mood_model.rds`: Mood model for guardrail constraints

### Visualizations
The pipeline generates 20+ visualizations in `output/figures/`:
- Input data distributions
- Diminishing returns curves
- Model coefficient tables
- Solver timeline (Gantt chart)
- Constraint binding diagnostics
- Sensitivity analysis (W, p_sad)
- Scenario comparisons
- Mood-productivity heatmap

## CLI Overrides

The solver accepts command-line arguments:

| Argument | Description | Example |
|----------|-------------|---------|
| `W=N` | Override time window (minutes) | `W=120` |
| `p_sad=X` | Override max P(Sad) cap | `p_sad=0.30` |
| `sleep=X` | Override sleep hours | `sleep=7.5` |

## Example Output

```
=== Recommendation ===
Meditation (min):       30
Exercise (min):         60
Journaling:             Yes (10 min)
Breakfast:              Protein-rich (15 min)
Time use:               115 / 120 (96%)
Objective (+prod):      1.234
```

## License

MIT License
