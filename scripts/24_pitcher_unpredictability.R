
# ============================================================
# 24_pitcher_unpredictability.R
# MLB Pitcher Deception Research
#
# Purpose:
# Calculate pitcher-level observed versus expected location
# prediction errors and examine repeatability across periods.
#
# This is an exploratory model-relative unpredictability score,
# NOT the final Decision-Point Deception Score (DPDS).
# ============================================================

library(tidyverse)

dir.create(
  "data/processed",
  recursive = TRUE,
  showWarnings = FALSE
)


# ------------------------------------------------------------
# 1. LOAD EXISTING RESULTS
# ------------------------------------------------------------

# Use saved pitch-level results from File 23.
adaptive_scored_24 <- readRDS(
  "data/processed/adaptive_location_pitch_scores.rds"
)

# Load the fitted uncertainty model.
uncertainty_results_24 <- readRDS(
  "data/processed/adaptive_location_uncertainty.rds"
)

uncertainty_model_24 <- uncertainty_results_24$model

# Calibration predictions from File 22 are needed to
# estimate the expected error relative to model scale.

if (!exists("calibration_pred_22")) {
  stop(
    "calibration_pred_22 is missing. ",
    "Run File 22 before File 24."
  )
}

stopifnot(
  all(c(
    "pitcher",
    "game_pk",
    "period",
    "location_error_in",
    "predicted_scale_in"
  ) %in% names(adaptive_scored_24))
)


# ------------------------------------------------------------
# 2. ESTIMATE EXPECTED LOCATION ERROR
# ------------------------------------------------------------

# The adaptive model predicts an error scale, but this is
# not necessarily the expected error in inches.
#
# Use a separate April 21-25 calibration dataset to
# estimate the relationship between predicted scale
# and observed location error.
#
# This avoids estimating expected error using the
# May evaluation outcomes.

calibration_scale_24 <- pmax(
  expm1(
    as.numeric(
      predict(
        uncertainty_model_24,
        newdata = calibration_pred_22,
        type = "response"
      )
    )
  ),
  0.1
)

calibration_ratio_24 <- mean(
  calibration_pred_22$location_error_in /
    calibration_scale_24
)

stopifnot(
  is.finite(calibration_ratio_24),
  calibration_ratio_24 > 0
)

cat(
  "\nCalibration mean error-to-scale ratio:",
  round(calibration_ratio_24, 4),
  "\n"
)


# ------------------------------------------------------------
# 3. CALCULATE PITCH-LEVEL EXCESS ERRORS
# ------------------------------------------------------------

pitcher_error_data_24 <- adaptive_scored_24 %>%
  mutate(
    expected_error_in =
      predicted_scale_in * calibration_ratio_24,
    
    excess_error_in =
      location_error_in - expected_error_in,
    
    normalized_error =
      location_error_in / expected_error_in
  )

stopifnot(
  all(is.finite(pitcher_error_data_24$excess_error_in)),
  all(pitcher_error_data_24$expected_error_in > 0)
)


# ------------------------------------------------------------
# 4. CALCULATE PITCHER SCORES BY PERIOD
# ------------------------------------------------------------

pitcher_period_scores_24 <- pitcher_error_data_24 %>%
  group_by(period, pitcher) %>%
  summarise(
    pitches = n(),
    
    games = n_distinct(game_pk),
    
    observed_mae_in = mean(
      location_error_in
    ),
    
    expected_mae_in = mean(
      expected_error_in
    ),
    
    excess_error_in = mean(
      excess_error_in
    ),
    
    observed_to_expected = sum(
      location_error_in
    ) / sum(expected_error_in),
    
    .groups = "drop"
  ) %>%
  arrange(period, desc(excess_error_in))

cat("\nPITCHER SCORE SUMMARY\n")

pitcher_period_scores_24 %>%
  group_by(period) %>%
  summarise(
    pitchers = n(),
    pitchers_50plus = sum(pitches >= 50),
    pitchers_100plus = sum(pitches >= 100),
    .groups = "drop"
  ) %>%
  print(width = Inf)


# ------------------------------------------------------------
# 5. TOP EXPLORATORY PITCHER SCORES
# ------------------------------------------------------------

# Require at least 50 pitches in each evaluated period
# for this exploratory ranking.
#
# This is only a minimum reporting threshold.
# It does not guarantee score reliability.

top_pitchers_24 <- pitcher_period_scores_24 %>%
  filter(pitches >= 50) %>%
  group_by(period) %>%
  slice_max(
    order_by = excess_error_in,
    n = 10,
    with_ties = FALSE
  ) %>%
  ungroup() %>%
  arrange(period, desc(excess_error_in))

cat("\nTOP EXPLORATORY PITCHERS\n")

print(
  top_pitchers_24,
  n = Inf,
  width = Inf
)


# ------------------------------------------------------------
# 6. COMPARE PITCHERS ACROSS PERIODS
# ------------------------------------------------------------

# Require at least 25 pitches in BOTH periods.
#
# This allows an initial repeatability check without
# requiring every pitcher to throw 50+ pitches
# in each relatively short period.

repeatability_data_24 <- pitcher_period_scores_24 %>%
  filter(pitches >= 25) %>%
  select(
    period,
    pitcher,
    pitches,
    excess_error_in
  ) %>%
  pivot_wider(
    names_from = period,
    values_from = c(
      pitches,
      excess_error_in
    ),
    names_sep = "_"
  )

april_score_col <- "excess_error_in_April 26-30"
may_score_col <- "excess_error_in_May 15-21"

stopifnot(
  all(c(
    april_score_col,
    may_score_col
  ) %in% names(repeatability_data_24))
)

repeatability_data_24 <- repeatability_data_24 %>%
  filter(
    !is.na(.data[[april_score_col]]),
    !is.na(.data[[may_score_col]])
  )

cat(
  "\nPitchers eligible for repeatability comparison:",
  nrow(repeatability_data_24),
  "\n"
)

if (nrow(repeatability_data_24) >= 3) {
  
  repeatability_24 <- tibble(
    pitchers = nrow(repeatability_data_24),
    
    pearson_correlation = cor(
      repeatability_data_24[[april_score_col]],
      repeatability_data_24[[may_score_col]],
      method = "pearson"
    ),
    
    spearman_correlation = cor(
      repeatability_data_24[[april_score_col]],
      repeatability_data_24[[may_score_col]],
      method = "spearman"
    )
  )
  
  cat("\nPITCHER SCORE REPEATABILITY\n")
  
  print(
    repeatability_24,
    width = Inf
  )
  
} else {
  
  repeatability_24 <- tibble(
    pitchers = nrow(repeatability_data_24),
    pearson_correlation = NA_real_,
    spearman_correlation = NA_real_
  )
  
  message(
    "Insufficient overlapping pitchers for ",
    "a repeatability estimate."
  )
}


# ------------------------------------------------------------
# 7. CHECK OVERALL EXPECTED VS OBSERVED ERROR
# ------------------------------------------------------------

# Before interpreting pitcher-specific residuals,
# verify that expected errors are reasonably aligned
# with observed errors across each evaluation period.

overall_error_check_24 <- pitcher_error_data_24 %>%
  group_by(period) %>%
  summarise(
    pitches = n(),
    
    observed_mae_in = mean(
      location_error_in
    ),
    
    expected_mae_in = mean(
      expected_error_in
    ),
    
    mean_excess_error_in = mean(
      excess_error_in
    ),
    
    .groups = "drop"
  )

cat("\nOVERALL OBSERVED VS EXPECTED ERROR\n")

print(
  overall_error_check_24,
  width = Inf
)


# ------------------------------------------------------------
# 8. SAVE RESULTS
# ------------------------------------------------------------

saveRDS(
  list(
    calibration_ratio = calibration_ratio_24,
    
    overall_error_check = overall_error_check_24,
    
    pitcher_period_scores = pitcher_period_scores_24,
    
    top_pitchers = top_pitchers_24,
    
    repeatability = repeatability_24,
    
    repeatability_data = repeatability_data_24
  ),
  
  "data/processed/pitcher_unpredictability_results.rds"
)

cat("\nFile 24 completed successfully.\n")



# ------------------------------------------------------------
# 9. REPEATABILITY SENSITIVITY ANALYSIS
# ------------------------------------------------------------

library(tidyverse)

# Compare April and May scores with pitch and game counts
repeatability_wide_24 <- pitcher_period_scores_24 %>%
  select(
    pitcher,
    period,
    pitches,
    games,
    excess_error_in
  ) %>%
  pivot_wider(
    names_from = period,
    values_from = c(
      pitches,
      games,
      excess_error_in
    ),
    names_sep = "_"
  ) %>%
  filter(
    !is.na(`excess_error_in_April 26-30`),
    !is.na(`excess_error_in_May 15-21`)
  )

# Test increasingly strict sample requirements
thresholds_24 <- tibble(
  scenario = c(
    "25 pitches, 1 game",
    "25 pitches, 2 games",
    "50 pitches, 1 game",
    "50 pitches, 2 games"
  ),
  min_pitches = c(25, 25, 50, 50),
  min_games = c(1, 2, 1, 2)
)

repeatability_sensitivity_24 <- thresholds_24 %>%
  mutate(
    results = map2(
      min_pitches,
      min_games,
      function(min_pitches, min_games) {
        
        eligible <- repeatability_wide_24 %>%
          filter(
            `pitches_April 26-30` >= min_pitches,
            `pitches_May 15-21` >= min_pitches,
            `games_April 26-30` >= min_games,
            `games_May 15-21` >= min_games
          )
        
        tibble(
          pitchers = nrow(eligible),
          
          pearson = if (nrow(eligible) >= 3) {
            cor(
              eligible$`excess_error_in_April 26-30`,
              eligible$`excess_error_in_May 15-21`,
              method = "pearson"
            )
          } else {
            NA_real_
          },
          
          spearman = if (nrow(eligible) >= 3) {
            cor(
              eligible$`excess_error_in_April 26-30`,
              eligible$`excess_error_in_May 15-21`,
              method = "spearman"
            )
          } else {
            NA_real_
          }
        )
      }
    )
  ) %>%
  unnest(results) %>%
  select(scenario, pitchers, pearson, spearman)

print(
  repeatability_sensitivity_24,
  n = Inf,
  width = Inf
)





# ------------------------------------------------------------
# 10. BOOTSTRAP REPEATABILITY CORRELATION
# ------------------------------------------------------------

set.seed(2025)

# Use the 25-pitch, 1-game sample (226 pitchers)
repeatability_sample <- repeatability_wide_24 %>%
  filter(
    `pitches_April 26-30` >= 25,
    `pitches_May 15-21` >= 25
  )

april_scores <- repeatability_sample$`excess_error_in_April 26-30`
may_scores <- repeatability_sample$`excess_error_in_May 15-21`

observed_pearson <- cor(
  april_scores,
  may_scores,
  method = "pearson"
)

# Resample matched pitcher pairs
bootstrap_correlations <- replicate(2000, {
  
  idx <- sample.int(
    length(april_scores),
    replace = TRUE
  )
  
  cor(
    april_scores[idx],
    may_scores[idx],
    method = "pearson"
  )
})

correlation_ci <- quantile(
  bootstrap_correlations,
  c(0.025, 0.975),
  na.rm = TRUE
)

cat(
  "\nObserved Pearson correlation:",
  observed_pearson,
  "\n"
)

cat(
  "95% bootstrap confidence interval:",
  correlation_ci,
  "\n"
)