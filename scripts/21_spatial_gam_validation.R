# ============================================================
# 21_spatial_gam_validation.R
# MLB Pitcher Deception Research
#
# Purpose:
# Evaluate the frozen additive and spatial-interaction
# GAMs on a new chronological holdout period.
#
# Evaluation dates: May 15-21, 2025
#
# Part A: Download and validate Statcast data
# ============================================================

library(tidyverse)
library(baseballr)

# ------------------------------------------------------------
# 1. DEFINE VALIDATION DATES
# ------------------------------------------------------------

validation_dates <- as.character(seq(
  as.Date("2025-05-15"),
  as.Date("2025-05-21"),
  by = "day"
))

dir.create(
  "data/may_daily",
  recursive = TRUE,
  showWarnings = FALSE
)


# ------------------------------------------------------------
# 2. DOWNLOAD EACH DAY SEPARATELY
# ------------------------------------------------------------

# Daily downloads help avoid large-query truncation.
# Existing files are reused rather than downloaded again.

for (date in validation_dates) {
  
  file_path <- file.path(
    "data/may_daily",
    paste0(date, ".rds")
  )
  
  if (file.exists(file_path)) {
    message("Already downloaded: ", date)
    next
  }
  
  message("Downloading: ", date)
  
  daily_data <- baseballr::statcast_search(
    start_date = date,
    end_date = date
  ) %>%
    filter(game_type == "R")
  
  # Check that the download contains records for this date.
  if (
    nrow(daily_data) == 0 ||
    any(is.na(daily_data$game_date)) ||
    any(as.character(as.Date(daily_data$game_date)) != date)
  ) {
    stop("Download validation failed for ", date)
  }
  
  saveRDS(daily_data, file_path)
  
  message(
    "Saved ", nrow(daily_data),
    " pitches for ", date
  )
}


# ------------------------------------------------------------
# 3. COMBINE VALIDATION DATA
# ------------------------------------------------------------

may_week3_raw <- purrr::map_dfr(
  validation_dates,
  function(date) {
    
    file_path <- file.path(
      "data/may_daily",
      paste0(date, ".rds")
    )
    
    readRDS(file_path)
  }
)

# Keep regular-season pitches only.
may_week3_raw <- may_week3_raw %>%
  filter(game_type == "R")


# ------------------------------------------------------------
# 4. VALIDATE DOWNLOADED DATA
# ------------------------------------------------------------

may_week3_summary <- may_week3_raw %>%
  summarise(
    total_pitches = n(),
    games = n_distinct(game_pk),
    pitchers = n_distinct(pitcher),
    first_date = min(as.Date(game_date)),
    last_date = max(as.Date(game_date)),
    missing_pitch_ids = sum(
      is.na(game_pk) |
        is.na(at_bat_number) |
        is.na(pitch_number)
    )
  )

cat("\nMAY 15-21 DATA SUMMARY\n")

print(
  may_week3_summary,
  width = Inf
)


# ------------------------------------------------------------
# 5. CHECK FOR DUPLICATE PITCHES
# ------------------------------------------------------------

duplicate_check_week3 <- may_week3_raw %>%
  count(
    game_pk,
    at_bat_number,
    pitch_number
  ) %>%
  filter(n > 1)

cat(
  "\nDuplicate pitch records:",
  nrow(duplicate_check_week3),
  "\n"
)


# ------------------------------------------------------------
# 6. CHECK DAILY COVERAGE
# ------------------------------------------------------------

daily_summary_week3 <- may_week3_raw %>%
  mutate(game_date = as.Date(game_date)) %>%
  group_by(game_date) %>%
  summarise(
    pitches = n(),
    games = n_distinct(game_pk),
    pitchers = n_distinct(pitcher),
    .groups = "drop"
  ) %>%
  arrange(game_date)

cat("\nDAILY COVERAGE\n")

print(
  daily_summary_week3,
  n = Inf,
  width = Inf
)


# ------------------------------------------------------------
# 7. FINAL VALIDATION CHECKS
# ------------------------------------------------------------

stopifnot(
  nrow(duplicate_check_week3) == 0,
  all(!is.na(may_week3_raw$game_pk)),
  all(!is.na(may_week3_raw$at_bat_number)),
  all(!is.na(may_week3_raw$pitch_number)),
  n_distinct(as.Date(may_week3_raw$game_date)) == 7,
  min(as.Date(may_week3_raw$game_date)) ==
    as.Date("2025-05-15"),
  max(as.Date(may_week3_raw$game_date)) ==
    as.Date("2025-05-21")
)

cat("\nMay 15-21 data validation passed.\n")


# ------------------------------------------------------------
# 8. PREPARE MAY 15-21 DATA
# ------------------------------------------------------------

# Use the same complete-case requirements as the
# original April and May evaluation scripts.

stopifnot(
  exists("required_vars"),
  all(required_vars %in% names(may_week3_raw))
)

may_week3_complete <- may_week3_raw %>%
  filter(
    if_all(all_of(required_vars), ~ !is.na(.x))
  )

cat("\nCOMPLETE-CASE SUMMARY\n")
cat("Raw pitches:", nrow(may_week3_raw), "\n")
cat("Complete pitches:", nrow(may_week3_complete), "\n")
cat(
  "Excluded pitches:",
  nrow(may_week3_raw) - nrow(may_week3_complete),
  "\n"
)


# ------------------------------------------------------------
# 9. RECONSTRUCT TRAJECTORIES AND STRIKE-ZONE LABELS
# ------------------------------------------------------------

# Run existing preprocessing scripts in a local environment
# to avoid overwriting earlier analysis objects.

may_week3_evaluation <- local({
  
  trajectory_data <- may_week3_complete
  
  source(
    "scripts/02_trajectory_reconstruction.R",
    local = TRUE
  )
  
  source(
    "scripts/03_strike_zone.R",
    local = TRUE
  )
  
  strike_zone_data
  
})

week3_trajectory_summary <- may_week3_evaluation %>%
  summarise(
    pitches = n(),
    pitchers = n_distinct(pitcher),
    lhp_pitches = sum(p_throws == "L"),
    rhp_pitches = sum(p_throws == "R"),
    strike_rate = mean(strike_overlap),
    x_mae_ft = mean(abs(x_error)),
    z_mae_ft = mean(abs(z_error)),
    flagged_pitches = sum(reconstruction_flag_001)
  )

cat("\nTRAJECTORY VALIDATION\n")

print(week3_trajectory_summary, width = Inf)


# ------------------------------------------------------------
# 10. VERIFY THE FOUR FROZEN MODELS
# ------------------------------------------------------------

required_models <- c(
  "gam_lhp",
  "gam_rhp",
  "gam_spatial_lhp",
  "gam_spatial_rhp"
)

missing_models <- required_models[
  !vapply(
    required_models,
    exists,
    logical(1),
    envir = .GlobalEnv
  )
]

if (length(missing_models) > 0) {
  stop(
    "Missing fitted models: ",
    paste(missing_models, collapse = ", "),
    "\nLoad the existing models before continuing."
  )
}

stopifnot(
  all(may_week3_evaluation$p_throws %in% c("L", "R"))
)


# ------------------------------------------------------------
# 11. GENERATE ADDITIVE AND SPATIAL GAM PREDICTIONS
# ------------------------------------------------------------

# These models were trained using April data.
# Do not refit them on May 15-21.

may_week3_evaluation$separate_prob <- NA_real_
may_week3_evaluation$spatial_prob <- NA_real_

lhp_idx <- which(may_week3_evaluation$p_throws == "L")
rhp_idx <- which(may_week3_evaluation$p_throws == "R")

# Additive GAMs
may_week3_evaluation$separate_prob[lhp_idx] <- as.numeric(
  predict(
    gam_lhp,
    newdata = may_week3_evaluation[lhp_idx, ],
    type = "response"
  )
)

may_week3_evaluation$separate_prob[rhp_idx] <- as.numeric(
  predict(
    gam_rhp,
    newdata = may_week3_evaluation[rhp_idx, ],
    type = "response"
  )
)

# Spatial-interaction GAMs
may_week3_evaluation$spatial_prob[lhp_idx] <- as.numeric(
  predict(
    gam_spatial_lhp,
    newdata = may_week3_evaluation[lhp_idx, ],
    type = "response"
  )
)

may_week3_evaluation$spatial_prob[rhp_idx] <- as.numeric(
  predict(
    gam_spatial_rhp,
    newdata = may_week3_evaluation[rhp_idx, ],
    type = "response"
  )
)

# Check predictions before scoring
stopifnot(
  all(is.finite(may_week3_evaluation$separate_prob)),
  all(is.finite(may_week3_evaluation$spatial_prob)),
  all(dplyr::between(may_week3_evaluation$separate_prob, 0, 1)),
  all(dplyr::between(may_week3_evaluation$spatial_prob, 0, 1))
)


# ------------------------------------------------------------
# 12. OVERALL MODEL COMPARISON
# ------------------------------------------------------------

week3_model_comparison <- may_week3_evaluation %>%
  select(
    strike_overlap,
    separate_prob,
    spatial_prob
  ) %>%
  pivot_longer(
    cols = c(separate_prob, spatial_prob),
    names_to = "model",
    values_to = "predicted"
  ) %>%
  group_by(model) %>%
  summarise(
    pitches = n(),
    
    accuracy = mean(
      (predicted >= 0.5) == strike_overlap
    ),
    
    brier = mean(
      (predicted - strike_overlap)^2
    ),
    
    log_loss = -mean(
      strike_overlap *
        log(pmax(predicted, 1e-15)) +
        (1 - strike_overlap) *
        log(pmax(1 - predicted, 1e-15))
    ),
    
    .groups = "drop"
  ) %>%
  arrange(brier)

cat("\nMAY 15-21 MODEL COMPARISON\n")

print(
  week3_model_comparison,
  n = Inf,
  width = Inf
)


# ------------------------------------------------------------
# 13. PERFORMANCE BY PITCHER HANDEDNESS
# ------------------------------------------------------------

week3_handedness_performance <- may_week3_evaluation %>%
  select(
    p_throws,
    strike_overlap,
    separate_prob,
    spatial_prob
  ) %>%
  pivot_longer(
    cols = c(separate_prob, spatial_prob),
    names_to = "model",
    values_to = "predicted"
  ) %>%
  group_by(p_throws, model) %>%
  summarise(
    pitches = n(),
    
    accuracy = mean(
      (predicted >= 0.5) == strike_overlap
    ),
    
    brier = mean(
      (predicted - strike_overlap)^2
    ),
    
    log_loss = -mean(
      strike_overlap *
        log(pmax(predicted, 1e-15)) +
        (1 - strike_overlap) *
        log(pmax(1 - predicted, 1e-15))
    ),
    
    .groups = "drop"
  ) %>%
  arrange(p_throws, brier)

cat("\nMAY 15-21 PERFORMANCE BY THROWING HAND\n")

print(
  week3_handedness_performance,
  n = Inf,
  width = Inf
)


# ------------------------------------------------------------
# 14. SAVE VALIDATION RESULTS
# ------------------------------------------------------------

dir.create(
  "data/processed",
  recursive = TRUE,
  showWarnings = FALSE
)

saveRDS(
  list(
    trajectory_summary = week3_trajectory_summary,
    model_comparison = week3_model_comparison,
    by_hand = week3_handedness_performance
  ),
  "data/processed/spatial_gam_week3_validation.rds"
)

cat("\nMay 15-21 model validation completed.\n")





# ------------------------------------------------------------
# 15. BOOTSTRAP UNCERTAINTY IN BRIER IMPROVEMENT
# ------------------------------------------------------------

set.seed(2025)

game_errors <- may_week3_evaluation %>%
  group_by(game_pk) %>%
  summarise(
    pitches = n(),
    
    additive_error = sum(
      (separate_prob - strike_overlap)^2
    ),
    
    spatial_error = sum(
      (spatial_prob - strike_overlap)^2
    ),
    
    .groups = "drop"
  )

# Positive values indicate improvement from spatial GAM
observed_improvement <- with(
  game_errors,
  (sum(additive_error) - sum(spatial_error)) /
    sum(pitches)
)

# Resample complete games, keeping all pitches within each game
bootstrap_improvements <- replicate(2000, {
  
  idx <- sample.int(
    nrow(game_errors),
    size = nrow(game_errors),
    replace = TRUE
  )
  
  sampled_games <- game_errors[idx, ]
  
  with(
    sampled_games,
    (sum(additive_error) - sum(spatial_error)) /
      sum(pitches)
  )
})

brier_ci <- quantile(
  bootstrap_improvements,
  probs = c(0.025, 0.975)
)

cat("Brier improvement:", observed_improvement, "\n")
cat("95% bootstrap interval:", brier_ci, "\n")





# ------------------------------------------------------------
# 16. COMPARE MODEL CALIBRATION
# ------------------------------------------------------------

# Compare calibration between the additive and spatial GAMs
# using May 15-21 evaluation data.

calibration_data <- may_week3_evaluation %>%
  select(
    p_throws,
    strike_overlap,
    separate_prob,
    spatial_prob
  ) %>%
  pivot_longer(
    cols = c(separate_prob, spatial_prob),
    names_to = "model",
    values_to = "predicted"
  ) %>%
  mutate(
    model = recode(
      model,
      separate_prob = "Additive GAM",
      spatial_prob = "Spatial GAM"
    ),
    
    probability_bin = cut(
      predicted,
      breaks = seq(0, 1, by = 0.1),
      include.lowest = TRUE
    )
  )


# Calculate calibration within each probability bin
calibration_summary <- calibration_data %>%
  group_by(model, probability_bin) %>%
  summarise(
    pitches = n(),
    predicted_rate = mean(predicted),
    actual_rate = mean(strike_overlap),
    
    absolute_error = abs(
      predicted_rate - actual_rate
    ),
    
    .groups = "drop"
  )


# Calculate expected calibration error (ECE)
# ECE must be calculated before pitches is summed.
calibration_metrics <- calibration_summary %>%
  group_by(model) %>%
  summarise(
    ece = weighted.mean(
      absolute_error,
      pitches
    ),
    
    maximum_calibration_error = max(
      absolute_error
    ),
    
    pitches = sum(pitches),
    
    .groups = "drop"
  )


cat("\nOVERALL CALIBRATION METRICS\n")

print(
  calibration_metrics,
  width = Inf
)

cat("\nCALIBRATION BY PROBABILITY BIN\n")

print(
  calibration_summary,
  n = Inf,
  width = Inf
)


# ------------------------------------------------------------
# 17. CALIBRATION BY PITCHER HANDEDNESS
# ------------------------------------------------------------

# Check whether calibration differs between left-handed
# and right-handed pitchers.

calibration_by_hand <- calibration_data %>%
  group_by(
    p_throws,
    model,
    probability_bin
  ) %>%
  summarise(
    pitches = n(),
    
    predicted_rate = mean(predicted),
    
    actual_rate = mean(strike_overlap),
    
    absolute_error = abs(
      predicted_rate - actual_rate
    ),
    
    .groups = "drop"
  ) %>%
  group_by(
    p_throws,
    model
  ) %>%
  summarise(
    # Calculate weighted error before summing pitches
    ece = weighted.mean(
      absolute_error,
      pitches
    ),
    
    pitches = sum(pitches),
    
    .groups = "drop"
  )


cat("\nCALIBRATION BY PITCHER HANDEDNESS\n")

print(
  calibration_by_hand,
  width = Inf
)





# ------------------------------------------------------------
# 18. INVESTIGATE LEFT-HANDED CALIBRATION
# ------------------------------------------------------------

lhp_calibration_detail <- calibration_data %>%
  filter(p_throws == "L") %>%
  group_by(model, probability_bin) %>%
  summarise(
    pitches = n(),
    predicted_rate = mean(predicted),
    actual_rate = mean(strike_overlap),
    calibration_bias = predicted_rate - actual_rate,
    absolute_error = abs(calibration_bias),
    .groups = "drop"
  ) %>%
  arrange(probability_bin, model)

print(
  lhp_calibration_detail,
  n = Inf,
  width = Inf
)




# ------------------------------------------------------------
# 19. OVERALL CALIBRATION BIAS BY THROWING HAND
# ------------------------------------------------------------

calibration_bias_summary <- calibration_data %>%
  group_by(p_throws, model) %>%
  summarise(
    pitches = n(),
    
    actual_strike_rate = mean(strike_overlap),
    
    mean_predicted_prob = mean(predicted),
    
    calibration_bias =
      mean_predicted_prob - actual_strike_rate,
    
    .groups = "drop"
  ) %>%
  arrange(p_throws, model)

print(
  calibration_bias_summary,
  width = Inf
)