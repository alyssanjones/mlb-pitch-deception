
# ============================================================
# 22_probabilistic_location_model.R
# MLB Pitcher Deception Research
#
# Purpose:
# Predict final pitch location using release and spin features,
# then construct and evaluate 90% conformal prediction regions.
#
# Models:
# 1. Horizontal location GAM (plate_x)
# 2. Vertical location GAM (plate_z)
#
# IMPORTANT:
# Public Statcast release and spin variables may be estimated
# retrospectively. This is a release-information benchmark,
# not a validated model of batter perception.
# ============================================================


# ------------------------------------------------------------
# 1. LOAD PACKAGES
# ------------------------------------------------------------

library(tidyverse)
library(mgcv)

dir.create(
  "data/processed",
  recursive = TRUE,
  showWarnings = FALSE
)


# ------------------------------------------------------------
# 2. LOAD APRIL AND MAY DATA
# ------------------------------------------------------------

april_raw <- readRDS(
  "data/statcast_april_2025.rds"
)

# Load May 15-21 from the seven daily files.
may_dates <- as.character(seq(
  as.Date("2025-05-15"),
  as.Date("2025-05-21"),
  by = "day"
))

may_files <- file.path(
  "data/may_daily",
  paste0(may_dates, ".rds")
)

stopifnot(
  all(file.exists(may_files))
)

may_raw <- purrr::map_dfr(
  may_files,
  readRDS
)

# Check that May data contains the expected dates.
stopifnot(
  min(as.Date(may_raw$game_date)) ==
    as.Date("2025-05-15"),
  
  max(as.Date(may_raw$game_date)) ==
    as.Date("2025-05-21")
)


# ------------------------------------------------------------
# 3. PREPARE RELEASE + SPIN FEATURES
# ------------------------------------------------------------

# Predictors contain release measurements and game context.
#
# Excluded:
# - Reconstructed decision-point coordinates
# - Full-flight velocity and acceleration coefficients
# - Final pitch movement
# - Final plate location as a predictor
#
# Final plate location remains the outcome being predicted.

predictor_vars_22 <- c(
  "release_pos_x",
  "release_pos_y",
  "release_pos_z",
  "release_speed",
  "release_spin_rate",
  "spin_axis",
  "balls",
  "strikes",
  "stand",
  "p_throws"
)

required_vars_22 <- c(
  predictor_vars_22,
  "plate_x",
  "plate_z",
  "game_date",
  "game_type"
)

prepare_location_data_22 <- function(data) {
  
  stopifnot(
    all(required_vars_22 %in% names(data))
  )
  
  data %>%
    filter(
      game_type == "R",
      
      if_all(
        all_of(required_vars_22),
        ~ !is.na(.x)
      ),
      
      stand %in% c("L", "R"),
      p_throws %in% c("L", "R"),
      
      release_spin_rate >= 0,
      spin_axis >= 0,
      spin_axis <= 360
    ) %>%
    mutate(
      game_date = as.Date(game_date),
      
      stand = factor(
        stand,
        levels = c("L", "R")
      ),
      
      p_throws = factor(
        p_throws,
        levels = c("L", "R")
      ),
      
      # Represent the circular spin-axis measurement
      # without a discontinuity between 0 and 360 degrees.
      spin_radians = spin_axis * pi / 180,
      
      spin_rate_scaled = release_spin_rate / 2500,
      
      spin_horizontal =
        spin_rate_scaled * sin(spin_radians),
      
      spin_vertical =
        spin_rate_scaled * cos(spin_radians)
    )
}


# ------------------------------------------------------------
# 4. PREPARE APRIL AND MAY DATASETS
# ------------------------------------------------------------

april_data_22 <- prepare_location_data_22(
  april_raw
)

may_data_22 <- prepare_location_data_22(
  may_raw
)


# ------------------------------------------------------------
# 5. CHRONOLOGICAL DATA SPLITS
# ------------------------------------------------------------

# Training: April 1-20
# Calibration: April 21-25
# Development check: April 26-30
# Later evaluation: May 15-21

train_data_22 <- april_data_22 %>%
  filter(
    game_date >= as.Date("2025-04-01"),
    game_date <= as.Date("2025-04-20")
  )

calibration_data_22 <- april_data_22 %>%
  filter(
    game_date >= as.Date("2025-04-21"),
    game_date <= as.Date("2025-04-25")
  )

development_data_22 <- april_data_22 %>%
  filter(
    game_date >= as.Date("2025-04-26"),
    game_date <= as.Date("2025-04-30")
  )

evaluation_data_22 <- may_data_22 %>%
  filter(
    game_date >= as.Date("2025-05-15"),
    game_date <= as.Date("2025-05-21")
  )

sample_summary_22 <- tibble(
  dataset = c(
    "Training",
    "Calibration",
    "Development check",
    "May evaluation"
  ),
  
  pitches = c(
    nrow(train_data_22),
    nrow(calibration_data_22),
    nrow(development_data_22),
    nrow(evaluation_data_22)
  )
)

cat("\nDATASET SUMMARY\n")

print(
  sample_summary_22,
  width = Inf
)

stopifnot(
  all(sample_summary_22$pitches > 0)
)


# ------------------------------------------------------------
# 6. FIT HORIZONTAL AND VERTICAL LOCATION GAMS
# ------------------------------------------------------------

# Both GAMs use the same input variables.
# The response differs:
#
# Horizontal GAM -> plate_x
# Vertical GAM   -> plate_z
#
# Their predictions form the estimated plate-crossing point.

location_terms_22 <- paste(
  "balls + strikes + stand + p_throws",
  "+ s(release_pos_x, k = 8)",
  "+ s(release_pos_y, k = 8)",
  "+ s(release_pos_z, k = 8)",
  "+ s(release_speed, k = 8)",
  "+ s(spin_rate_scaled, k = 8)",
  "+ s(spin_horizontal, k = 8)",
  "+ s(spin_vertical, k = 8)"
)

horizontal_formula_22 <- as.formula(
  paste(
    "plate_x ~",
    location_terms_22
  )
)

vertical_formula_22 <- as.formula(
  paste(
    "plate_z ~",
    location_terms_22
  )
)

location_gam_x_22 <- mgcv::gam(
  formula = horizontal_formula_22,
  data = train_data_22,
  method = "REML"
)

location_gam_z_22 <- mgcv::gam(
  formula = vertical_formula_22,
  data = train_data_22,
  method = "REML"
)


# ------------------------------------------------------------
# 7. PREDICT FINAL PITCH LOCATION
# ------------------------------------------------------------

predict_locations_22 <- function(data) {
  
  data %>%
    mutate(
      predicted_x = as.numeric(
        predict(
          location_gam_x_22,
          newdata = data,
          type = "response"
        )
      ),
      
      predicted_z = as.numeric(
        predict(
          location_gam_z_22,
          newdata = data,
          type = "response"
        )
      ),
      
      horizontal_error_in =
        12 * abs(plate_x - predicted_x),
      
      vertical_error_in =
        12 * abs(plate_z - predicted_z),
      
      location_error_in = 12 * sqrt(
        (plate_x - predicted_x)^2 +
          (plate_z - predicted_z)^2
      )
    )
}


# ------------------------------------------------------------
# 8. PREDICT EACH EVALUATION PERIOD
# ------------------------------------------------------------

calibration_pred_22 <- predict_locations_22(
  calibration_data_22
)

development_pred_22 <- predict_locations_22(
  development_data_22
)

evaluation_pred_22 <- predict_locations_22(
  evaluation_data_22
)

# Make sure all predictions and errors are finite.
stopifnot(
  all(is.finite(calibration_pred_22$location_error_in)),
  all(is.finite(development_pred_22$location_error_in)),
  all(is.finite(evaluation_pred_22$location_error_in))
)


# ------------------------------------------------------------
# 9. CALIBRATE A 90% CONFORMAL PREDICTION REGION
# ------------------------------------------------------------

# Split conformal procedure:
#
# 1. Train the location models on April 1-20.
# 2. Calculate errors on April 21-25.
# 3. Select the conformal quantile from calibration errors.
# 4. Test whether the region covers the actual pitch location
#    on later observations.
#
# The region is a circle centered at the predicted (x, z).
# Its radius is expressed in inches.
#
# Exchangeability is needed for the usual marginal coverage
# guarantee. Chronologically ordered baseball data may not
# fully meet that assumption.

alpha_22 <- 0.10

calibration_errors_22 <- sort(
  calibration_pred_22$location_error_in
)

n_cal_22 <- length(
  calibration_errors_22
)

quantile_index_22 <- ceiling(
  (n_cal_22 + 1) * (1 - alpha_22)
)

if (quantile_index_22 > n_cal_22) {
  
  prediction_radius_in_22 <- Inf
  
} else {
  
  prediction_radius_in_22 <-
    calibration_errors_22[quantile_index_22]
}

cat(
  "\n90% conformal prediction radius:",
  round(prediction_radius_in_22, 3),
  "inches\n"
)


# ------------------------------------------------------------
# 10. APPLY THE PREDICTION REGION
# ------------------------------------------------------------

evaluate_regions_22 <- function(
    data,
    period_label
) {
  
  data %>%
    mutate(
      period = period_label,
      
      prediction_radius_in =
        prediction_radius_in_22,
      
      within_region =
        location_error_in <= prediction_radius_in_22
    )
}

development_scored_22 <- evaluate_regions_22(
  development_pred_22,
  "April 26-30"
)

evaluation_scored_22 <- evaluate_regions_22(
  evaluation_pred_22,
  "May 15-21"
)

all_scored_22 <- bind_rows(
  development_scored_22,
  evaluation_scored_22
)


# ------------------------------------------------------------
# 11. OVERALL LOCATION ACCURACY AND COVERAGE
# ------------------------------------------------------------

location_results_22 <- all_scored_22 %>%
  group_by(period) %>%
  summarise(
    pitches = n(),
    
    horizontal_mae_in = mean(
      horizontal_error_in
    ),
    
    vertical_mae_in = mean(
      vertical_error_in
    ),
    
    location_mae_in = mean(
      location_error_in
    ),
    
    location_rmse_in = sqrt(
      mean(location_error_in^2)
    ),
    
    prediction_radius_in = first(
      prediction_radius_in
    ),
    
    coverage = mean(
      within_region
    ),
    
    .groups = "drop"
  )

cat("\nLOCATION PREDICTION RESULTS\n")

print(
  location_results_22,
  n = Inf,
  width = Inf
)


# ------------------------------------------------------------
# 12. COVERAGE BY PITCHER HANDEDNESS
# ------------------------------------------------------------

coverage_by_hand_22 <- all_scored_22 %>%
  group_by(
    period,
    p_throws
  ) %>%
  summarise(
    pitches = n(),
    
    location_mae_in = mean(
      location_error_in
    ),
    
    coverage = mean(
      within_region
    ),
    
    .groups = "drop"
  )

cat("\nCOVERAGE BY PITCHER HANDEDNESS\n")

print(
  coverage_by_hand_22,
  n = Inf,
  width = Inf
)


# ------------------------------------------------------------
# 13. SAVE RESULTS
# ------------------------------------------------------------

saveRDS(
  list(
    model_x = location_gam_x_22,
    model_z = location_gam_z_22,
    
    calibration_radius_in =
      prediction_radius_in_22,
    
    sample_summary = sample_summary_22,
    
    location_results = location_results_22,
    
    coverage_by_hand = coverage_by_hand_22
  ),
  
  file = paste0(
    "data/processed/",
    "probabilistic_location_model.rds"
  )
)

cat("\nFile 22 completed successfully.\n")






# ------------------------------------------------------------
# 14. COVERAGE BY PITCH TYPE
# ------------------------------------------------------------

pitch_type_coverage_22 <- all_scored_22 %>%
  filter(!is.na(pitch_type)) %>%
  group_by(period, pitch_type) %>%
  summarise(
    pitches = n(),
    
    location_mae_in = mean(
      location_error_in
    ),
    
    coverage = mean(
      within_region
    ),
    
    .groups = "drop"
  ) %>%
  filter(pitches >= 200) %>%
  arrange(period, coverage)

cat("\nPREDICTION REGION COVERAGE BY PITCH TYPE\n")

print(
  pitch_type_coverage_22,
  n = Inf,
  width = Inf
)








# ------------------------------------------------------------
# 15. LOCATION ERROR DISTRIBUTION BY PITCH TYPE
# ------------------------------------------------------------

pitch_type_errors_22 <- all_scored_22 %>%
  filter(
    period == "May 15-21",
    !is.na(pitch_type)
  ) %>%
  group_by(pitch_type) %>%
  summarise(
    pitches = n(),
    
    mean_error_in = mean(location_error_in),
    
    median_error_in = median(location_error_in),
    
    p75_error_in = quantile(
      location_error_in, 0.75
    ),
    
    p90_error_in = quantile(
      location_error_in, 0.90
    ),
    
    p95_error_in = quantile(
      location_error_in, 0.95
    ),
    
    .groups = "drop"
  ) %>%
  filter(pitches >= 200) %>%
  arrange(desc(p90_error_in))

print(
  pitch_type_errors_22,
  n = Inf,
  width = Inf
)
