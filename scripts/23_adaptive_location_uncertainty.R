
# ============================================================
# 23_adaptive_location_uncertainty.R
# MLB Pitcher Deception Research
#
# Purpose:
# Estimate pitch-specific final-location uncertainty using
# release and spin characteristics.
#
# Compare:
# 1. Fixed-radius split conformal prediction (File 22)
# 2. Adaptive split conformal prediction
#
# Training:
#   April 1-20, 2025
#
# Calibration:
#   April 21-25, 2025
#
# Evaluation:
#   April 26-30 and May 15-21, 2025
#
# IMPORTANT:
# This estimates uncertainty from release-level Statcast
# information. It is not yet a validated decision-point
# deception score or a model of batter perception.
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
# 2. VERIFY FILE 22 OBJECTS
# ------------------------------------------------------------

# File 22 must be run first.
# Reusing its data and models ensures both conformal
# approaches use identical pitches and location predictions.

required_objects_23 <- c(
  "train_data_22",
  "calibration_pred_22",
  "all_scored_22",
  "location_gam_x_22",
  "location_gam_z_22",
  "location_terms_22",
  "prediction_radius_in_22"
)

missing_objects_23 <- required_objects_23[
  !vapply(
    required_objects_23,
    exists,
    logical(1),
    envir = .GlobalEnv
  )
]

if (length(missing_objects_23) > 0) {
  stop(
    "Missing File 22 objects: ",
    paste(missing_objects_23, collapse = ", "),
    "\nRun File 22 before File 23."
  )
}

stopifnot(
  is.finite(prediction_radius_in_22),
  prediction_radius_in_22 > 0
)


# ------------------------------------------------------------
# 3. DEFINE CHRONOLOGICAL OUT-OF-FOLD PERIODS
# ------------------------------------------------------------

# Each fold is predicted using a location model fitted
# strictly on earlier pitches.
#
# The out-of-fold errors will train the uncertainty model.
# This avoids using in-sample residuals from the final
# location GAMs.

folds_23 <- tibble(
  fold = 1:3,
  
  train_end = as.Date(c(
    "2025-04-06",
    "2025-04-10",
    "2025-04-15"
  )),
  
  validation_start = as.Date(c(
    "2025-04-07",
    "2025-04-11",
    "2025-04-16"
  )),
  
  validation_end = as.Date(c(
    "2025-04-10",
    "2025-04-15",
    "2025-04-20"
  ))
)


# ------------------------------------------------------------
# 4. GENERATE CHRONOLOGICAL OUT-OF-FOLD ERRORS
# ------------------------------------------------------------

make_oof_predictions_23 <- function(
    train_end,
    validation_start,
    validation_end,
    fold_id
) {
  
  fold_train <- train_data_22 %>%
    filter(game_date <= train_end)
  
  fold_validation <- train_data_22 %>%
    filter(
      game_date >= validation_start,
      game_date <= validation_end
    )
  
  if (
    nrow(fold_train) == 0 ||
    nrow(fold_validation) == 0
  ) {
    stop("Insufficient data for fold ", fold_id)
  }
  
  # Refit location GAMs on earlier pitches only.
  # The specifications match File 22.
  
  fold_model_x <- mgcv::gam(
    formula = formula(location_gam_x_22),
    data = fold_train,
    method = "REML"
  )
  
  fold_model_z <- mgcv::gam(
    formula = formula(location_gam_z_22),
    data = fold_train,
    method = "REML"
  )
  
  # The fold-validation outcomes are NOT used to fit
  # the location models.
  
  fold_validation %>%
    mutate(
      fold = fold_id,
      
      predicted_x = as.numeric(
        predict(
          fold_model_x,
          newdata = fold_validation,
          type = "response"
        )
      ),
      
      predicted_z = as.numeric(
        predict(
          fold_model_z,
          newdata = fold_validation,
          type = "response"
        )
      ),
      
      location_error_in = 12 * sqrt(
        (plate_x - predicted_x)^2 +
          (plate_z - predicted_z)^2
      )
    )
}


# Generate errors for each chronological fold.

oof_predictions_23 <- purrr::pmap_dfr(
  folds_23,
  function(
    fold,
    train_end,
    validation_start,
    validation_end
  ) {
    
    make_oof_predictions_23(
      train_end = train_end,
      validation_start = validation_start,
      validation_end = validation_end,
      fold_id = fold
    )
  }
)

stopifnot(
  nrow(oof_predictions_23) > 0,
  all(is.finite(oof_predictions_23$location_error_in))
)


# ------------------------------------------------------------
# 5. INSPECT OUT-OF-FOLD ERRORS
# ------------------------------------------------------------

oof_summary_23 <- oof_predictions_23 %>%
  group_by(fold) %>%
  summarise(
    pitches = n(),
    
    mean_error_in = mean(location_error_in),
    
    median_error_in = median(location_error_in),
    
    p90_error_in = as.numeric(
      quantile(location_error_in, 0.90)
    ),
    
    .groups = "drop"
  )

cat("\nCHRONOLOGICAL OUT-OF-FOLD ERRORS\n")

print(
  oof_summary_23,
  n = Inf,
  width = Inf
)


# ------------------------------------------------------------
# 6. FIT THE UNCERTAINTY MODEL
# ------------------------------------------------------------

# Predict the typical magnitude of location error.
#
# Only release/context/spin predictors are used.
#
# We model log(1 + error) to reduce the influence
# of unusually large errors.
#
# The actual location error is the TRAINING TARGET,
# not a predictor available when scoring new pitches.

uncertainty_training_23 <- oof_predictions_23 %>%
  mutate(
    log_error_in = log1p(location_error_in)
  )

uncertainty_formula_23 <- as.formula(
  paste(
    "log_error_in ~",
    location_terms_22
  )
)

uncertainty_gam_23 <- mgcv::gam(
  formula = uncertainty_formula_23,
  data = uncertainty_training_23,
  method = "REML"
)


# ------------------------------------------------------------
# 7. PREDICT PITCH-SPECIFIC UNCERTAINTY SCALES
# ------------------------------------------------------------

predict_scale_23 <- function(data) {
  
  # Model output is on the log(1 + error) scale.
  log_predictions <- as.numeric(
    predict(
      uncertainty_gam_23,
      newdata = data,
      type = "response"
    )
  )
  
  # Convert back to inches.
  #
  # This is a positive error-scale estimate, not
  # necessarily the conditional mean error.
  #
  # A small positive floor prevents division by zero.
  
  pmax(
    expm1(log_predictions),
    0.1
  )
}


# ------------------------------------------------------------
# 8. CALIBRATE ADAPTIVE PREDICTION REGIONS
# ------------------------------------------------------------

# Conformal score:
#
# observed location error / predicted error scale
#
# A relatively unpredictable pitch should have a
# larger predicted scale and therefore a wider region.
#
# Calibration data were not used to fit either the
# location models or the uncertainty GAM.

calibration_adaptive_23 <- calibration_pred_22 %>%
  mutate(
    predicted_scale_in = predict_scale_23(
      calibration_pred_22
    ),
    
    conformal_score =
      location_error_in / predicted_scale_in
  )

stopifnot(
  all(is.finite(
    calibration_adaptive_23$conformal_score
  )),
  
  all(
    calibration_adaptive_23$predicted_scale_in > 0
  )
)


# Calculate the finite-sample conformal quantile.

alpha_23 <- 0.10

calibration_scores_23 <- sort(
  calibration_adaptive_23$conformal_score
)

n_cal_23 <- length(calibration_scores_23)

quantile_index_23 <- ceiling(
  (n_cal_23 + 1) * (1 - alpha_23)
)

if (quantile_index_23 > n_cal_23) {
  
  conformal_multiplier_23 <- Inf
  
} else {
  
  conformal_multiplier_23 <-
    calibration_scores_23[quantile_index_23]
}

cat(
  "\nAdaptive conformal multiplier:",
  round(conformal_multiplier_23, 4),
  "\n"
)


# ------------------------------------------------------------
# 9. APPLY ADAPTIVE REGIONS TO EVALUATION DATA
# ------------------------------------------------------------

# Use the same location predictions and actual pitches
# already evaluated in File 22.
#
# Only the uncertainty radius changes.

adaptive_scored_23 <- all_scored_22 %>%
  mutate(
    predicted_scale_in = predict_scale_23(
      all_scored_22
    ),
    
    adaptive_radius_in =
      predicted_scale_in * conformal_multiplier_23,
    
    fixed_radius_in =
      prediction_radius_in_22,
    
    adaptive_covered =
      location_error_in <= adaptive_radius_in,
    
    fixed_covered =
      location_error_in <= fixed_radius_in
  )

stopifnot(
  all(is.finite(
    adaptive_scored_23$adaptive_radius_in
  )),
  
  all(adaptive_scored_23$adaptive_radius_in > 0)
)


# ------------------------------------------------------------
# 10. COMPARE FIXED AND ADAPTIVE REGIONS
# ------------------------------------------------------------

# Evaluate both methods on identical pitches.
#
# Coverage:
# Fraction of actual plate locations inside the region.
#
# Mean radius:
# Smaller is preferable if coverage remains adequate.
#
# Mean area:
# Area of the circular prediction region in square inches.
# This captures the fact that area grows with radius squared.

region_comparison_23 <- adaptive_scored_23 %>%
  group_by(period) %>%
  summarise(
    pitches = n(),
    
    fixed_coverage = mean(
      fixed_covered
    ),
    
    adaptive_coverage = mean(
      adaptive_covered
    ),
    
    fixed_mean_radius_in = mean(
      fixed_radius_in
    ),
    
    adaptive_mean_radius_in = mean(
      adaptive_radius_in
    ),
    
    fixed_mean_area_sq_in = mean(
      pi * fixed_radius_in^2
    ),
    
    adaptive_mean_area_sq_in = mean(
      pi * adaptive_radius_in^2
    ),
    
    .groups = "drop"
  ) %>%
  mutate(
    radius_reduction_pct = 100 * (
      fixed_mean_radius_in -
        adaptive_mean_radius_in
    ) / fixed_mean_radius_in,
    
    area_reduction_pct = 100 * (
      fixed_mean_area_sq_in -
        adaptive_mean_area_sq_in
    ) / fixed_mean_area_sq_in
  )

cat("\nFIXED VS ADAPTIVE CONFORMAL REGIONS\n")

print(
  region_comparison_23,
  n = Inf,
  width = Inf
)


# ------------------------------------------------------------
# 11. CHECK COVERAGE BY THROWING HAND
# ------------------------------------------------------------

coverage_by_hand_23 <- adaptive_scored_23 %>%
  group_by(
    period,
    p_throws
  ) %>%
  summarise(
    pitches = n(),
    
    fixed_coverage = mean(
      fixed_covered
    ),
    
    adaptive_coverage = mean(
      adaptive_covered
    ),
    
    mean_adaptive_radius_in = mean(
      adaptive_radius_in
    ),
    
    .groups = "drop"
  )

cat("\nCOVERAGE BY THROWING HAND\n")

print(
  coverage_by_hand_23,
  n = Inf,
  width = Inf
)


# ------------------------------------------------------------
# 12. CHECK COVERAGE BY PITCH TYPE
# ------------------------------------------------------------

# Pitch type is used only for evaluation here.
# The uncertainty model does not use pitch_type.

coverage_by_pitch_23 <- adaptive_scored_23 %>%
  filter(!is.na(pitch_type)) %>%
  group_by(
    period,
    pitch_type
  ) %>%
  summarise(
    pitches = n(),
    
    fixed_coverage = mean(
      fixed_covered
    ),
    
    adaptive_coverage = mean(
      adaptive_covered
    ),
    
    mean_adaptive_radius_in = mean(
      adaptive_radius_in
    ),
    
    .groups = "drop"
  ) %>%
  filter(pitches >= 200) %>%
  arrange(period, adaptive_coverage)

cat("\nCOVERAGE BY PITCH TYPE\n")

print(
  coverage_by_pitch_23,
  n = Inf,
  width = Inf
)


# ------------------------------------------------------------
# 13. CHECK WHETHER REGION SIZE IS INFORMATIVE
# ------------------------------------------------------------

# Divide pitches into five groups based on their
# predicted uncertainty scale.
#
# If the uncertainty model is useful, pitches assigned
# larger scales should generally have larger observed
# prediction errors.
#
# This diagnostic uses evaluation outcomes only
# after the predictions have been generated.

uncertainty_diagnostic_23 <- adaptive_scored_23 %>%
  group_by(period) %>%
  mutate(
    scale_quintile = ntile(
      predicted_scale_in,
      5
    )
  ) %>%
  group_by(
    period,
    scale_quintile
  ) %>%
  summarise(
    pitches = n(),
    
    mean_predicted_scale_in = mean(
      predicted_scale_in
    ),
    
    mean_actual_error_in = mean(
      location_error_in
    ),
    
    mean_adaptive_radius_in = mean(
      adaptive_radius_in
    ),
    
    adaptive_coverage = mean(
      adaptive_covered
    ),
    
    .groups = "drop"
  )

cat("\nUNCERTAINTY SCALE DIAGNOSTIC\n")

print(
  uncertainty_diagnostic_23,
  n = Inf,
  width = Inf
)


# ------------------------------------------------------------
# 14. SAVE RESULTS
# ------------------------------------------------------------

saveRDS(
  list(
    model = uncertainty_gam_23,
    
    oof_summary = oof_summary_23,
    
    conformal_multiplier =
      conformal_multiplier_23,
    
    region_comparison =
      region_comparison_23,
    
    coverage_by_hand =
      coverage_by_hand_23,
    
    coverage_by_pitch =
      coverage_by_pitch_23,
    
    uncertainty_diagnostic =
      uncertainty_diagnostic_23
  ),
  
  "data/processed/adaptive_location_uncertainty.rds"
)

# Save pitch-level results separately for later
# diagnostics and research figures.

saveRDS(
  adaptive_scored_23,
  "data/processed/adaptive_location_pitch_scores.rds"
)

cat("\nFile 23 completed successfully.\n")
