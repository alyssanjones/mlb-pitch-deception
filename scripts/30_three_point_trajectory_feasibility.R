
# ============================================================
# 30_three_point_trajectory_feasibility.R
# MLB Pitcher Deception Research
#
# Purpose:
# Compare two-point constant-velocity extrapolation against
# three-point constant-acceleration extrapolation.
#
# Both methods use identical pitches and shared simulated
# measurement errors at their common observation times.
#
# IMPORTANT:
# Observations are reconstructed from full-flight-fitted
# Statcast trajectory parameters. This simulation does not
# establish what a batter could know at the decision point.
# ============================================================


# ------------------------------------------------------------
# 1. LOAD PACKAGES AND VERIFY FILE 29
# ------------------------------------------------------------

library(tidyverse)

set.seed(2025)

dir.create(
  "data/processed",
  recursive = TRUE,
  showWarnings = FALSE
)

stopifnot(
  exists("pilot_29")
)

required_columns_30 <- c(
  "x0", "z0",
  "vx0", "vz0",
  "ax", "az",
  "t_plate", "t_release",
  "plate_x", "plate_z"
)

stopifnot(
  all(required_columns_30 %in% names(pilot_29))
)

# Reuse the EXACT same pitches selected in File 29.
pilot_30 <- pilot_29

cat(
  "\nPilot pitches:",
  nrow(pilot_30),
  "\n"
)

stopifnot(
  nrow(pilot_30) == 500,
  all(is.finite(pilot_30$t_plate))
)


# ------------------------------------------------------------
# 2. DEFINE OBSERVATION TIMES
# ------------------------------------------------------------

# Three simulated measurements:
#
# A: 275 ms before plate crossing
# B: 225 ms before plate crossing
# C: 175 ms before plate crossing
#
# Measurements are separated by 50 ms.
# The extrapolation from C to the plate is 175 ms.

observation_spacing_30 <- 0.050
remaining_flight_30 <- 0.175

pilot_30 <- pilot_30 %>%
  mutate(
    t_a30 = t_plate - 0.275,
    t_b30 = t_plate - 0.225,
    t_c30 = t_plate - 0.175
  )

# Do not use an observation preceding physical release.
#
# If any pitches violate this requirement, stop rather
# than silently changing the pilot sample.

invalid_times_30 <- pilot_30 %>%
  filter(
    !is.finite(t_a30) |
      t_a30 < t_release |
      t_b30 <= t_a30 |
      t_c30 <= t_b30
  )

if (nrow(invalid_times_30) > 0) {
  stop(
    nrow(invalid_times_30),
    " pitches have invalid pre-decision observation times."
  )
}


# ------------------------------------------------------------
# 3. RECONSTRUCT THREE OBSERVATIONS
# ------------------------------------------------------------

# Positions are generated from the same fitted
# constant-acceleration trajectory used in File 29.
#
# These are synthetic positions, NOT independently
# observed tracking measurements.

pilot_30 <- pilot_30 %>%
  mutate(
    x_a30 = x0 +
      vx0 * t_a30 +
      0.5 * ax * t_a30^2,
    
    z_a30 = z0 +
      vz0 * t_a30 +
      0.5 * az * t_a30^2,
    
    x_b30 = x0 +
      vx0 * t_b30 +
      0.5 * ax * t_b30^2,
    
    z_b30 = z0 +
      vz0 * t_b30 +
      0.5 * az * t_b30^2,
    
    x_c30 = x0 +
      vx0 * t_c30 +
      0.5 * ax * t_c30^2,
    
    z_c30 = z0 +
      vz0 * t_c30 +
      0.5 * az * t_c30^2
  )


# ------------------------------------------------------------
# 4. DEFINE THE PAIRED SIMULATION
# ------------------------------------------------------------

simulate_models_30 <- function(
    data,
    noise_sd_in,
    repetition
) {
  
  n <- nrow(data)
  
  h <- observation_spacing_30
  dt <- remaining_flight_30
  
  noise_sd_ft <- noise_sd_in / 12
  
  # Generate one simulated measurement for each
  # coordinate at each observation time.
  #
  # Both methods share the same noisy B and C points.
  # This creates a paired comparison.
  
  xa <- data$x_a30 + rnorm(n, 0, noise_sd_ft)
  xb <- data$x_b30 + rnorm(n, 0, noise_sd_ft)
  xc <- data$x_c30 + rnorm(n, 0, noise_sd_ft)
  
  za <- data$z_a30 + rnorm(n, 0, noise_sd_ft)
  zb <- data$z_b30 + rnorm(n, 0, noise_sd_ft)
  zc <- data$z_c30 + rnorm(n, 0, noise_sd_ft)
  
  
  # ----------------------------------------------------------
  # MODEL A: TWO-POINT CONSTANT VELOCITY
  # ----------------------------------------------------------
  
  # Estimate velocity from B to C.
  # Project forward from C for 175 ms.
  #
  # No acceleration is estimated.
  
  vx_two <- (xc - xb) / h
  vz_two <- (zc - zb) / h
  
  x_pred_two <- xc + vx_two * dt
  z_pred_two <- zc + vz_two * dt
  
  
  # ----------------------------------------------------------
  # MODEL B: THREE-POINT CONSTANT ACCELERATION
  # ----------------------------------------------------------
  
  # Estimate acceleration using the second difference.
  #
  # For three equally spaced positions:
  #
  # acceleration = (A - 2B + C) / h^2
  #
  # Velocity at C is estimated by the three-point
  # backward difference:
  #
  # velocity_C = (3C - 4B + A) / (2h)
  #
  # Then extrapolate using the estimated acceleration.
  
  ax_three <- (xa - 2 * xb + xc) / h^2
  az_three <- (za - 2 * zb + zc) / h^2
  
  vx_three <- (3 * xc - 4 * xb + xa) / (2 * h)
  vz_three <- (3 * zc - 4 * zb + za) / (2 * h)
  
  x_pred_three <- xc +
    vx_three * dt +
    0.5 * ax_three * dt^2
  
  z_pred_three <- zc +
    vz_three * dt +
    0.5 * az_three * dt^2
  
  
  # ----------------------------------------------------------
  # CALCULATE ERRORS FOR BOTH METHODS
  # ----------------------------------------------------------
  
  # Compare both predictions with the SAME recorded
  # plate-crossing location.
  #
  # Error units are inches.
  
  two_errors <- tibble(
    model = "Two-point velocity",
    noise_sd_in = noise_sd_in,
    repetition = repetition,
    
    horizontal_error_in =
      12 * abs(x_pred_two - data$plate_x),
    
    vertical_error_in =
      12 * abs(z_pred_two - data$plate_z),
    
    location_error_in = 12 * sqrt(
      (x_pred_two - data$plate_x)^2 +
        (z_pred_two - data$plate_z)^2
    )
  )
  
  three_errors <- tibble(
    model = "Three-point acceleration",
    noise_sd_in = noise_sd_in,
    repetition = repetition,
    
    horizontal_error_in =
      12 * abs(x_pred_three - data$plate_x),
    
    vertical_error_in =
      12 * abs(z_pred_three - data$plate_z),
    
    location_error_in = 12 * sqrt(
      (x_pred_three - data$plate_x)^2 +
        (z_pred_three - data$plate_z)^2
    )
  )
  
  bind_rows(
    two_errors,
    three_errors
  )
}


# ------------------------------------------------------------
# 5. RUN NOISE-SENSITIVITY SIMULATIONS
# ------------------------------------------------------------

# Use the same hypothetical noise levels as File 29.
#
# Noise SD is specified separately for each observed
# X and Z coordinate.
#
# These are not empirically measured tracking errors.

noise_levels_30 <- c(
  0,
  0.10,
  0.25,
  0.50,
  1.00
)

repetitions_30 <- 20L

simulation_results_30 <- purrr::map_dfr(
  noise_levels_30,
  function(noise_sd) {
    
    purrr::map_dfr(
      seq_len(repetitions_30),
      function(rep_id) {
        
        simulate_models_30(
          data = pilot_30,
          noise_sd_in = noise_sd,
          repetition = rep_id
        ) %>%
          group_by(
            model,
            noise_sd_in,
            repetition
          ) %>%
          summarise(
            pitches = n(),
            
            horizontal_mae_in =
              mean(horizontal_error_in),
            
            vertical_mae_in =
              mean(vertical_error_in),
            
            location_mae_in =
              mean(location_error_in),
            
            location_rmse_in =
              sqrt(mean(location_error_in^2)),
            
            p90_error_in =
              as.numeric(
                quantile(location_error_in, 0.90)
              ),
            
            .groups = "drop"
          )
      }
    )
  }
)


# ------------------------------------------------------------
# 6. SUMMARIZE MODEL PERFORMANCE
# ------------------------------------------------------------

model_summary_30 <- simulation_results_30 %>%
  group_by(
    noise_sd_in,
    model
  ) %>%
  summarise(
    repetitions = n(),
    
    pitches_per_repetition =
      first(pitches),
    
    horizontal_mae_in =
      mean(horizontal_mae_in),
    
    vertical_mae_in =
      mean(vertical_mae_in),
    
    location_mae_in =
      mean(location_mae_in),
    
    location_rmse_in =
      mean(location_rmse_in),
    
    p90_error_in =
      mean(p90_error_in),
    
    .groups = "drop"
  ) %>%
  arrange(noise_sd_in, model)

cat("\nTWO-POINT VS THREE-POINT PERFORMANCE\n")

print(
  model_summary_30,
  n = Inf,
  width = Inf
)


# ------------------------------------------------------------
# 7. DIRECT PAIRED COMPARISON
# ------------------------------------------------------------

# Positive MAE improvement means three-point acceleration
# has lower error than two-point velocity.
#
# Negative values mean two-point velocity is better.

paired_comparison_30 <- simulation_results_30 %>%
  select(
    noise_sd_in,
    repetition,
    model,
    location_mae_in,
    location_rmse_in
  ) %>%
  pivot_wider(
    names_from = model,
    values_from = c(
      location_mae_in,
      location_rmse_in
    )
  ) %>%
  mutate(
    mae_improvement_in =
      `location_mae_in_Two-point velocity` -
      `location_mae_in_Three-point acceleration`,
    
    rmse_improvement_in =
      `location_rmse_in_Two-point velocity` -
      `location_rmse_in_Three-point acceleration`
  )

comparison_summary_30 <- paired_comparison_30 %>%
  group_by(noise_sd_in) %>%
  summarise(
    repetitions = n(),
    
    mean_mae_improvement_in =
      mean(mae_improvement_in),
    
    mean_rmse_improvement_in =
      mean(rmse_improvement_in),
    
    three_point_better_pct =
      100 * mean(mae_improvement_in > 0),
    
    .groups = "drop"
  )

cat("\nPAIRED MODEL COMPARISON\n")

print(
  comparison_summary_30,
  n = Inf,
  width = Inf
)


# ------------------------------------------------------------
# 8. THEORETICAL MEASUREMENT-NOISE AMPLIFICATION
# ------------------------------------------------------------

# For independent equal-variance position noise,
# the extrapolated noise variance is:
#
# sigma^2 * sum(coefficient^2)
#
# Compute coefficients for the two extrapolation methods.
#
# This isolates measurement-noise amplification only,
# not the effects of an incorrect flight model.

r_30 <- remaining_flight_30 /
  observation_spacing_30

# Two-point weights applied to B and C.
two_weights_30 <- c(
  B = -r_30,
  C = 1 + r_30
)

# Three-point weights applied to A, B, and C.
three_weights_30 <- c(
  A = 0.5 * r_30 +
    0.5 * r_30^2,
  
  B = -2 * r_30 -
    r_30^2,
  
  C = 1 + 1.5 * r_30 +
    0.5 * r_30^2
)

noise_amplification_30 <- tibble(
  model = c(
    "Two-point velocity",
    "Three-point acceleration"
  ),
  
  amplification_factor = c(
    sqrt(sum(two_weights_30^2)),
    sqrt(sum(three_weights_30^2))
  )
)

cat("\nTHEORETICAL NOISE AMPLIFICATION\n")

print(
  noise_amplification_30,
  width = Inf
)

# Example:
# A factor of 5.7 means that 1 inch of independent
# position-noise SD produces 5.7 inches of extrapolated
# noise SD in each predicted coordinate.


# ------------------------------------------------------------
# 9. SAVE EXPERIMENT RESULTS
# ------------------------------------------------------------

saveRDS(
  list(
    model_summary = model_summary_30,
    
    paired_comparison = comparison_summary_30,
    
    simulation_results = simulation_results_30,
    
    noise_amplification = noise_amplification_30,
    
    pilot_pitches = nrow(pilot_30),
    
    observation_times_ms_before_plate =
      c(275, 225, 175),
    
    decision_window_ms = 175,
    
    measurement_spacing_ms = 50
  ),
  
  "data/processed/three_point_trajectory_feasibility.rds"
)

cat("\nFile 30 completed successfully.\n")
