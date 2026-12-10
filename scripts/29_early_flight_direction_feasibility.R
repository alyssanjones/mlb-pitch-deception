
# ============================================================
# 29_early_flight_direction_feasibility.R
# MLB Pitcher Deception Research
#
# Purpose:
# Simulate two pre-decision ball-position observations,
# estimate early-flight direction, and project final location.
#
# This is a SYNTHETIC measurement experiment.
# Underlying positions and plate-arrival times come from
# full-flight-fitted Statcast coefficients.
#
# It is NOT a leakage-free decision-point model.
# ============================================================

library(tidyverse)

set.seed(2025)

dir.create(
  "data/processed",
  recursive = TRUE,
  showWarnings = FALSE
)


# ------------------------------------------------------------
# 1. LOAD A SMALL DEVELOPMENT SAMPLE
# ------------------------------------------------------------

raw_29 <- readRDS(
  "data/statcast_april_2025.rds"
)

required_29 <- c(
  "game_date", "game_type",
  "release_pos_x", "release_pos_y", "release_pos_z",
  "vx0", "vy0", "vz0",
  "ax", "ay", "az",
  "plate_x", "plate_z"
)

stopifnot(
  all(required_29 %in% names(raw_29))
)

# Filter the eligible pitches first.
eligible_29 <- raw_29 %>%
  filter(
    game_type == "R",
    as.Date(game_date) >= as.Date("2025-04-26"),
    as.Date(game_date) <= as.Date("2025-04-30"),
    if_all(all_of(required_29), ~ !is.na(.x)),
    abs(ay) > 1e-8
  )

# Select up to 500 pitches using a fixed sample size.
set.seed(2025)

pilot_29 <- eligible_29 %>%
  slice_sample(
    n = min(nrow(eligible_29), 500)
  )

cat("Pilot pitches:", nrow(pilot_29), "\n")


# ------------------------------------------------------------
# 2. RECONSTRUCT THE FITTED TRAJECTORY
# ------------------------------------------------------------

# Statcast velocity coefficients refer to y = 50 ft.
# Release-position measurements require alignment with
# that same reference plane.

y0_29 <- 50
y_plate_29 <- 1.417

pilot_29 <- pilot_29 %>%
  mutate(
    plate_discriminant =
      vy0^2 - 2 * ay * (y0_29 - y_plate_29),
    
    release_discriminant =
      vy0^2 - 2 * ay * (y0_29 - release_pos_y)
  ) %>%
  filter(
    plate_discriminant >= 0,
    release_discriminant >= 0
  ) %>%
  mutate(
    t_plate =
      (-vy0 - sqrt(plate_discriminant)) / ay,
    
    t_release =
      (-vy0 - sqrt(release_discriminant)) / ay,
    
    x0 = release_pos_x -
      vx0 * t_release -
      0.5 * ax * t_release^2,
    
    z0 = release_pos_z -
      vz0 * t_release -
      0.5 * az * t_release^2
  ) %>%
  filter(
    is.finite(t_plate),
    t_plate > 0.225,
    t_release < 0,
    is.finite(x0),
    is.finite(z0)
  )

# Verify agreement with recorded final location.
pilot_29 <- pilot_29 %>%
  mutate(
    reconstructed_x = x0 +
      vx0 * t_plate +
      0.5 * ax * t_plate^2,
    
    reconstructed_z = z0 +
      vz0 * t_plate +
      0.5 * az * t_plate^2,
    
    reconstruction_error_in = 12 * sqrt(
      (reconstructed_x - plate_x)^2 +
        (reconstructed_z - plate_z)^2
    )
  )

reconstruction_check_29 <- pilot_29 %>%
  summarise(
    pitches = n(),
    mean_reconstruction_error_in =
      mean(reconstruction_error_in),
    max_reconstruction_error_in =
      max(reconstruction_error_in)
  )

cat("\nTRAJECTORY RECONSTRUCTION CHECK\n")
print(reconstruction_check_29, width = Inf)

# For this controlled simulation, use pitches whose
# recorded endpoint agrees closely with the fitted path.
pilot_29 <- pilot_29 %>%
  filter(
    abs(reconstructed_x - plate_x) <= 0.02,
    abs(reconstructed_z - plate_z) <= 0.02
  )

stopifnot(nrow(pilot_29) > 0)


# ------------------------------------------------------------
# 3. SIMULATE TWO EARLY-FLIGHT OBSERVATIONS
# ------------------------------------------------------------

# Observation A: 225 ms before plate crossing
# Observation B: 175 ms before plate crossing
#
# The difference is 50 ms.
#
# These times are defined relative to the fitted plate
# arrival time, another source of retrospective information.

pilot_29 <- pilot_29 %>%
  mutate(
    t_a = t_plate - 0.225,
    t_b = t_plate - 0.175,
    
    x_a = x0 + vx0 * t_a + 0.5 * ax * t_a^2,
    z_a = z0 + vz0 * t_a + 0.5 * az * t_a^2,
    
    x_b = x0 + vx0 * t_b + 0.5 * ax * t_b^2,
    z_b = z0 + vz0 * t_b + 0.5 * az * t_b^2
  )


# ------------------------------------------------------------
# 4. ESTIMATE DIRECTION FROM THE TWO OBSERVATIONS
# ------------------------------------------------------------

# Under a constant-velocity assumption:
#
# estimated vx = (x_b - x_a) / 0.050
# estimated vz = (z_b - z_a) / 0.050
#
# Project from observation B for another 175 ms.
#
# This ignores remaining acceleration and movement.

project_two_points_29 <- function(data, noise_sd_in) {
  
  noise_sd_ft <- noise_sd_in / 12
  
  n <- nrow(data)
  
  observed_x_a <- data$x_a +
    rnorm(n, 0, noise_sd_ft)
  
  observed_z_a <- data$z_a +
    rnorm(n, 0, noise_sd_ft)
  
  observed_x_b <- data$x_b +
    rnorm(n, 0, noise_sd_ft)
  
  observed_z_b <- data$z_b +
    rnorm(n, 0, noise_sd_ft)
  
  vx_est <- (observed_x_b - observed_x_a) / 0.050
  vz_est <- (observed_z_b - observed_z_a) / 0.050
  
  predicted_x <- observed_x_b + vx_est * 0.175
  predicted_z <- observed_z_b + vz_est * 0.175
  
  tibble(
    horizontal_error_in = 12 *
      abs(predicted_x - data$plate_x),
    
    vertical_error_in = 12 *
      abs(predicted_z - data$plate_z),
    
    location_error_in = 12 * sqrt(
      (predicted_x - data$plate_x)^2 +
        (predicted_z - data$plate_z)^2
    )
  )
}


# ------------------------------------------------------------
# 5. TEST DIFFERENT TRACKING-NOISE LEVELS
# ------------------------------------------------------------

# Noise is independently simulated in X and Z at
# both observations.
#
# These values are hypothetical, not empirical estimates
# of Hawk-Eye or human visual measurement error.

noise_levels_29 <- c(
  0,
  0.10,
  0.25,
  0.50,
  1.00
)

repetitions_29 <- 20L

simulation_results_29 <- purrr::map_dfr(
  noise_levels_29,
  function(noise_sd) {
    
    purrr::map_dfr(
      seq_len(repetitions_29),
      function(rep_id) {
        
        errors <- project_two_points_29(
          pilot_29,
          noise_sd_in = noise_sd
        )
        
        errors %>%
          summarise(
            noise_sd_in = noise_sd,
            repetition = rep_id,
            pitches = n(),
            
            horizontal_mae_in =
              mean(horizontal_error_in),
            
            vertical_mae_in =
              mean(vertical_error_in),
            
            location_mae_in =
              mean(location_error_in),
            
            location_rmse_in =
              sqrt(mean(location_error_in^2)),
            
            p90_error_in = as.numeric(
              quantile(location_error_in, 0.90)
            )
          )
      }
    )
  }
)


# ------------------------------------------------------------
# 6. SUMMARIZE SIMULATION RESULTS
# ------------------------------------------------------------

noise_summary_29 <- simulation_results_29 %>%
  group_by(noise_sd_in) %>%
  summarise(
    repetitions = n(),
    pitches_per_repetition = first(pitches),
    
    mean_horizontal_mae_in =
      mean(horizontal_mae_in),
    
    mean_vertical_mae_in =
      mean(vertical_mae_in),
    
    mean_location_mae_in =
      mean(location_mae_in),
    
    mean_location_rmse_in =
      mean(location_rmse_in),
    
    mean_p90_error_in =
      mean(p90_error_in),
    
    .groups = "drop"
  )

cat("\nEARLY-FLIGHT DIRECTION SIMULATION\n")

print(
  noise_summary_29,
  n = Inf,
  width = Inf
)


# ------------------------------------------------------------
# 7. SAVE THE FEASIBILITY EXPERIMENT
# ------------------------------------------------------------

saveRDS(
  list(
    reconstruction_check = reconstruction_check_29,
    noise_summary = noise_summary_29,
    simulation_results = simulation_results_29,
    pilot_pitches = nrow(pilot_29),
    observation_times_ms_before_plate = c(225, 175),
    decision_window_ms = 175
  ),
  
  "data/processed/early_flight_direction_feasibility.rds"
)

cat("\nFile 29 completed successfully.\n")
