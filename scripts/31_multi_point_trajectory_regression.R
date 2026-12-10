
# ============================================================
# 31_multi_point_trajectory_regression.R
# MLB Pitcher Deception Research
#
# Purpose:
# Compare two-point velocity extrapolation against
# multi-point linear and quadratic least-squares regression.
#
# Methods:
# 1. Two-point constant velocity
# 2. Multi-point linear regression
# 3. Multi-point quadratic regression
#
# Observation counts: 3, 5, 11, 21
# Noise SDs: 0, 0.10, 0.25, 0.50, 1.00 inches
#
# IMPORTANT:
# Observations are SYNTHETIC and generated from full-flight
# Statcast trajectory fits. This does not remove data leakage
# or directly measure batter-perceived deception.
# ============================================================


# ------------------------------------------------------------
# 1. LOAD PACKAGES
# ------------------------------------------------------------

library(tidyverse)

set.seed(2025)

dir.create(
  "data/processed",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "figures",
  showWarnings = FALSE
)


# ------------------------------------------------------------
# 2. VERIFY THE FILE 29 PILOT
# ------------------------------------------------------------

if (!exists("pilot_29")) {
  stop(
    "pilot_29 was not found. ",
    "Run File 29 first."
  )
}

required_31 <- c(
  "x0", "z0",
  "vx0", "vz0",
  "ax", "az",
  "t_plate", "t_release",
  "plate_x", "plate_z"
)

stopifnot(
  all(required_31 %in% names(pilot_29))
)

pilot_31 <- pilot_29

stopifnot(
  nrow(pilot_31) > 0,
  all(is.finite(pilot_31$t_plate))
)

cat(
  "\nPilot pitches:",
  nrow(pilot_31),
  "\n"
)


# ------------------------------------------------------------
# 3. DEFINE OBSERVATION WINDOW
# ------------------------------------------------------------

# Generate 21 synthetic observations spanning:
#
# 275 ms before plate crossing
# through
# 175 ms before plate crossing
#
# Spacing = 5 ms
#
# All observations end at the estimated decision point.
# None are generated after that point.
#
# IMPORTANT:
# Times are defined using the full-flight fitted plate
# arrival time, not an independently observed event.

decision_ms_31 <- 175
start_ms_31 <- 275

observation_offsets_31 <- seq(
  start_ms_31 / 1000,
  decision_ms_31 / 1000,
  length.out = 21
)

observation_times_31 <- outer(
  pilot_31$t_plate,
  observation_offsets_31,
  "-"
)

# Check that synthetic observations occur after release.
# If not, stop instead of silently changing the sample.

release_matrix_31 <- matrix(
  pilot_31$t_release,
  nrow = nrow(pilot_31),
  ncol = length(observation_offsets_31)
)

stopifnot(
  all(observation_times_31 >= release_matrix_31)
)


# ------------------------------------------------------------
# 4. CONSTRUCT SYNTHETIC TRUE POSITIONS
# ------------------------------------------------------------

# Use full-flight fitted Statcast equations.
#
# These values are synthetic trajectory positions,
# not independent tracking observations.
#
# X and Z are in feet; time is in seconds.

make_positions_31 <- function(
    position0,
    velocity0,
    acceleration,
    time_matrix
) {
  
  sweep(
    sweep(
      0.5 * time_matrix^2 *
        matrix(
          acceleration,
          nrow = nrow(time_matrix),
          ncol = ncol(time_matrix)
        ),
      
      1,
      velocity0,
      function(acc_term, v) acc_term
    ),
    
    1,
    position0,
    "+"
  ) +
    matrix(
      velocity0,
      nrow = nrow(time_matrix),
      ncol = ncol(time_matrix)
    ) * time_matrix
}

x_true_31 <- make_positions_31(
  pilot_31$x0,
  pilot_31$vx0,
  pilot_31$ax,
  observation_times_31
)

z_true_31 <- make_positions_31(
  pilot_31$z0,
  pilot_31$vz0,
  pilot_31$az,
  observation_times_31
)

stopifnot(
  all(is.finite(x_true_31)),
  all(is.finite(z_true_31))
)


# ------------------------------------------------------------
# 5. DEFINE NESTED OBSERVATION GRIDS
# ------------------------------------------------------------

# All models draw from the same 21 observation positions.
#
# The grids are nested:
# 3 observations:   275, 225, 175 ms
# 5 observations:   275, 250, 225, 200, 175 ms
# 11 observations:  every 10 ms
# 21 observations:  every 5 ms
#
# The two-point baseline uses:
# 225 and 175 ms before plate crossing.

observation_grids_31 <- list(
  "3" = c(1, 11, 21),
  "5" = seq(1, 21, by = 5),
  "11" = seq(1, 21, by = 2),
  "21" = seq_len(21)
)

baseline_indices_31 <- c(11, 21)


# ------------------------------------------------------------
# 6. CREATE LEAST-SQUARES PROJECTION WEIGHTS
# ------------------------------------------------------------

# Express observation times relative to the decision point,
# in units of 50 milliseconds.
#
# At the decision point: u = 0
# 50 ms earlier:        u = -1
# 100 ms earlier:       u = -2
#
# Plate crossing is 175 ms after the decision point:
# u_target = 175 / 50 = 3.5
#
# For linear regression:
# position(u) = beta0 + beta1*u
#
# For quadratic regression:
# position(u) = beta0 + beta1*u + beta2*u^2
#
# Least-squares projection is a weighted sum of measured
# positions. We can calculate those weights once per grid.

u_full_31 <- -(
  observation_offsets_31 -
    decision_ms_31 / 1000
) / 0.050

# Earlier times should be negative.
u_full_31 <- (
  decision_ms_31 / 1000 -
    observation_offsets_31
) / 0.050

u_target_31 <- 0.175 / 0.050

projection_weights_31 <- function(
    indices,
    degree
) {
  
  u <- u_full_31[indices]
  
  design <- sapply(
    0:degree,
    function(power) u^power
  )
  
  design <- matrix(
    design,
    nrow = length(indices),
    ncol = degree + 1
  )
  
  target <- u_target_31^(0:degree)
  
  # Calculate projection weights from ordinary
  # least-squares regression.
  #
  # predicted_plate = sum(weights * observed_positions)
  
  weights <- as.numeric(
    target %*%
      solve(crossprod(design)) %*%
      t(design)
  )
  
  weights
}


# Build all model specifications.

model_specs_31 <- list(
  list(
    model = "Two-point velocity",
    observations = 2,
    degree = 1,
    indices = baseline_indices_31
  )
)

for (n_obs in c(3, 5, 11, 21)) {
  
  indices <- observation_grids_31[[as.character(n_obs)]]
  
  model_specs_31 <- append(
    model_specs_31,
    list(
      list(
        model = paste0(
          "Linear regression (",
          n_obs,
          " points)"
        ),
        observations = n_obs,
        degree = 1,
        indices = indices
      ),
      
      list(
        model = paste0(
          "Quadratic regression (",
          n_obs,
          " points)"
        ),
        observations = n_obs,
        degree = 2,
        indices = indices
      )
    )
  )
}

# Attach weights to each model specification.

model_specs_31 <- purrr::map(
  model_specs_31,
  function(spec) {
    
    spec$weights <- projection_weights_31(
      indices = spec$indices,
      degree = spec$degree
    )
    
    spec
  }
)


# ------------------------------------------------------------
# 7. VERIFY THE PROJECTION WEIGHTS
# ------------------------------------------------------------

# For an exact linear or quadratic trajectory, the
# corresponding least-squares projection should recover
# the fitted location at plate crossing.
#
# These checks also protect against time-axis sign errors.

weight_check_31 <- purrr::map_dfr(
  model_specs_31,
  function(spec) {
    
    u <- u_full_31[spec$indices]
    w <- spec$weights
    
    tibble(
      model = spec$model,
      observations = spec$observations,
      degree = spec$degree,
      
      sum_weights = sum(w),
      
      linear_projection_error =
        abs(sum(w * u) - u_target_31),
      
      quadratic_projection_error =
        abs(sum(w * u^2) - u_target_31^2),
      
      noise_amplification =
        sqrt(sum(w^2))
    )
  }
)

stopifnot(
  all(abs(weight_check_31$sum_weights - 1) < 1e-8),
  all(weight_check_31$linear_projection_error < 1e-8),
  
  all(
    weight_check_31$quadratic_projection_error[
      weight_check_31$degree == 2
    ] < 1e-8
  )
)

cat("\nPROJECTION WEIGHT CHECK\n")

print(
  weight_check_31,
  n = Inf,
  width = Inf
)


# ------------------------------------------------------------
# 8. DEFINE PAIRED NOISE SIMULATION
# ------------------------------------------------------------

# Every model uses the SAME noisy observations within
# each simulation repetition.
#
# Noise is independently simulated for each observation
# and each X/Z coordinate.
#
# The noise SDs are hypothetical and are not measurements
# of actual tracking or human visual precision.

simulate_one_31 <- function(
    noise_sd_in,
    repetition
) {
  
  n <- nrow(pilot_31)
  m <- ncol(x_true_31)
  
  noise_sd_ft <- noise_sd_in / 12
  
  x_observed <- x_true_31 +
    matrix(
      rnorm(n * m, 0, noise_sd_ft),
      nrow = n,
      ncol = m
    )
  
  z_observed <- z_true_31 +
    matrix(
      rnorm(n * m, 0, noise_sd_ft),
      nrow = n,
      ncol = m
    )
  
  purrr::map_dfr(
    model_specs_31,
    function(spec) {
      
      idx <- spec$indices
      w <- spec$weights
      
      # Matrix multiplication creates one prediction
      # per pitch from the selected observations.
      
      predicted_x <- as.numeric(
        x_observed[, idx, drop = FALSE] %*% w
      )
      
      predicted_z <- as.numeric(
        z_observed[, idx, drop = FALSE] %*% w
      )
      
      horizontal_error_in <- 12 *
        abs(predicted_x - pilot_31$plate_x)
      
      vertical_error_in <- 12 *
        abs(predicted_z - pilot_31$plate_z)
      
      location_error_in <- 12 * sqrt(
        (predicted_x - pilot_31$plate_x)^2 +
          (predicted_z - pilot_31$plate_z)^2
      )
      
      tibble(
        noise_sd_in = noise_sd_in,
        repetition = repetition,
        
        model = spec$model,
        observations = spec$observations,
        degree = spec$degree,
        
        pitches = n,
        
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
          )
      )
    }
  )
}


# ------------------------------------------------------------
# 9. RUN NOISE SIMULATIONS
# ------------------------------------------------------------

noise_levels_31 <- c(
  0,
  0.10,
  0.25,
  0.50,
  1.00
)

repetitions_31 <- 20L

simulation_results_31 <- purrr::map_dfr(
  noise_levels_31,
  function(noise_sd) {
    
    purrr::map_dfr(
      seq_len(repetitions_31),
      function(rep_id) {
        
        simulate_one_31(
          noise_sd_in = noise_sd,
          repetition = rep_id
        )
      }
    )
  }
)


# ------------------------------------------------------------
# 10. SUMMARIZE MODEL PERFORMANCE
# ------------------------------------------------------------

model_summary_31 <- simulation_results_31 %>%
  group_by(
    noise_sd_in,
    model,
    observations,
    degree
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
  arrange(
    noise_sd_in,
    location_mae_in
  )

cat("\nMULTI-POINT REGRESSION PERFORMANCE\n")

print(
  model_summary_31,
  n = Inf,
  width = Inf
)


# ------------------------------------------------------------
# 11. COMPARE EVERY MODEL WITH TWO-POINT BASELINE
# ------------------------------------------------------------

baseline_results_31 <- simulation_results_31 %>%
  filter(model == "Two-point velocity") %>%
  select(
    noise_sd_in,
    repetition,
    baseline_mae_in = location_mae_in,
    baseline_rmse_in = location_rmse_in
  )

paired_results_31 <- simulation_results_31 %>%
  left_join(
    baseline_results_31,
    by = c(
      "noise_sd_in",
      "repetition"
    )
  ) %>%
  mutate(
    mae_improvement_in =
      baseline_mae_in - location_mae_in,
    
    rmse_improvement_in =
      baseline_rmse_in - location_rmse_in
  )

comparison_summary_31 <- paired_results_31 %>%
  group_by(
    noise_sd_in,
    model,
    observations,
    degree
  ) %>%
  summarise(
    repetitions = n(),
    
    mean_mae_improvement_in =
      mean(mae_improvement_in),
    
    mean_rmse_improvement_in =
      mean(rmse_improvement_in),
    
    better_than_baseline_pct =
      100 * mean(mae_improvement_in > 0),
    
    .groups = "drop"
  ) %>%
  arrange(
    noise_sd_in,
    desc(mean_mae_improvement_in)
  )

cat("\nPAIRED COMPARISON AGAINST TWO-POINT VELOCITY\n")

print(
  comparison_summary_31,
  n = Inf,
  width = Inf
)


# ------------------------------------------------------------
# 12. FIND THE BEST METHOD AT EACH NOISE LEVEL
# ------------------------------------------------------------

# This is descriptive model selection within the simulation.
# It is NOT an independently validated optimal method.

best_models_31 <- model_summary_31 %>%
  group_by(noise_sd_in) %>%
  slice_min(
    order_by = location_mae_in,
    n = 1,
    with_ties = FALSE
  ) %>%
  ungroup() %>%
  select(
    noise_sd_in,
    model,
    observations,
    location_mae_in,
    location_rmse_in
  )

cat("\nBEST MODEL AT EACH NOISE LEVEL\n")

print(
  best_models_31,
  n = Inf,
  width = Inf
)


# ------------------------------------------------------------
# 13. NOISE AMPLIFICATION SUMMARY
# ------------------------------------------------------------

# sqrt(sum(weights^2)) gives the theoretical
# position-noise amplification for each model.
#
# This calculation assumes independent, equal-variance
# measurement noise at all observation times.
#
# It does not account for correlated tracking errors.

noise_amplification_31 <- weight_check_31 %>%
  select(
    model,
    observations,
    degree,
    noise_amplification
  ) %>%
  arrange(
    observations,
    degree
  )

cat("\nTHEORETICAL NOISE AMPLIFICATION\n")

print(
  noise_amplification_31,
  n = Inf,
  width = Inf
)


# ------------------------------------------------------------
# 14. PUBLICATION-QUALITY COMPARISON FIGURE
# ------------------------------------------------------------

# Highlight the two-point baseline, plus linear and
# quadratic regression using different observation counts.
#
# We intentionally do not print individual-pitch labels.

figure_11_data <- model_summary_31 %>%
  mutate(
    method = case_when(
      model == "Two-point velocity" ~
        "Two-point velocity",
      
      degree == 1 ~
        "Linear regression",
      
      degree == 2 ~
        "Quadratic regression"
    ),
    
    observations_label =
      if_else(
        observations == 2,
        "2",
        as.character(observations)
      )
  )

figure_11 <- ggplot(
  figure_11_data,
  aes(
    x = noise_sd_in,
    y = location_mae_in,
    color = method,
    linetype = observations_label,
    group = model
  )
) +
  geom_line(
    linewidth = 0.95
  ) +
  geom_point(
    size = 2.1
  ) +
  scale_color_manual(
    values = c(
      "Two-point velocity" = "#374151",
      "Linear regression" = "#2563EB",
      "Quadratic regression" = "#C2410C"
    )
  ) +
  scale_x_continuous(
    breaks = noise_levels_31
  ) +
  labs(
    title = "More observations reduce trajectory noise sensitivity",
    subtitle = paste(
      "Synthetic early-flight regression:",
      "500 pitches, 175 ms before plate crossing"
    ),
    
    x = "Position measurement noise SD (in)",
    y = "Final-location mean absolute error (in)",
    
    color = "Estimation method",
    linetype = "Observations",
    
    caption = paste(
      "Observations are reconstructed from full-flight",
      "Statcast parameters; not real-time measurements."
    )
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 16
    ),
    
    plot.subtitle = element_text(
      color = "#475569"
    ),
    
    legend.position = "bottom",
    
    panel.grid.minor = element_blank(),
    
    plot.caption = element_text(
      color = "#64748B",
      hjust = 0
    )
  )

ggsave(
  filename = "figures/figure_11_multi_point_regression.png",
  plot = figure_11,
  width = 11,
  height = 7,
  dpi = 300,
  bg = "white"
)

print(figure_11)


# ------------------------------------------------------------
# 15. SAVE EXPERIMENT RESULTS
# ------------------------------------------------------------

saveRDS(
  list(
    model_summary = model_summary_31,
    
    paired_comparison = comparison_summary_31,
    
    best_models = best_models_31,
    
    noise_amplification = noise_amplification_31,
    
    simulation_results = simulation_results_31,
    
    pilot_pitches = nrow(pilot_31),
    
    observation_counts = c(3, 5, 11, 21),
    
    observation_window_ms_before_plate =
      c(275, 175),
    
    decision_window_ms = 175,
    
    repetitions = repetitions_31
  ),
  
  "data/processed/multi_point_trajectory_regression.rds"
)

cat("\nFile 31 completed successfully.\n")
