# Script 19: Time-consistent measurement-noise sensitivity
# Run from MLB-Pitcher-Deception project root.
# SIMULATION, not observed tracking or a validated batter-deception measure.

library(tidyverse)

set.seed(20251028)

max_pitches <- 500L
replicates <- 3L
sample_rates_hz <- c(30, 100, 300)
noise_sd_inches <- c(0.25, 0.50, 1.00)
noise_types <- c("Independent", "Time-correlated")
correlation_time_seconds <- 0.050 # Assumed e-folding time; NOT Hawk-Eye spec
decision_window_seconds <- 0.175
plate_y <- 1.417 # Front-of-plate convention for the 2025 dataset

dates <- seq(as.Date("2025-05-08"), as.Date("2025-05-14"), by = "day")
paths <- file.path("data/may_daily", paste0(dates, ".rds"))
if (!all(file.exists(paths))) {
  stop("Missing data: ", paste(paths[!file.exists(paths)], collapse = ", "))
}
raw <- purrr::map_dfr(paths, readRDS)
needed <- c("game_pk", "at_bat_number", "pitch_number",
            "release_pos_x", "release_pos_y", "release_pos_z",
            "vx0", "vy0", "vz0", "ax", "ay", "az", "plate_x", "plate_z")
missing <- setdiff(needed, names(raw))
if (length(missing)) stop("Missing columns: ", paste(missing, collapse = ", "))

pitches <- raw %>%
  filter(if_all(all_of(needed), ~ !is.na(.x))) %>%
  filter(if_all(all_of(c("release_pos_x", "release_pos_y", "release_pos_z",
                           "vx0", "vy0", "vz0", "ax", "ay", "az",
                           "plate_x", "plate_z")), is.finite)) %>%
  mutate(disc_plate = vy0^2 - 2 * ay * (50 - plate_y),
         disc_release = vy0^2 - 2 * ay * (50 - release_pos_y)) %>%
  filter(abs(ay) > 1e-6, disc_plate >= 0, disc_release >= 0) %>%
  mutate(t_plate = (-vy0 - sqrt(disc_plate)) / ay,
         t_release = (-vy0 - sqrt(disc_release)) / ay,
         x0 = release_pos_x - vx0 * t_release - 0.5 * ax * t_release^2,
         z0 = release_pos_z - vz0 * t_release - 0.5 * az * t_release^2) %>%
  filter(is.finite(t_plate), is.finite(t_release),
         t_release < 0, t_plate > 0, t_plate < 1,
         t_plate - t_release > decision_window_seconds + 0.10) %>%
  distinct(game_pk, at_bat_number, pitch_number, .keep_all = TRUE)
if (nrow(pitches) < max_pitches) {
  message("Only ", nrow(pitches), " reconstructable pitches available.")
}
if (!nrow(pitches)) stop("No eligible pitches.")
pitches <- pitches %>% slice_sample(n = min(max_pitches, nrow(pitches))) %>%
  mutate(pitch_index = row_number(),
         simulated_x = x0 + vx0 * t_plate + 0.5 * ax * t_plate^2,
         simulated_z = z0 + vz0 * t_plate + 0.5 * az * t_plate^2)

# Same continuous-time correlation model at ALL sample rates:
# cor(error(t), error(t+dt)) = exp(-dt / correlation_time_seconds).
# Marginal per-observation SD is held fixed. Each coordinate is independent
# from the other coordinates, though its values are correlated over time.
noise_series <- function(n, dt, sd_ft, type) {
  if (type == "Independent") return(rnorm(n, sd = sd_ft))
  rho <- exp(-dt / correlation_time_seconds)
  v <- numeric(n)
  v[1] <- rnorm(1, sd = sd_ft)
  for (j in seq.int(2L, n)) {
    v[j] <- rho * v[j - 1L] +
      rnorm(1, sd = sd_ft * sqrt(1 - rho^2))
  }
  v
}

# Fast linear/quadratic least-squares extrapolation on time since the first
# simulated sample. Plate-crossing time is inferred from observed y(t), not
# handed to the predictor. A failed crossing is tracked as a failure.
estimate_endpoint <- function(t, xyz, degree) {
  u <- t - min(t)
  X <- if (degree == 1L) cbind(1, u) else cbind(1, u, u^2)
  beta <- tryCatch(qr.solve(X, xyz), error = function(e) NULL)
  if (is.null(beta)) return(c(x = NA_real_, z = NA_real_))
  last_u <- max(u)
  f_y <- function(h) {
    if (degree == 1L) beta[1, 2] + beta[2, 2] * h - plate_y
    else beta[1, 2] + beta[2, 2] * h + beta[3, 2] * h^2 - plate_y
  }
  a <- last_u + 1e-6
  b <- last_u + 0.45
  if (!is.finite(f_y(a)) || !is.finite(f_y(b)) || f_y(a) * f_y(b) > 0) {
    return(c(x = NA_real_, z = NA_real_))
  }
  crossing <- tryCatch(uniroot(f_y, c(a, b), tol = 1e-8)$root,
                       error = function(e) NA_real_)
  if (!is.finite(crossing)) return(c(x = NA_real_, z = NA_real_))
  basis <- if (degree == 1L) c(1, crossing) else c(1, crossing, crossing^2)
  c(x = sum(basis * beta[, 1]), z = sum(basis * beta[, 3]))
}

simulate_one <- function(pitch_index, hz, sd_in, noise_type, rep_id) {
  p <- pitches[pitch_index, ]
  cut_time <- p$t_plate - decision_window_seconds # Oracle simulation cutoff
  dt <- 1 / hz
  t <- seq(p$t_release, cut_time, by = dt)
  if (length(t) < 6) return(tibble())
  truth <- cbind(
    x = p$x0 + p$vx0 * t + 0.5 * p$ax * t^2,
    y = 50 + p$vy0 * t + 0.5 * p$ay * t^2,
    z = p$z0 + p$vz0 * t + 0.5 * p$az * t^2
  )
  sd_ft <- sd_in / 12
  obs <- truth + cbind(noise_series(length(t), dt, sd_ft, noise_type),
                       noise_series(length(t), dt, sd_ft, noise_type),
                       noise_series(length(t), dt, sd_ft, noise_type))
  cv <- estimate_endpoint(t, obs, 1L)
  ca <- estimate_endpoint(t, obs, 2L)
  tibble(pitch_index, hz, noise_sd_in = sd_in, noise_type, rep_id,
         model = c("Constant velocity", "Constant acceleration"),
         pred_x = c(cv["x"], ca["x"]),
         pred_z = c(cv["z"], ca["z"]),
         simulated_x = p$simulated_x, simulated_z = p$simulated_z,
         recorded_x = p$plate_x, recorded_z = p$plate_z)
}

grid <- tidyr::crossing(
  pitch_index = seq_len(nrow(pitches)), hz = sample_rates_hz,
  sd_in = noise_sd_inches, noise_type = noise_types,
  rep_id = seq_len(replicates)
)
message("Running ", nrow(grid), " simulated pitch/scenario repetitions. ",
        "This may take several minutes.")
predictions <- purrr::pmap_dfr(grid, simulate_one) %>%
  mutate(valid = is.finite(pred_x) & is.finite(pred_z),
         synthetic_error_in = 12 * sqrt((pred_x - simulated_x)^2 +
                                        (pred_z - simulated_z)^2),
         recorded_error_in = 12 * sqrt((pred_x - recorded_x)^2 +
                                       (pred_z - recorded_z)^2))

# Pitch-clustered uncertainty: first average the repeated errors within
# pitch, then compute SE/CI across pitches. This avoids treating repetitions
# of the same pitch as independent real pitches. Intervals reflect sampled
# pitches and simulated noise, not uncertainty in the physics assumptions.
per_pitch <- predictions %>%
  group_by(hz, noise_sd_in, noise_type, model, pitch_index) %>%
  summarise(attempts = n(), valid_reps = sum(valid),
            synthetic_mae_in = if (valid_reps > 0) {
              mean(synthetic_error_in[valid])
            } else NA_real_,
            recorded_mae_in = if (valid_reps > 0) {
              mean(recorded_error_in[valid])
            } else NA_real_,
            .groups = "drop")

summary <- per_pitch %>%
  group_by(hz, noise_sd_in, noise_type, model) %>%
  summarise(
    pitches = n(),
    attempts = sum(attempts),
    valid_predictions = sum(valid_reps),
    
    coverage_pct =
      100 * valid_predictions / attempts,
    
    n_valid_pitches =
      sum(is.finite(synthetic_mae_in)),
    
    # Calculate uncertainty BEFORE replacing the
    # pitch-level errors with their group mean
    se_in = sd(
      synthetic_mae_in,
      na.rm = TRUE
    ) / sqrt(n_valid_pitches),
    
    synthetic_location_mae_in = mean(
      synthetic_mae_in,
      na.rm = TRUE
    ),
    
    recorded_location_mae_in = mean(
      recorded_mae_in,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  ) %>%
  mutate(
    ci_lower_in =
      synthetic_location_mae_in - 1.96 * se_in,
    
    ci_upper_in =
      synthetic_location_mae_in + 1.96 * se_in
  ) %>%
  arrange(noise_sd_in, noise_type, hz, model)

print(summary, n = Inf, width = Inf)

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
saveRDS(list(settings = list(max_pitches = max_pitches,
                             replicates = replicates,
                             sample_rates_hz = sample_rates_hz,
                             noise_sd_inches = noise_sd_inches,
                             correlation_time_seconds = correlation_time_seconds,
                             decision_window_seconds = decision_window_seconds,
                             seed = 20251028),
             summary = summary, per_pitch = per_pitch,
             predictions = predictions),
        "data/processed/time_correlated_tracking_simulation.rds")
message("Simulation only: retrospective fitted trajectory and hypothetical noise.")
message("These approximate intervals exclude model/measurement-assumption error.")
