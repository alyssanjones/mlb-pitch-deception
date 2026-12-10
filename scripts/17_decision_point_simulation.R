# 17_decision_point_simulation.R
# Run from MLB-Pitcher-Deception repository root.
# SIMULATION STUDY ONLY. Synthetic observations are generated from Statcast's
# retrospective full-flight-fitted trajectory coefficients. They are NOT
# independently measured Hawk-Eye samples or batter-visible information.
# No pitcher deception rankings should be calculated from these results.

library(tidyverse)

set.seed(20251028)

# Initial, quick experiment. Increase max_pitches only after verifying output.
max_pitches <- 300L
sample_hz <- 100                       # Hypothetical observation frequency
decision_windows <- c(0.150, 0.175, 0.200)  # Seconds BEFORE plate crossing
noise_inches <- c(0, 0.25, 0.50, 1.00)       # Assumed per-coordinate SD
replicates <- 3L                      # Multiple noise realizations per pitch
y_plate <- 1.417                      # 2025 front-of-plate reference, feet

may_dates <- seq(as.Date("2025-05-08"), as.Date("2025-05-14"), by = "day")
may_files <- file.path("data/may_daily", paste0(may_dates, ".rds"))
if (!all(file.exists(may_files))) {
  stop("Missing May daily files: ",
       paste(may_files[!file.exists(may_files)], collapse = ", "))
}

raw <- purrr::map_dfr(may_files, readRDS)
required <- c("game_pk", "at_bat_number", "pitch_number", "game_date",
              "release_pos_x", "release_pos_y", "release_pos_z",
              "vx0", "vy0", "vz0", "ax", "ay", "az",
              "plate_x", "plate_z")
missing <- setdiff(required, names(raw))
if (length(missing)) stop("Missing Statcast fields: ", paste(missing, collapse = ", "))

# Reconstruct the retrospective quadratic path at the conventional y=50 ft
# reference. This source path is the simulation's ground truth, not new data.
eligible <- raw %>%
  mutate(game_date = as.Date(game_date)) %>%
  filter(if_all(all_of(required), ~ !is.na(.x))) %>%
  filter(if_all(all_of(c("release_pos_x", "release_pos_y", "release_pos_z",
                           "vx0", "vy0", "vz0", "ax", "ay", "az",
                           "plate_x", "plate_z")), is.finite)) %>%
  mutate(
    disc_plate = vy0^2 - 2 * ay * (50 - y_plate),
    disc_release = vy0^2 - 2 * ay * (50 - release_pos_y)
  ) %>%
  filter(abs(ay) > 1e-6, disc_plate >= 0, disc_release >= 0) %>%
  mutate(
    t_plate = (-vy0 - sqrt(disc_plate)) / ay,
    t_release = (-vy0 - sqrt(disc_release)) / ay,
    x0 = release_pos_x - vx0 * t_release - 0.5 * ax * t_release^2,
    z0 = release_pos_z - vz0 * t_release - 0.5 * az * t_release^2,
    t_flight = t_plate - t_release
  ) %>%
  filter(is.finite(t_plate), is.finite(t_release),
         t_release < 0, t_plate > 0, t_plate < 1,
         t_flight > max(decision_windows) + 0.10) %>%
  distinct(game_pk, at_bat_number, pitch_number, .keep_all = TRUE)

if (nrow(eligible) < 50) stop("Too few reconstructable pitches.")
pitches <- eligible %>% slice_sample(n = min(max_pitches, nrow(eligible))) %>%
  mutate(sim_pitch_id = row_number())

# Reconstruct coordinate at any absolute time t (seconds relative to y=50ft).
position_at <- function(p, t) {
  cbind(x = p$x0 + p$vx0 * t + 0.5 * p$ax * t^2,
        y = 50 + p$vy0 * t + 0.5 * p$ay * t^2,
        z = p$z0 + p$vz0 * t + 0.5 * p$az * t^2)
}

# Predict plate-crossing time from the noisy, PRE-DECISION y observations.
# This deliberately avoids supplying the true full-flight t_plate to models.
# Fits x(t), y(t), and z(t) separately using OLS on observed samples only.
predict_endpoint <- function(observations, degree, last_t) {
  if (nrow(observations) < if (degree == 2) 6 else 4) {
    return(c(pred_x = NA_real_, pred_z = NA_real_))
  }
  form <- if (degree == 1) value ~ time else value ~ time + I(time^2)
  fit_axis <- function(axis) {
    d <- tibble(time = observations$time, value = observations[[axis]])
    stats::lm(form, data = d)
  }
  fit_y <- fit_axis("y")
  f <- function(t) {
    as.numeric(predict(fit_y, newdata = data.frame(time = t))) - y_plate
  }
  # Search only AFTER the last observation, for at most 0.45 additional sec.
  lower <- last_t + 1e-6
  upper <- last_t + 0.45
  if (!is.finite(f(lower)) || !is.finite(f(upper)) ||
      f(lower) * f(upper) > 0) {
    return(c(pred_x = NA_real_, pred_z = NA_real_))
  }
  t_cross <- tryCatch(uniroot(f, c(lower, upper), tol = 1e-8)$root,
                      error = function(e) NA_real_)
  if (!is.finite(t_cross)) return(c(pred_x = NA_real_, pred_z = NA_real_))
  c(pred_x = as.numeric(predict(fit_axis("x"),
                               newdata = data.frame(time = t_cross))),
    pred_z = as.numeric(predict(fit_axis("z"),
                               newdata = data.frame(time = t_cross))))
}

# For every pitch, stop observations at the decision point, add independent
# Gaussian measurement noise, and extrapolate WITHOUT seeing later points.
simulate_pitch <- function(i, window, noise_in, replicate_id) {
  p <- pitches[i, ]
  t_cut <- p$t_plate - window             # Oracle cut time defines scenario ONLY
  # Regular assumed sample times, capped at the true cutoff. Sampling starts
  # at release; a noisy observation at t_cut is additionally included.
  times <- seq(p$t_release, t_cut, by = 1 / sample_hz)
  times <- sort(unique(c(times, t_cut)))
  truth <- position_at(p, times)
  noise_ft <- noise_in / 12
  observations <- tibble(
    time = times,
    x = truth[, "x"] + rnorm(length(times), sd = noise_ft),
    y = truth[, "y"] + rnorm(length(times), sd = noise_ft),
    z = truth[, "z"] + rnorm(length(times), sd = noise_ft)
  )
  cv <- predict_endpoint(observations, degree = 1, last_t = t_cut)
  ca <- predict_endpoint(observations, degree = 2, last_t = t_cut)
  tibble(
    sim_pitch_id = p$sim_pitch_id, decision_window_ms = round(1000 * window),
    noise_sd_in = noise_in, replicate = replicate_id,
    observations = nrow(observations),
    model = c("Constant velocity", "Constant acceleration"),
    pred_x = c(cv["pred_x"], ca["pred_x"]),
    pred_z = c(cv["pred_z"], ca["pred_z"]),
    # Evaluate against RECORDED plate coordinates, not synthetic end points.
    actual_x = p$plate_x, actual_z = p$plate_z
  )
}

grid <- tidyr::crossing(
  pitch_index = seq_len(nrow(pitches)),
  window = decision_windows,
  noise = noise_inches,
  replicate_id = seq_len(replicates)
)
message("Simulating ", nrow(pitches), " pitches and ", nrow(grid),
        " pitch/scenario/replicate combinations...")
sim_predictions <- purrr::pmap_dfr(grid, function(pitch_index, window,
                                                  noise, replicate_id) {
  simulate_pitch(pitch_index, window, noise, replicate_id)
}) %>%
  mutate(
    valid_prediction = is.finite(pred_x) & is.finite(pred_z),
    error_x_in = 12 * (pred_x - actual_x),
    error_z_in = 12 * (pred_z - actual_z),
    location_error_in = sqrt(error_x_in^2 + error_z_in^2)
  )

simulation_summary <- sim_predictions %>%
  group_by(decision_window_ms, noise_sd_in, model) %>%
  summarise(
    attempts = n(), valid = sum(valid_prediction),
    coverage_pct = 100 * valid / attempts,
    horizontal_mae_in = if (valid > 0) mean(abs(error_x_in[valid_prediction])) else NA_real_,
    vertical_mae_in = if (valid > 0) mean(abs(error_z_in[valid_prediction])) else NA_real_,
    location_mae_in = if (valid > 0) mean(location_error_in[valid_prediction]) else NA_real_,
    location_rmse_in = if (valid > 0) sqrt(mean(location_error_in[valid_prediction]^2)) else NA_real_,
    .groups = "drop"
  ) %>% arrange(decision_window_ms, noise_sd_in, model)

print(simulation_summary, n = Inf, width = Inf)
message("Coverage matters: invalid extrapolations are not silently scored as zero error.")

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
saveRDS(list(settings = list(max_pitches = max_pitches,
                             sample_hz = sample_hz,
                             decision_windows = decision_windows,
                             noise_inches = noise_inches,
                             replicates = replicates,
                             seed = 20251028),
             pitch_ids = pitches %>% select(sim_pitch_id, game_pk,
                                            at_bat_number, pitch_number),
             summary = simulation_summary,
             predictions = sim_predictions),
        "data/processed/decision_point_simulation.rds")

message("SIMULATION ONLY: synthetic early positions come from full-flight fits.")
message("Noise levels are assumptions, not documented Hawk-Eye error estimates.")
message("No pitcher DPDS or real-world deception claims can be made from this output.")
