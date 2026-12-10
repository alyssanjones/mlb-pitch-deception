# 18_tracking_noise_sensitivity.R
# Run from MLB-Pitcher-Deception project root.
# Simulation sensitivity study: sampling frequency + temporal noise structure.
# Synthetic observations originate from FULL-FLIGHT-FITTED Statcast parameters.
# These results do NOT validate batter perception or estimate actual Hawk-Eye error.

library(tidyverse)

set.seed(20251028)

# Start small enough for a laptop; increase only after a successful run.
max_pitches <- 120L
replicates <- 2L
sampling_hz <- c(30, 100, 300)
noise_sd_in <- c(0.25, 0.50, 1.00)
noise_structures <- c("Independent", "Correlated AR1")
ar1_rho <- 0.85               # Hypothetical correlation between successive errors
decision_window <- 0.175     # 175 milliseconds before reconstructed crossing
y_plate <- 1.417             # 2025 front-of-plate coordinate convention

dates <- seq(as.Date("2025-05-08"), as.Date("2025-05-14"), by = "day")
files <- file.path("data/may_daily", paste0(dates, ".rds"))
if (!all(file.exists(files))) {
  stop("Missing daily data: ", paste(files[!file.exists(files)], collapse = ", "))
}
raw <- purrr::map_dfr(files, readRDS)
required <- c("game_pk", "at_bat_number", "pitch_number",
              "release_pos_x", "release_pos_y", "release_pos_z",
              "vx0", "vy0", "vz0", "ax", "ay", "az", "plate_x", "plate_z")
missing <- setdiff(required, names(raw))
if (length(missing)) stop("Missing: ", paste(missing, collapse = ", "))

# Reproduce the same retrospective quadratic as Script 17.
pitches <- raw %>%
  filter(if_all(all_of(required), ~ !is.na(.x))) %>%
  filter(if_all(all_of(c("release_pos_x", "release_pos_y", "release_pos_z",
                           "vx0", "vy0", "vz0", "ax", "ay", "az",
                           "plate_x", "plate_z")), is.finite)) %>%
  mutate(disc_plate = vy0^2 - 2 * ay * (50 - y_plate),
         disc_release = vy0^2 - 2 * ay * (50 - release_pos_y)) %>%
  filter(abs(ay) > 1e-6, disc_plate >= 0, disc_release >= 0) %>%
  mutate(t_plate = (-vy0 - sqrt(disc_plate)) / ay,
         t_release = (-vy0 - sqrt(disc_release)) / ay,
         x0 = release_pos_x - vx0 * t_release - 0.5 * ax * t_release^2,
         z0 = release_pos_z - vz0 * t_release - 0.5 * az * t_release^2) %>%
  filter(is.finite(t_plate), is.finite(t_release), t_release < 0,
         t_plate > 0, t_plate < 1,
         (t_plate - t_release) > decision_window + 0.10) %>%
  distinct(game_pk, at_bat_number, pitch_number, .keep_all = TRUE)
if (nrow(pitches) < 50) stop("Fewer than 50 eligible pitches.")
pitches <- pitches %>% slice_sample(n = min(max_pitches, nrow(pitches))) %>%
  mutate(sim_pitch_id = row_number(),
         synthetic_plate_x = x0 + vx0 * t_plate + 0.5 * ax * t_plate^2,
         synthetic_plate_z = z0 + vz0 * t_plate + 0.5 * az * t_plate^2)

trajectory_xyz <- function(p, t) {
  cbind(x = p$x0 + p$vx0 * t + 0.5 * p$ax * t^2,
        y = 50 + p$vy0 * t + 0.5 * p$ay * t^2,
        z = p$z0 + p$vz0 * t + 0.5 * p$az * t^2)
}

# AR(1) noise with constant marginal SD (rather than increasing variance).
# Independent series have rho=0; correlated series use the selected rho.
draw_noise <- function(n, sd_ft, structure, rho) {
  if (sd_ft == 0) return(rep(0, n))
  if (structure == "Independent") return(rnorm(n, sd = sd_ft))
  out <- numeric(n)
  out[1] <- rnorm(1, sd = sd_ft)
  for (j in 2:n) {
    out[j] <- rho * out[j - 1] +
      rnorm(1, sd = sd_ft * sqrt(1 - rho^2))
  }
  out
}

estimate_plate <- function(obs, degree, last_time) {
  formula <- if (degree == 1) value ~ time else value ~ time + I(time^2)
  fit_axis <- function(axis) {
    lm(formula, data = tibble(time = obs$time, value = obs[[axis]]))
  }
  yfit <- fit_axis("y")
  fy <- function(t) as.numeric(predict(yfit, newdata = data.frame(time = t))) - y_plate
  lower <- last_time + 1e-6
  upper <- last_time + 0.45
  low <- fy(lower)
  high <- fy(upper)
  if (!is.finite(low) || !is.finite(high) || low * high > 0) {
    return(c(x = NA_real_, z = NA_real_))
  }
  t_cross <- tryCatch(uniroot(fy, c(lower, upper), tol = 1e-8)$root,
                      error = function(e) NA_real_)
  if (!is.finite(t_cross)) return(c(x = NA_real_, z = NA_real_))
  c(x = as.numeric(predict(fit_axis("x"), newdata = data.frame(time = t_cross))),
    z = as.numeric(predict(fit_axis("z"), newdata = data.frame(time = t_cross))))
}

run_scenario <- function(pitch_index, hz, noise_in, structure, repetition) {
  p <- pitches[pitch_index, ]
  cutoff <- p$t_plate - decision_window  # Oracle cutoff for simulation design
  times <- seq(p$t_release, cutoff, by = 1 / hz)
  # Do not fabricate an extra sample exactly at the decision point: use only
  # scheduled observation times <= cutoff, as a real camera would.
  if (length(times) < 6) return(tibble())
  truth <- trajectory_xyz(p, times)
  sd_ft <- noise_in / 12
  obs <- tibble(time = times,
                x = truth[, "x"] + draw_noise(length(times), sd_ft, structure, ar1_rho),
                y = truth[, "y"] + draw_noise(length(times), sd_ft, structure, ar1_rho),
                z = truth[, "z"] + draw_noise(length(times), sd_ft, structure, ar1_rho))
  cv <- estimate_plate(obs, 1, max(times))
  ca <- estimate_plate(obs, 2, max(times))
  tibble(sim_pitch_id = p$sim_pitch_id, sampling_hz = hz,
         noise_sd_in = noise_in, noise_structure = structure,
         replicate = repetition, observations = nrow(obs),
         model = c("Constant velocity", "Constant acceleration"),
         pred_x = c(cv["x"], ca["x"]), pred_z = c(cv["z"], ca["z"]),
         synthetic_x = p$synthetic_plate_x,
         synthetic_z = p$synthetic_plate_z,
         recorded_x = p$plate_x, recorded_z = p$plate_z)
}

scenarios <- tidyr::crossing(pitch_index = seq_len(nrow(pitches)),
                             hz = sampling_hz,
                             noise_in = noise_sd_in,
                             structure = noise_structures,
                             repetition = seq_len(replicates))
message("Running ", nrow(scenarios), " scenario repetitions over ",
        nrow(pitches), " pitches. This may take a few minutes.")
predictions <- purrr::pmap_dfr(scenarios, run_scenario) %>%
  mutate(valid = is.finite(pred_x) & is.finite(pred_z),
         synthetic_error_in = 12 * sqrt((pred_x - synthetic_x)^2 +
                                        (pred_z - synthetic_z)^2),
         recorded_error_in = 12 * sqrt((pred_x - recorded_x)^2 +
                                       (pred_z - recorded_z)^2))

summary <- predictions %>%
  group_by(sampling_hz, noise_sd_in, noise_structure, model) %>%
  summarise(
    attempts = n(), valid_predictions = sum(valid),
    coverage_pct = 100 * valid_predictions / attempts,
    synthetic_location_mae_in = if (valid_predictions > 0) {
      mean(synthetic_error_in[valid])
    } else NA_real_,
    recorded_location_mae_in = if (valid_predictions > 0) {
      mean(recorded_error_in[valid])
    } else NA_real_,
    .groups = "drop"
  ) %>% arrange(noise_sd_in, sampling_hz, noise_structure, model)

cat("\nSENSITIVITY SUMMARY (synthetic truth vs recorded Statcast endpoint):\n")
print(summary, n = Inf, width = Inf)

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
saveRDS(list(settings = list(max_pitches = max_pitches,
                             replicates = replicates,
                             sampling_hz = sampling_hz,
                             noise_sd_in = noise_sd_in,
                             noise_structures = noise_structures,
                             ar1_rho = ar1_rho,
                             decision_window = decision_window,
                             seed = 20251028),
             pitch_ids = pitches %>% select(sim_pitch_id, game_pk,
                                            at_bat_number, pitch_number),
             summary = summary, predictions = predictions),
        "data/processed/tracking_noise_sensitivity.rds")
message("SIMULATED observations only; AR1 correlation and noise SD are assumptions.")
message("Zero-noise quadratic fits would recover their quadratic generator exactly.")
message("Do not interpret these as empirical tracking accuracy or pitcher DPDS.")
