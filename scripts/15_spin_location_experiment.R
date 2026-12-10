# 15_spin_location_experiment.R
# Run from project root. Does not overwrite previously trained models.
# Compare release/context GAM against release/context + spin GAM.
# BOTH models train and score on exactly the same complete-case pitches.
# NOTE: Statcast spin/release fields may be estimated from tracking data;
# this is a retrospective release-information experiment, NOT a verified
# leakage-free batter perception model.

library(tidyverse)
library(mgcv)

april_file <- "data/statcast_april_2025.rds"
may_dates <- seq(as.Date("2025-05-08"), as.Date("2025-05-14"), by = "day")
may_files <- file.path("data/may_daily", paste0(may_dates, ".rds"))
paths <- c(april_file, may_files)
if (!all(file.exists(paths))) {
  stop("Missing data files: ", paste(paths[!file.exists(paths)], collapse = ", "))
}

predictors_base <- c("balls", "strikes", "stand", "p_throws",
                     "release_pos_x", "release_pos_y", "release_pos_z",
                     "release_speed")
predictors_spin <- c("release_spin_rate", "spin_axis")
targets <- c("plate_x", "plate_z")
ids <- c("game_date", "game_pk", "at_bat_number", "pitch_number", "pitcher")
required <- c(ids, predictors_base, predictors_spin, targets)

prepare <- function(raw, label) {
  missing <- setdiff(required, names(raw))
  if (length(missing)) stop(label, " is missing: ", paste(missing, collapse = ", "))
  raw %>%
    mutate(game_date = as.Date(game_date)) %>%
    filter(if_all(all_of(required), ~ !is.na(.x))) %>%
    filter(if_all(all_of(c("release_pos_x", "release_pos_y", "release_pos_z",
                           "release_speed", "release_spin_rate", "spin_axis",
                           "plate_x", "plate_z")), is.finite)) %>%
    filter(release_spin_rate >= 0, release_speed > 0,
           stand %in% c("L", "R"), p_throws %in% c("L", "R")) %>%
    mutate(stand = factor(stand, levels = c("L", "R")),
           p_throws = factor(p_throws, levels = c("L", "R")),
           # Two spin vector components: 0 and 360 degrees agree naturally.
           # This is an encoding of the measured 2D spin axis, not a full
           # 3D angular-velocity vector or a mechanistic force calculation.
           spin_x = release_spin_rate * cos(spin_axis * pi / 180),
           spin_z = release_spin_rate * sin(spin_axis * pi / 180))
}

raw_april <- readRDS(april_file)
raw_may <- purrr::map_dfr(may_files, readRDS)
april <- prepare(raw_april, "April")
may <- prepare(raw_may, "May 8-14")

stopifnot(nrow(april) > 0, nrow(may) > 0,
          all(april$game_date >= as.Date("2025-04-01") &
                april$game_date <= as.Date("2025-04-30")),
          all(may$game_date %in% may_dates),
          !anyDuplicated(april[c("game_pk", "at_bat_number", "pitch_number")]),
          !anyDuplicated(may[c("game_pk", "at_bat_number", "pitch_number")]))

coverage <- tibble(
  period = c("April", "May 8-14"),
  raw_pitches = c(nrow(raw_april), nrow(raw_may)),
  spin_complete_pitches = c(nrow(april), nrow(may))
) %>% mutate(coverage_pct = 100 * spin_complete_pitches / raw_pitches)
print(coverage, width = Inf)

train <- filter(april, game_date <= as.Date("2025-04-20"))
development <- filter(april, game_date >= as.Date("2025-04-21"),
                      game_date <= as.Date("2025-04-25"))
april_check <- filter(april, game_date >= as.Date("2025-04-26"))
stopifnot(nrow(train) > 1000, nrow(development) > 0, nrow(april_check) > 0)

base_formula <- ~ balls + strikes + stand + p_throws +
  s(release_pos_x, k = 8) + s(release_pos_y, k = 8) +
  s(release_pos_z, k = 8) + s(release_speed, k = 8)

# Spin is encoded jointly so spin direction AND rate can affect curvature.
# The smooth learns an empirical relationship, NOT a physical trajectory.
spin_formula <- ~ balls + strikes + stand + p_throws +
  s(release_pos_x, k = 8) + s(release_pos_y, k = 8) +
  s(release_pos_z, k = 8) + s(release_speed, k = 8) +
  s(spin_x, spin_z, k = 30)

fit_locations <- function(formula, data) {
  list(
    x = mgcv::gam(update(formula, plate_x ~ .), data = data, method = "REML"),
    z = mgcv::gam(update(formula, plate_z ~ .), data = data, method = "REML")
  )
}

message("Fitting release/context model on ", nrow(train), " April pitches...")
base_fit <- fit_locations(base_formula, train)
message("Fitting spin-enhanced model on the same April pitches...")
spin_fit <- fit_locations(spin_formula, train)

predict_locations <- function(models, data, name, period) {
  px <- as.numeric(predict(models$x, newdata = data))
  pz <- as.numeric(predict(models$z, newdata = data))
  if (any(!is.finite(px)) || any(!is.finite(pz))) {
    stop("Invalid prediction for: ", name, " / ", period)
  }
  dx <- px - data$plate_x
  dz <- pz - data$plate_z
  tibble(period = period, model = name, pitches = nrow(data),
         horizontal_mae_in = 12 * mean(abs(dx)),
         vertical_mae_in = 12 * mean(abs(dz)),
         location_mae_in = 12 * mean(sqrt(dx^2 + dz^2)),
         location_rmse_in = 12 * sqrt(mean(dx^2 + dz^2)))
}

periods <- list("April 21-25 (development)" = development,
                "April 26-30 (check)" = april_check,
                "May 8-14 (previously examined)" = may)
spin_location_results <- purrr::imap_dfr(periods, function(data, period) {
  bind_rows(
    predict_locations(base_fit, data, "Release/context GAM", period),
    predict_locations(spin_fit, data, "Release/context + spin GAM", period)
  )
})
print(spin_location_results, n = Inf, width = Inf)

spin_improvement <- spin_location_results %>%
  select(period, model, pitches, location_mae_in, location_rmse_in) %>%
  pivot_wider(names_from = model, values_from = c(location_mae_in,
                                                   location_rmse_in)) %>%
  transmute(
    period, pitches,
    base_mae_in = `location_mae_in_Release/context GAM`,
    spin_mae_in = `location_mae_in_Release/context + spin GAM`,
    mae_improvement_in = base_mae_in - spin_mae_in,
    mae_improvement_pct = 100 * mae_improvement_in / base_mae_in,
    base_rmse_in = `location_rmse_in_Release/context GAM`,
    spin_rmse_in = `location_rmse_in_Release/context + spin GAM`
  )
print(spin_improvement, n = Inf, width = Inf)

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
saveRDS(list(coverage = coverage, results = spin_location_results,
             comparison = spin_improvement, predictors_base = predictors_base,
             predictors_spin = predictors_spin),
        "data/processed/spin_location_experiment.rds")

message("Interpretation: May 8-14 is not untouched; use a new final holdout.")
message("Spin and release measurements are not certified pre-decision observations.")
