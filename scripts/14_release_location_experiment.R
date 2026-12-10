# 14_release_location_experiment.R
# Run from the MLB-Pitcher-Deception project root.
# Independent experiment: does release/context information predict plate_x/plate_z?
# This does NOT change the existing strike-classification GAMs.
#
# IMPORTANT: Public Statcast release quantities may themselves be estimated
# using later tracking observations. This is a reduced-information proxy,
# NOT a certified pre-decision or batter-perception model.

library(tidyverse)
library(mgcv)

set.seed(2025)

april_path <- "data/statcast_april_2025.rds"
week2_dates <- seq(as.Date("2025-05-08"), as.Date("2025-05-14"), by = "day")
week2_paths <- file.path("data", "may_daily", paste0(week2_dates, ".rds"))
input_paths <- c(april_path, week2_paths)
if (!all(file.exists(input_paths))) {
  stop("Missing input files: ", paste(input_paths[!file.exists(input_paths)], collapse = ", "))
}

# No plate location, post-pitch result, fitted acceleration, movement, or
# reconstructed decision-point coordinate is a model predictor.
feature_cols <- c("balls", "strikes", "stand", "p_throws",
                  "release_pos_x", "release_pos_y", "release_pos_z",
                  "release_speed")
target_cols <- c("plate_x", "plate_z")
id_cols <- c("game_date", "game_pk", "at_bat_number", "pitch_number", "pitcher")
required_cols <- c(id_cols, feature_cols, target_cols)

prepare_pitches <- function(raw, label) {
  missing_cols <- setdiff(required_cols, names(raw))
  if (length(missing_cols)) stop(label, " missing: ", paste(missing_cols, collapse = ", "))
  raw %>%
    mutate(game_date = as.Date(game_date)) %>%
    filter(if_all(all_of(required_cols), ~ !is.na(.x))) %>%
    filter(stand %in% c("L", "R"), p_throws %in% c("L", "R")) %>%
    mutate(stand = factor(stand, levels = c("L", "R")),
           p_throws = factor(p_throws, levels = c("L", "R")))
}

april <- prepare_pitches(readRDS(april_path), "April")
may_week2_raw <- purrr::map_dfr(week2_paths, readRDS)
week2 <- prepare_pitches(may_week2_raw, "May 8-14")

stopifnot(
  nrow(april) > 0, nrow(week2) > 0,
  all(april$game_date >= as.Date("2025-04-01") &
        april$game_date <= as.Date("2025-04-30")),
  all(week2$game_date %in% week2_dates),
  !anyDuplicated(april[c("game_pk", "at_bat_number", "pitch_number")]),
  !anyDuplicated(week2[c("game_pk", "at_bat_number", "pitch_number")])
)

train <- filter(april, game_date <= as.Date("2025-04-20"))
dev <- filter(april, game_date >= as.Date("2025-04-21"),
              game_date <= as.Date("2025-04-25"))
april_check <- filter(april, game_date >= as.Date("2025-04-26"))
stopifnot(nrow(train) > 1000, nrow(dev) > 0, nrow(april_check) > 0)

# Both model families use IDENTICAL inputs. Any difference is due to their
# fitted functional form, rather than adding more data to one model.
linear_formula <- ~ balls + strikes + stand + p_throws +
  release_pos_x + release_pos_y + release_pos_z + release_speed
gam_formula <- ~ balls + strikes + stand + p_throws +
  s(release_pos_x, k = 8) + s(release_pos_y, k = 8) +
  s(release_pos_z, k = 8) + s(release_speed, k = 8)

fit_pair <- function(data, formula, family = c("linear", "gam")) {
  family <- match.arg(family)
  xform <- stats::update(formula, plate_x ~ .)
  zform <- stats::update(formula, plate_z ~ .)
  if (family == "linear") {
    list(x = stats::lm(xform, data = data),
         z = stats::lm(zform, data = data))
  } else {
    list(x = mgcv::gam(xform, data = data, method = "REML"),
         z = mgcv::gam(zform, data = data, method = "REML"))
  }
}

linear_models <- fit_pair(train, linear_formula, "linear")
gam_models <- fit_pair(train, gam_formula, "gam")

score_pair <- function(data, models, model_name, period) {
  px <- as.numeric(predict(models$x, newdata = data))
  pz <- as.numeric(predict(models$z, newdata = data))
  if (any(!is.finite(px)) || any(!is.finite(pz))) {
    stop("Nonfinite predictions: ", model_name, " / ", period)
  }
  dx <- px - data$plate_x
  dz <- pz - data$plate_z
  tibble(period = period, model = model_name, pitches = nrow(data),
         horizontal_mae_in = 12 * mean(abs(dx)),
         vertical_mae_in = 12 * mean(abs(dz)),
         location_mae_in = 12 * mean(sqrt(dx^2 + dz^2)),
         location_rmse_in = 12 * sqrt(mean(dx^2 + dz^2)))
}

periods <- list("April 21-25 (development)" = dev,
                "April 26-30 (check)" = april_check,
                "May 8-14 (previously examined)" = week2)
results <- purrr::imap_dfr(periods, function(data, period) {
  bind_rows(score_pair(data, linear_models, "Release/context linear", period),
            score_pair(data, gam_models, "Release/context GAM", period))
})
print(results, n = Inf, width = Inf)

# Full-flight reference: reconstruct the final coordinate from fitted
# velocity/acceleration. This is not a fair predictor comparison, because
# it uses whole-flight trajectory coefficients, so report it separately.
full_flight_reference <- function(data) {
  needed <- c("vx0", "vy0", "vz0", "ax", "ay", "az",
              "release_pos_x", "release_pos_y", "release_pos_z")
  if (!all(needed %in% names(data))) return(NULL)
  d <- data %>% filter(if_all(all_of(needed), ~ is.finite(.x))) %>%
    mutate(y0 = 50, y_plate = 1.417,
           disc_plate = vy0^2 - 2 * ay * (y0 - y_plate),
           disc_release = vy0^2 - 2 * ay * (y0 - release_pos_y)) %>%
    filter(abs(ay) > 1e-6, disc_plate >= 0, disc_release >= 0) %>%
    mutate(t_plate = (-vy0 - sqrt(disc_plate)) / ay,
           t_release = (-vy0 - sqrt(disc_release)) / ay) %>%
    filter(is.finite(t_plate), is.finite(t_release),
           t_plate > 0, t_plate < 1, t_release < 0) %>%
    mutate(x0 = release_pos_x - vx0 * t_release - 0.5 * ax * t_release^2,
           z0 = release_pos_z - vz0 * t_release - 0.5 * az * t_release^2,
           x_reconstructed = x0 + vx0 * t_plate + 0.5 * ax * t_plate^2,
           z_reconstructed = z0 + vz0 * t_plate + 0.5 * az * t_plate^2)
  if (!nrow(d)) return(NULL)
  dx <- d$x_reconstructed - d$plate_x
  dz <- d$z_reconstructed - d$plate_z
  tibble(pitches = nrow(d),
         horizontal_mae_in = 12 * mean(abs(dx)),
         vertical_mae_in = 12 * mean(abs(dz)),
         location_mae_in = 12 * mean(sqrt(dx^2 + dz^2)),
         location_rmse_in = 12 * sqrt(mean(dx^2 + dz^2)))
}

reference <- full_flight_reference(week2)
message("Full-flight reconstruction (different eligible subset; not a fair benchmark):")
print(reference, width = Inf)

# Save explicitly named experiment results; never overwrite old models.
dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
saveRDS(list(model_results = results, full_flight_reference = reference,
             feature_cols = feature_cols,
             train_dates = range(train$game_date),
             evaluation_dates = range(week2$game_date)),
        "data/processed/release_location_experiment.rds")

message("NOTE: May 8-14 has already been used in earlier model development.")
message("Use a newly reserved future test period before claiming final validation.")
message("This is an estimated-release-information model, not a leakage-free DPDS.")
