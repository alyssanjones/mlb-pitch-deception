# 16_initial_direction_diagnostic.R
# Run from MLB-Pitcher-Deception repository root.
# Controlled comparison: release/context vs +spin vs +fitted direction.
# All three models train/test on precisely the same complete-case pitches.
# WARNING: vx0/vy0/vz0 are Statcast fitted trajectory coefficients. The
# direction-enhanced model is a RETROSPECTIVE HIGH-INFORMATION DIAGNOSTIC,
# not a batter-available or leakage-free prediction model.

library(tidyverse)
library(mgcv)

april_path <- "data/statcast_april_2025.rds"
may_dates <- seq(as.Date("2025-05-08"), as.Date("2025-05-14"), by = "day")
may_paths <- file.path("data/may_daily", paste0(may_dates, ".rds"))
all_paths <- c(april_path, may_paths)
if (!all(file.exists(all_paths))) {
  stop("Missing files: ", paste(all_paths[!file.exists(all_paths)], collapse = ", "))
}

base_vars <- c("balls", "strikes", "stand", "p_throws", "release_pos_x",
               "release_pos_y", "release_pos_z", "release_speed")
spin_vars <- c("release_spin_rate", "spin_axis")
direction_vars <- c("vx0", "vy0", "vz0")
numeric_vars <- c("release_pos_x", "release_pos_y", "release_pos_z",
                  "release_speed", spin_vars, direction_vars,
                  "plate_x", "plate_z")
id_vars <- c("game_date", "game_pk", "at_bat_number", "pitch_number")
required <- c(id_vars, base_vars, spin_vars, direction_vars, "plate_x", "plate_z")

prepare <- function(raw, label) {
  missing <- setdiff(required, names(raw))
  if (length(missing)) stop(label, " missing columns: ", paste(missing, collapse = ", "))
  raw %>%
    mutate(game_date = as.Date(game_date)) %>%
    filter(if_all(all_of(required), ~ !is.na(.x))) %>%
    filter(if_all(all_of(numeric_vars), is.finite),
           stand %in% c("L", "R"), p_throws %in% c("L", "R"),
           release_speed > 0, release_spin_rate >= 0, abs(vy0) > 1) %>%
    mutate(
      stand = factor(stand, levels = c("L", "R")),
      p_throws = factor(p_throws, levels = c("L", "R")),
      spin_x = release_spin_rate * cos(spin_axis * pi / 180),
      spin_z = release_spin_rate * sin(spin_axis * pi / 180),
      # Ratios approximately encode launch angles, independent of scale.
      # NOT independent pre-decision measurements: fitted vx0/vy0/vz0.
      horizontal_slope = vx0 / (-vy0),
      vertical_slope = vz0 / (-vy0)
    ) %>%
    filter(is.finite(horizontal_slope), is.finite(vertical_slope))
}

raw_april <- readRDS(april_path)
raw_may <- purrr::map_dfr(may_paths, readRDS)
april <- prepare(raw_april, "April")
may <- prepare(raw_may, "May 8-14")
stopifnot(nrow(april) > 0, nrow(may) > 0,
          all(april$game_date >= as.Date("2025-04-01") &
                april$game_date <= as.Date("2025-04-30")),
          all(may$game_date %in% may_dates),
          !anyDuplicated(april[id_vars[-1]]),
          !anyDuplicated(may[id_vars[-1]]))

coverage <- tibble(period = c("April", "May 8-14"),
                   raw_pitches = c(nrow(raw_april), nrow(raw_may)),
                   eligible_pitches = c(nrow(april), nrow(may))) %>%
  mutate(coverage_pct = 100 * eligible_pitches / raw_pitches)
print(coverage, width = Inf)

train <- filter(april, game_date <= as.Date("2025-04-20"))
dev <- filter(april, game_date >= as.Date("2025-04-21"),
              game_date <= as.Date("2025-04-25"))
check <- filter(april, game_date >= as.Date("2025-04-26"))
stopifnot(nrow(train) > 1000, nrow(dev) > 0, nrow(check) > 0)

f_release <- ~ balls + strikes + stand + p_throws +
  s(release_pos_x, k = 8) + s(release_pos_y, k = 8) +
  s(release_pos_z, k = 8) + s(release_speed, k = 8)
f_spin <- update(f_release, ~ . + s(spin_x, spin_z, k = 30))
f_direction <- update(f_spin, ~ . +
                        s(horizontal_slope, vertical_slope, k = 30))

fit_pair <- function(formula) {
  list(x = mgcv::gam(update(formula, plate_x ~ .),
                     data = train, method = "REML"),
       z = mgcv::gam(update(formula, plate_z ~ .),
                     data = train, method = "REML"))
}

message("Fitting three GAM pairs on ", nrow(train), " identical training pitches.")
fits <- list(
  `Release/context` = fit_pair(f_release),
  `Release + spin` = fit_pair(f_spin),
  `Release + spin + fitted direction` = fit_pair(f_direction)
)

score <- function(data, fit, period, model) {
  pred_x <- as.numeric(predict(fit$x, newdata = data))
  pred_z <- as.numeric(predict(fit$z, newdata = data))
  if (any(!is.finite(pred_x)) || any(!is.finite(pred_z))) {
    stop("Invalid predictions: ", period, " / ", model)
  }
  error_x <- pred_x - data$plate_x
  error_z <- pred_z - data$plate_z
  tibble(period, model, pitches = nrow(data),
         horizontal_mae_in = 12 * mean(abs(error_x)),
         vertical_mae_in = 12 * mean(abs(error_z)),
         location_mae_in = 12 * mean(sqrt(error_x^2 + error_z^2)),
         location_rmse_in = 12 * sqrt(mean(error_x^2 + error_z^2)))
}

periods <- list(`April 21-25 (development)` = dev,
                `April 26-30 (check)` = check,
                `May 8-14 (previously examined)` = may)
direction_results <- purrr::imap_dfr(periods, function(data, period) {
  purrr::imap_dfr(fits, function(fit, name) score(data, fit, period, name))
})
print(direction_results, n = Inf, width = Inf)

comparison <- direction_results %>%
  select(period, model, location_mae_in) %>%
  pivot_wider(names_from = model, values_from = location_mae_in) %>%
  mutate(
    spin_gain_in = `Release/context` - `Release + spin`,
    direction_gain_in = `Release + spin` - `Release + spin + fitted direction`,
    direction_gain_pct = 100 * direction_gain_in / `Release + spin`
  )
print(comparison, n = Inf, width = Inf)

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
saveRDS(list(coverage = coverage, performance = direction_results,
             comparison = comparison),
        "data/processed/initial_direction_diagnostic.rds")
message("WARNING: Fitted direction uses retrospective trajectory information.")
message("May 8-14 has already been examined, so it is not a final untouched test.")
