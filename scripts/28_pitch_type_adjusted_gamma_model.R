
# ============================================================
# 28_pitch_type_adjusted_gamma_model.R
# MLB Pitcher Deception Research
#
# Purpose:
# Test whether pitcher-level differences in location prediction
# error persist after adjusting for pitch type.
#
# H1:
# H0: Pitcher random-effect variance = 0
# H1: Pitcher random-effect variance > 0
#
# Methods:
# - Gamma mixed-effects regression
# - Expected-error offset
# - Pitch-type fixed effects
# - Pitcher and game random intercepts
# - Parametric bootstrap variance-component test
# - Residual diagnostics and ranking sensitivity
#
# IMPORTANT:
# Pitch type is used only as a retrospective adjustment.
# This analysis does NOT directly measure batter perception.
# ============================================================


# ------------------------------------------------------------
# 1. LOAD PACKAGES
# ------------------------------------------------------------

library(tidyverse)
library(glmmTMB)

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
# 2. LOAD RESULTS FROM FILES 23-27
# ------------------------------------------------------------

pitch_data_28 <- readRDS(
  "data/processed/adaptive_location_pitch_scores.rds"
)

results_24_28 <- readRDS(
  "data/processed/pitcher_unpredictability_results.rds"
)

results_25_28 <- readRDS(
  "data/processed/pitcher_score_uncertainty.rds"
)

results_27_28 <- readRDS(
  "data/processed/gamma_mixed_model_sensitivity.rds"
)

calibration_ratio_28 <- results_24_28$calibration_ratio

stopifnot(
  is.finite(calibration_ratio_28),
  calibration_ratio_28 > 0
)


# ------------------------------------------------------------
# 3. RECREATE THE SAME GAMMA-MODEL SAMPLE
# ------------------------------------------------------------

# File 25 defined 177 eligible pitchers:
# - At least 50 pitches
# - At least 3 games
# - At least 15 pitches in both periods
#
# Use the exact same pitcher population as File 27.

eligible_ids_28 <- as.character(
  results_25_28$pitcher_rankings$pitcher
)

model_data_28 <- pitch_data_28 %>%
  mutate(
    pitcher_id = as.character(pitcher),
    
    expected_error_in =
      predicted_scale_in * calibration_ratio_28,
    
    excess_error_in =
      location_error_in - expected_error_in
  ) %>%
  filter(
    pitcher_id %in% eligible_ids_28
  ) %>%
  mutate(
    pitcher = factor(pitcher_id),
    game_pk = factor(game_pk),
    period = factor(period)
  ) %>%
  droplevels()

# Gamma regression requires positive location errors.
# Stop rather than silently dropping observations.

invalid_rows_28 <- model_data_28 %>%
  filter(
    !is.finite(location_error_in) |
      location_error_in <= 0 |
      !is.finite(expected_error_in) |
      expected_error_in <= 0
  )

if (nrow(invalid_rows_28) > 0) {
  stop(
    "Invalid Gamma response or offset values detected: ",
    nrow(invalid_rows_28)
  )
}

# Verify an identical sample to File 27.

stopifnot(
  nrow(model_data_28) ==
    results_27_28$sample_summary$pitches,
  
  n_distinct(model_data_28$pitcher) ==
    results_27_28$sample_summary$pitchers
)

cat("\nMODEL SAMPLE\n")

model_data_28 %>%
  summarise(
    pitches = n(),
    pitchers = n_distinct(pitcher),
    games = n_distinct(game_pk),
    missing_pitch_types = sum(is.na(pitch_type))
  ) %>%
  print(width = Inf)


# ------------------------------------------------------------
# 4. GROUP INFREQUENT PITCH TYPES
# ------------------------------------------------------------

# Infrequent or missing pitch types are labeled "Other".
# This retains the same evaluation pitches as File 27.
#
# Grouping avoids unstable fixed effects for categories
# with extremely few observations.

common_pitch_types_28 <- model_data_28 %>%
  count(pitch_type) %>%
  filter(
    !is.na(pitch_type),
    n >= 200
  ) %>%
  pull(pitch_type)

model_data_28 <- model_data_28 %>%
  mutate(
    pitch_type_grouped = if_else(
      !is.na(pitch_type) &
        pitch_type %in% common_pitch_types_28,
      pitch_type,
      "Other"
    ),
    
    pitch_type_grouped = factor(
      pitch_type_grouped,
      levels = c(
        sort(common_pitch_types_28),
        "Other"
      )
    )
  )

cat("\nPITCH-TYPE COUNTS\n")

model_data_28 %>%
  count(pitch_type_grouped, sort = TRUE) %>%
  print(n = Inf, width = Inf)

stopifnot(
  all(!is.na(model_data_28$pitch_type_grouped))
)


# ------------------------------------------------------------
# 5. FIT THE ORIGINAL GAMMA SPECIFICATION
# ------------------------------------------------------------

# Refit the original specification on the exact same data.
# This allows direct comparison with the adjusted models.

gamma_original_28 <- glmmTMB(
  location_error_in ~
    offset(log(expected_error_in)) +
    period +
    (1 | pitcher) +
    (1 | game_pk),
  
  data = model_data_28,
  family = Gamma(link = "log")
)


# ------------------------------------------------------------
# 6. FIT THE PITCH-TYPE-ADJUSTED NULL MODEL
# ------------------------------------------------------------

# H0: No pitcher-specific variance after adjusting
# for pitch type and game-level variation.

gamma_adjusted_null_28 <- glmmTMB(
  location_error_in ~
    offset(log(expected_error_in)) +
    period +
    pitch_type_grouped +
    (1 | game_pk),
  
  data = model_data_28,
  family = Gamma(link = "log")
)


# ------------------------------------------------------------
# 7. FIT THE PITCH-TYPE-ADJUSTED FULL MODEL
# ------------------------------------------------------------

# H1: Pitcher-specific variance remains after
# accounting for pitch type and game effects.

gamma_adjusted_full_28 <- glmmTMB(
  location_error_in ~
    offset(log(expected_error_in)) +
    period +
    pitch_type_grouped +
    (1 | pitcher) +
    (1 | game_pk),
  
  data = model_data_28,
  family = Gamma(link = "log")
)

# ------------------------------------------------------------
# 8. CHECK MODEL CONVERGENCE
# ------------------------------------------------------------

models_28 <- list(
  "Original Gamma" = gamma_original_28,
  "Pitch-adjusted null" = gamma_adjusted_null_28,
  "Pitch-adjusted full" = gamma_adjusted_full_28
)

# Verify all three are fitted glmmTMB objects
stopifnot(
  all(vapply(
    models_28,
    function(x) inherits(x, "glmmTMB"),
    logical(1)
  ))
)

# Extract convergence information without name conflicts
convergence_28 <- purrr::imap_dfr(
  models_28,
  function(fitted_model, model_name) {
    
    tibble(
      model = model_name,
      convergence_code = fitted_model$fit$convergence,
      positive_definite_hessian =
        isTRUE(fitted_model$sdr$pdHess)
    )
  }
)

cat("\nMODEL CONVERGENCE\n")

print(convergence_28, width = Inf)

if (
  any(convergence_28$convergence_code != 0) ||
  any(!convergence_28$positive_definite_hessian)
) {
  stop(
    "At least one Gamma model failed convergence checks."
  )
}

# ------------------------------------------------------------
# 9. COMPARE MODEL FIT
# ------------------------------------------------------------

fit_comparison_28 <- purrr::imap_dfr(
  models_28,
  function(fitted_model, model_name) {
    
    tibble(
      model = model_name,
      log_likelihood = as.numeric(
        logLik(fitted_model)
      ),
      aic = AIC(fitted_model),
      parameters = attr(
        logLik(fitted_model),
        "df"
      )
    )
  }
) %>%
  arrange(aic)

cat("\nMODEL FIT COMPARISON\n")

print(
  fit_comparison_28,
  n = Inf,
  width = Inf
)

# ------------------------------------------------------------
# 10. COMPARE PITCHER VARIANCE
# ------------------------------------------------------------

# Extract random-effect standard deviations from
# the original and adjusted full models.
#
# These are log-scale effects, not squared inches.

get_random_sd_28 <- function(model, group_name) {
  
  vc <- VarCorr(model)$cond[[group_name]]
  
  as.numeric(
    attr(vc, "stddev")[1]
  )
}

variance_comparison_28 <- tibble(
  model = c(
    "Original Gamma",
    "Pitch-adjusted Gamma"
  ),
  
  pitcher_sd = c(
    get_random_sd_28(gamma_original_28, "pitcher"),
    get_random_sd_28(gamma_adjusted_full_28, "pitcher")
  ),
  
  game_sd = c(
    get_random_sd_28(gamma_original_28, "game_pk"),
    get_random_sd_28(gamma_adjusted_full_28, "game_pk")
  )
) %>%
  mutate(
    pitcher_variance = pitcher_sd^2,
    game_variance = game_sd^2
  )

cat("\nVARIANCE COMPARISON\n")

print(
  variance_comparison_28,
  width = Inf
)

pitcher_variance_change_28 <- 100 * (
  variance_comparison_28$pitcher_variance[2] -
    variance_comparison_28$pitcher_variance[1]
) / variance_comparison_28$pitcher_variance[1]

cat(
  "\nPitcher variance change after pitch adjustment:",
  round(pitcher_variance_change_28, 2),
  "%\n"
)


# ------------------------------------------------------------
# 11. LIKELIHOOD-RATIO TEST FOR H1
# ------------------------------------------------------------

# Compare adjusted null vs adjusted full.
#
# Both contain pitch_type_grouped.
# The only difference is the pitcher random intercept.
#
# A standard chi-square reference is not ideal because
# the variance parameter is bounded below by zero.

observed_lr_28 <- max(
  0,
  2 * (
    as.numeric(logLik(gamma_adjusted_full_28)) -
      as.numeric(logLik(gamma_adjusted_null_28))
  )
)

cat(
  "\nAdjusted likelihood-ratio statistic:",
  observed_lr_28,
  "\n"
)


# ------------------------------------------------------------
# 12. PARAMETRIC BOOTSTRAP UNDER THE ADJUSTED NULL
# ------------------------------------------------------------

# Simulate responses under the pitch-adjusted null model.
# Refit the adjusted null and full models for each simulation.
#
# Start with 99 attempts as a diagnostic run.
#
# If the distributional diagnostics are acceptable,
# a later experiment can use more repetitions.
#
# This test remains conditional on the fitted model,
# its distribution, and the error-model offset.

set.seed(2025)

bootstrap_reps_28 <- 99L

bootstrap_lr_28 <- rep(
  NA_real_,
  bootstrap_reps_28
)

for (b in seq_len(bootstrap_reps_28)) {
  
  simulated_response <- simulate(
    gamma_adjusted_null_28,
    nsim = 1
  )[[1]]
  
  simulation_data <- model_data_28
  
  simulation_data$location_error_in <-
    as.numeric(simulated_response)
  
  bootstrap_lr_28[b] <- tryCatch({
    
    sim_null <- update(
      gamma_adjusted_null_28,
      data = simulation_data
    )
    
    sim_full <- update(
      gamma_adjusted_full_28,
      data = simulation_data
    )
    
    if (
      sim_null$fit$convergence != 0 ||
      sim_full$fit$convergence != 0 ||
      !isTRUE(sim_null$sdr$pdHess) ||
      !isTRUE(sim_full$sdr$pdHess)
    ) {
      
      NA_real_
      
    } else {
      
      max(
        0,
        2 * (
          as.numeric(logLik(sim_full)) -
            as.numeric(logLik(sim_null))
        )
      )
    }
    
  }, error = function(e) {
    
    warning(
      "Bootstrap iteration ",
      b,
      " failed: ",
      conditionMessage(e)
    )
    
    NA_real_
  })
  
  if (b %% 20 == 0) {
    message(
      "Completed ",
      b,
      " of ",
      bootstrap_reps_28,
      " bootstrap attempts."
    )
  }
}

valid_bootstrap_28 <- bootstrap_lr_28[
  is.finite(bootstrap_lr_28)
]

if (
  length(valid_bootstrap_28) <
  0.90 * bootstrap_reps_28
) {
  stop(
    "More than 10% of bootstrap refits failed. ",
    "Inspect the failed fits before interpreting inference."
  )
}

bootstrap_p_28 <- (
  1 + sum(valid_bootstrap_28 >= observed_lr_28)
) / (
  1 + length(valid_bootstrap_28)
)

hypothesis_test_28 <- tibble(
  observed_lr = observed_lr_28,
  
  attempted_repetitions = bootstrap_reps_28,
  
  valid_repetitions = length(valid_bootstrap_28),
  
  failed_repetitions =
    bootstrap_reps_28 - length(valid_bootstrap_28),
  
  bootstrap_p_value = bootstrap_p_28
)

cat("\nPITCH-ADJUSTED H1 TEST\n")

print(
  hypothesis_test_28,
  width = Inf
)


# ------------------------------------------------------------
# 13. EXTRACT ADJUSTED PITCHER EFFECTS
# ------------------------------------------------------------

# Random effects are relative effects on the log scale.
#
# exp(effect) is an approximate multiplicative factor
# for expected location error, conditional on the model.
#
# These are partially pooled exploratory estimates.

adjusted_effects_raw_28 <- ranef(
  gamma_adjusted_full_28
)$cond$pitcher

adjusted_pitcher_effects_28 <- tibble(
  pitcher = rownames(adjusted_effects_raw_28),
  
  adjusted_log_effect =
    as.numeric(adjusted_effects_raw_28[, 1])
) %>%
  mutate(
    adjusted_multiplier = exp(adjusted_log_effect),
    
    adjusted_percent_difference =
      100 * (adjusted_multiplier - 1)
  )

pitcher_counts_28 <- model_data_28 %>%
  group_by(pitcher) %>%
  summarise(
    pitches = n(),
    games = n_distinct(game_pk),
    .groups = "drop"
  ) %>%
  mutate(
    pitcher = as.character(pitcher)
  )

adjusted_rankings_28 <- adjusted_pitcher_effects_28 %>%
  left_join(
    pitcher_counts_28,
    by = "pitcher"
  ) %>%
  arrange(desc(adjusted_log_effect)) %>%
  mutate(
    adjusted_rank = row_number()
  )

cat("\nTOP 15 PITCH-ADJUSTED PITCHER EFFECTS\n")

adjusted_rankings_28 %>%
  slice_head(n = 15) %>%
  print(
    n = Inf,
    width = Inf
  )


# ------------------------------------------------------------
# 14. COMPARE WITH FILE 27 RANKINGS
# ------------------------------------------------------------

original_rankings_28 <- results_27_28$gamma_rankings %>%
  transmute(
    pitcher = as.character(pitcher),
    original_rank = gamma_rank,
    original_log_effect = gamma_log_effect
  )

ranking_comparison_28 <- adjusted_rankings_28 %>%
  left_join(
    original_rankings_28,
    by = "pitcher"
  ) %>%
  mutate(
    rank_change =
      original_rank - adjusted_rank
  )

rank_agreement_28 <- ranking_comparison_28 %>%
  summarise(
    pitchers = n(),
    
    spearman_correlation = cor(
      original_rank,
      adjusted_rank,
      method = "spearman"
    ),
    
    pearson_correlation = cor(
      original_log_effect,
      adjusted_log_effect
    )
  )

cat("\nPITCHER RANK AGREEMENT\n")

print(
  rank_agreement_28,
  width = Inf
)

cat("\nTOP 15 RANKING COMPARISON\n")

ranking_comparison_28 %>%
  arrange(adjusted_rank) %>%
  slice_head(n = 15) %>%
  select(
    pitcher,
    pitches,
    games,
    original_rank,
    adjusted_rank,
    rank_change,
    adjusted_percent_difference
  ) %>%
  print(
    n = Inf,
    width = Inf
  )


# ------------------------------------------------------------
# 15. SIMULATION-BASED RESIDUAL DIAGNOSTICS
# ------------------------------------------------------------

# Compare Gamma model fit before and after pitch adjustment.
#
# DHARMa residual tests evaluate:
# - Uniformity
# - Dispersion
# - Outlier frequency
#
# Neither a lower AIC nor a significant likelihood-ratio
# statistic proves that model assumptions are satisfied.

if (requireNamespace("DHARMa", quietly = TRUE)) {
  
  set.seed(2025)
  
  residuals_original_28 <- DHARMa::simulateResiduals(
    fittedModel = gamma_original_28,
    n = 250,
    plot = FALSE
  )
  
  residuals_adjusted_28 <- DHARMa::simulateResiduals(
    fittedModel = gamma_adjusted_full_28,
    n = 250,
    plot = FALSE
  )
  
  summarize_dharma_28 <- function(residual_object,
                                  model_name) {
    
    uniformity_test <- DHARMa::testUniformity(
      residual_object,
      plot = FALSE
    )
    
    dispersion_test <- DHARMa::testDispersion(
      residual_object,
      plot = FALSE
    )
    
    outlier_test <- DHARMa::testOutliers(
      residual_object,
      plot = FALSE
    )
    
    tibble(
      model = model_name,
      
      uniformity_p = uniformity_test$p.value,
      
      dispersion_statistic =
        unname(dispersion_test$statistic),
      
      dispersion_p = dispersion_test$p.value,
      
      outlier_p = outlier_test$p.value
    )
  }
  
  residual_comparison_28 <- bind_rows(
    summarize_dharma_28(
      residuals_original_28,
      "Original Gamma"
    ),
    
    summarize_dharma_28(
      residuals_adjusted_28,
      "Pitch-adjusted Gamma"
    )
  )
  
  cat("\nDHARMA RESIDUAL COMPARISON\n")
  
  print(
    residual_comparison_28,
    width = Inf
  )
  
  png(
    "figures/figure_10_pitch_adjusted_gamma_diagnostics.png",
    width = 2400,
    height = 1400,
    res = 250
  )
  
  plot(residuals_adjusted_28)
  
  dev.off()
  
} else {
  
  residual_comparison_28 <- NULL
  
  message(
    "DHARMa not installed; residual tests skipped."
  )
}


# ------------------------------------------------------------
# 16. SAVE RESULTS
# ------------------------------------------------------------

saveRDS(
  list(
    original_model = gamma_original_28,
    
    adjusted_null = gamma_adjusted_null_28,
    
    adjusted_full = gamma_adjusted_full_28,
    
    convergence = convergence_28,
    
    fit_comparison = fit_comparison_28,
    
    variance_comparison = variance_comparison_28,
    
    pitcher_variance_change_pct =
      pitcher_variance_change_28,
    
    hypothesis_test = hypothesis_test_28,
    
    bootstrap_lr = bootstrap_lr_28,
    
    adjusted_rankings = adjusted_rankings_28,
    
    ranking_comparison = ranking_comparison_28,
    
    rank_agreement = rank_agreement_28,
    
    residual_comparison = residual_comparison_28
  ),
  
  "data/processed/pitch_type_adjusted_gamma_results.rds"
)

cat("\nFile 28 completed successfully.\n")








# ------------------------------------------------------------
# FILE 28: PITCH-TYPE ADJUSTMENT MODEL COMPARISON
# ------------------------------------------------------------

print(
  fit_comparison_28,
  n = Inf,
  width = Inf
)

# Compare original and pitch-adjusted full models
# They use identical observations and differ only
# in their pitch-type fixed effects.

pitch_type_fit_test_28 <- anova(
  gamma_original_28,
  gamma_adjusted_full_28
)

print(pitch_type_fit_test_28)
