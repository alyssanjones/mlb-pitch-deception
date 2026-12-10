
# ============================================================
# 27_gamma_mixed_model_sensitivity.R
# MLB Pitcher Deception Research
#
# Purpose:
# Test whether between-pitcher variation in location
# prediction errors persists under a Gamma mixed model.
#
# Compare against File 26's Gaussian hierarchical model.
#
# H0: Pitcher random-effect variance = 0
# H1: Pitcher random-effect variance > 0
#
# IMPORTANT:
# These are release-model prediction errors, not validated
# measurements of batter-perceived deception.
# ============================================================


# ------------------------------------------------------------
# 1. LOAD PACKAGES
# ------------------------------------------------------------

# Install glmmTMB once if necessary:
# install.packages("glmmTMB")
#
# Optional residual diagnostics:
# install.packages("DHARMa")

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
# 2. LOAD SAVED PROJECT RESULTS
# ------------------------------------------------------------

pitch_data_27 <- readRDS(
  "data/processed/adaptive_location_pitch_scores.rds"
)

results_24_27 <- readRDS(
  "data/processed/pitcher_unpredictability_results.rds"
)

results_25_27 <- readRDS(
  "data/processed/pitcher_score_uncertainty.rds"
)

results_26_27 <- readRDS(
  "data/processed/hierarchical_pitcher_effects.rds"
)

calibration_ratio_27 <- results_24_27$calibration_ratio

stopifnot(
  is.finite(calibration_ratio_27),
  calibration_ratio_27 > 0
)


# ------------------------------------------------------------
# 3. RECONSTRUCT EXPECTED LOCATION ERRORS
# ------------------------------------------------------------

pitch_data_27 <- pitch_data_27 %>%
  mutate(
    expected_error_in =
      predicted_scale_in * calibration_ratio_27,
    
    excess_error_in =
      location_error_in - expected_error_in
  )

required_columns_27 <- c(
  "pitcher",
  "game_pk",
  "period",
  "location_error_in",
  "expected_error_in",
  "excess_error_in"
)

stopifnot(
  all(required_columns_27 %in% names(pitch_data_27))
)


# ------------------------------------------------------------
# 4. MATCH FILE 26'S ELIGIBLE PITCHERS
# ------------------------------------------------------------

# File 25 contains the eligible pitcher list used in
# File 26:
#
# - At least 50 pitches total
# - At least 3 games
# - At least 15 pitches in both evaluation periods
#
# Use those same pitchers for the Gamma sensitivity test.

eligible_ids_27 <- as.character(
  results_25_27$pitcher_rankings$pitcher
)

model_data_27 <- pitch_data_27 %>%
  mutate(
    pitcher_id = as.character(pitcher)
  ) %>%
  filter(
    pitcher_id %in% eligible_ids_27
  ) %>%
  mutate(
    pitcher = factor(pitcher_id),
    game_pk = factor(game_pk),
    period = factor(period)
  ) %>%
  droplevels()

# Gamma models require strictly positive response values.
# Do not silently modify or remove zero-error pitches.

invalid_rows_27 <- model_data_27 %>%
  filter(
    !is.finite(location_error_in) |
      location_error_in <= 0 |
      !is.finite(expected_error_in) |
      expected_error_in <= 0
  )

if (nrow(invalid_rows_27) > 0) {
  stop(
    "Found ",
    nrow(invalid_rows_27),
    " pitches with invalid or nonpositive values. ",
    "Inspect them before fitting a Gamma model."
  )
}

stopifnot(
  n_distinct(model_data_27$pitcher) ==
    length(eligible_ids_27)
)

sample_summary_27 <- model_data_27 %>%
  summarise(
    pitches = n(),
    pitchers = n_distinct(pitcher),
    games = n_distinct(game_pk),
    mean_location_error_in = mean(location_error_in),
    mean_expected_error_in = mean(expected_error_in)
  )

cat("\nGAMMA MODEL SAMPLE\n")

print(sample_summary_27, width = Inf)

# Verify that this is the same sample as File 26.
stopifnot(
  sample_summary_27$pitches ==
    results_26_27$sample_summary$pitches,
  
  sample_summary_27$pitchers ==
    results_26_27$sample_summary$pitchers
)


# ------------------------------------------------------------
# 5. FIT NULL GAMMA MIXED MODEL
# ------------------------------------------------------------

# Null:
# Location error varies by evaluation period and game.
# No pitcher-specific random effect.
#
# The offset controls for error expected from the
# release + spin uncertainty model.

gamma_null_27 <- glmmTMB(
  location_error_in ~
    offset(log(expected_error_in)) +
    period +
    (1 | game_pk),
  
  data = model_data_27,
  family = Gamma(link = "log")
)


# ------------------------------------------------------------
# 6. FIT GAMMA MODEL WITH PITCHER EFFECTS
# ------------------------------------------------------------

gamma_pitcher_27 <- glmmTMB(
  location_error_in ~
    offset(log(expected_error_in)) +
    period +
    (1 | pitcher) +
    (1 | game_pk),
  
  data = model_data_27,
  family = Gamma(link = "log")
)

cat("\nGAMMA NULL MODEL\n")
print(summary(gamma_null_27))

cat("\nGAMMA PITCHER MODEL\n")
print(summary(gamma_pitcher_27))


# ------------------------------------------------------------
# 7. CHECK MODEL CONVERGENCE
# ------------------------------------------------------------

convergence_27 <- tibble(
  model = c(
    "Gamma null",
    "Gamma pitcher + game"
  ),
  
  convergence_code = c(
    gamma_null_27$fit$convergence,
    gamma_pitcher_27$fit$convergence
  ),
  
  positive_definite_hessian = c(
    gamma_null_27$sdr$pdHess,
    gamma_pitcher_27$sdr$pdHess
  )
)

cat("\nMODEL CONVERGENCE\n")

print(convergence_27, width = Inf)

if (
  any(convergence_27$convergence_code != 0) ||
  any(!convergence_27$positive_definite_hessian)
) {
  stop(
    "One or more Gamma models failed convergence checks. ",
    "Do not interpret the likelihood-ratio test yet."
  )
}


# ------------------------------------------------------------
# 8. EXTRACT VARIANCE COMPONENTS
# ------------------------------------------------------------

# Gamma random effects are on the log-relative-error scale.
# Their variances are not directly comparable with
# Gaussian excess-error variances measured in squared inches.

gamma_variances_27 <- VarCorr(
  gamma_pitcher_27
)

cat("\nGAMMA VARIANCE COMPONENTS\n")

print(gamma_variances_27)

gamma_pitcher_sd_27 <- as.numeric(
  attr(
    gamma_variances_27$cond$pitcher,
    "stddev"
  )
)

gamma_game_sd_27 <- as.numeric(
  attr(
    gamma_variances_27$cond$game_pk,
    "stddev"
  )
)

gamma_variance_summary_27 <- tibble(
  group = c("pitcher", "game"),
  
  standard_deviation = c(
    gamma_pitcher_sd_27,
    gamma_game_sd_27
  ),
  
  variance = standard_deviation^2
)

cat("\nGAMMA RANDOM-EFFECT SUMMARY\n")

print(
  gamma_variance_summary_27,
  width = Inf
)


# ------------------------------------------------------------
# 9. OBSERVED LIKELIHOOD-RATIO STATISTIC
# ------------------------------------------------------------

# The models differ by one nonnegative variance component.
# A standard chi-square reference is not our primary test.

observed_gamma_lr_27 <- max(
  0,
  2 * (
    as.numeric(logLik(gamma_pitcher_27)) -
      as.numeric(logLik(gamma_null_27))
  )
)

cat(
  "\nObserved Gamma likelihood-ratio statistic:",
  observed_gamma_lr_27,
  "\n"
)


# ------------------------------------------------------------
# 10. PARAMETRIC BOOTSTRAP UNDER H0
# ------------------------------------------------------------

# Simulate data under the fitted Gamma null model.
#
# Refit both models to every simulated response.
# This approximates the LR distribution when H0 is true.
#
# Start with 99 simulations, as in File 26.
#
# IMPORTANT:
# The resulting inference depends on the Gamma model,
# random-effects assumptions, and the expected-error offset.
# It does not account for uncertainty in earlier GAM models.

bootstrap_reps_27 <- 99L

bootstrap_lr_27 <- rep(
  NA_real_,
  bootstrap_reps_27
)

for (b in seq_len(bootstrap_reps_27)) {
  
  simulated_response <- simulate(
    gamma_null_27,
    nsim = 1
  )[[1]]
  
  simulation_data <- model_data_27
  
  simulation_data$location_error_in <-
    as.numeric(simulated_response)
  
  bootstrap_lr_27[b] <- tryCatch({
    
    simulated_null <- update(
      gamma_null_27,
      data = simulation_data
    )
    
    simulated_full <- update(
      gamma_pitcher_27,
      data = simulation_data
    )
    
    # Reject failed or nonfinite refits.
    if (
      simulated_null$fit$convergence != 0 ||
      simulated_full$fit$convergence != 0 ||
      !isTRUE(simulated_null$sdr$pdHess) ||
      !isTRUE(simulated_full$sdr$pdHess)
    ) {
      return_value <- NA_real_
      
    } else {
      
      return_value <- max(
        0,
        2 * (
          as.numeric(logLik(simulated_full)) -
            as.numeric(logLik(simulated_null))
        )
      )
    }
    
    return_value
    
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
      bootstrap_reps_27,
      " Gamma bootstrap simulations."
    )
  }
}

valid_bootstrap_27 <- bootstrap_lr_27[
  is.finite(bootstrap_lr_27)
]

if (
  length(valid_bootstrap_27) <
  0.90 * bootstrap_reps_27
) {
  stop(
    "Too many Gamma bootstrap refits failed. ",
    "Review convergence and model specification."
  )
}

gamma_bootstrap_p_27 <- (
  1 +
    sum(valid_bootstrap_27 >= observed_gamma_lr_27)
) / (
  1 + length(valid_bootstrap_27)
)

gamma_hypothesis_test_27 <- tibble(
  observed_lr = observed_gamma_lr_27,
  
  valid_bootstrap_reps =
    length(valid_bootstrap_27),
  
  bootstrap_p_value =
    gamma_bootstrap_p_27
)

cat("\nGAMMA H1 BOOTSTRAP TEST\n")

print(
  gamma_hypothesis_test_27,
  width = Inf
)


# ------------------------------------------------------------
# 11. EXTRACT PITCHER RANDOM EFFECTS
# ------------------------------------------------------------

# Gamma effects represent deviations on the log scale.
#
# exp(pitcher effect) provides a multiplicative factor:
#
# 1.10 = approximately 10% higher expected location error
# 0.90 = approximately 10% lower expected location error
#
# These are conditional on the fitted model and game effects.

gamma_random_effects_27 <- ranef(
  gamma_pitcher_27
)$cond$pitcher

gamma_pitcher_effects_27 <- tibble(
  pitcher = rownames(gamma_random_effects_27),
  
  gamma_log_effect =
    as.numeric(gamma_random_effects_27[, 1])
) %>%
  mutate(
    error_multiplier =
      exp(gamma_log_effect),
    
    percent_difference =
      100 * (error_multiplier - 1)
  )

# Attach pitch and game counts.

pitcher_counts_27 <- model_data_27 %>%
  group_by(pitcher) %>%
  summarise(
    pitches = n(),
    games = n_distinct(game_pk),
    
    raw_excess_error_in =
      mean(excess_error_in),
    
    .groups = "drop"
  ) %>%
  mutate(
    pitcher = as.character(pitcher)
  )

gamma_rankings_27 <- gamma_pitcher_effects_27 %>%
  left_join(
    pitcher_counts_27,
    by = "pitcher"
  ) %>%
  arrange(desc(gamma_log_effect)) %>%
  mutate(
    gamma_rank = row_number()
  )

cat("\nTOP 15 GAMMA PITCHER EFFECTS\n")

gamma_rankings_27 %>%
  slice_head(n = 15) %>%
  select(
    gamma_rank,
    pitcher,
    pitches,
    games,
    raw_excess_error_in,
    gamma_log_effect,
    error_multiplier,
    percent_difference
  ) %>%
  print(
    n = Inf,
    width = Inf
  )


# ------------------------------------------------------------
# 12. COMPARE GAMMA AND GAUSSIAN RANKINGS
# ------------------------------------------------------------

gaussian_rankings_27 <-
  results_26_27$pitcher_rankings %>%
  transmute(
    pitcher = as.character(pitcher),
    
    gaussian_rank =
      exploratory_rank,
    
    gaussian_pooled_effect_in =
      pooled_effect_in
  )

ranking_comparison_27 <- gamma_rankings_27 %>%
  left_join(
    gaussian_rankings_27,
    by = "pitcher"
  ) %>%
  mutate(
    rank_difference =
      gaussian_rank - gamma_rank
  )

rank_correlations_27 <- ranking_comparison_27 %>%
  summarise(
    pitchers = n(),
    
    spearman_rank_correlation = cor(
      gamma_rank,
      gaussian_rank,
      method = "spearman"
    ),
    
    pearson_effect_correlation = cor(
      gamma_log_effect,
      gaussian_pooled_effect_in,
      method = "pearson"
    )
  )

cat("\nGAUSSIAN VS GAMMA RANK AGREEMENT\n")

print(
  rank_correlations_27,
  width = Inf
)

cat("\nTOP 15 GAMMA VS GAUSSIAN RANKINGS\n")

ranking_comparison_27 %>%
  arrange(gamma_rank) %>%
  slice_head(n = 15) %>%
  select(
    pitcher,
    pitches,
    games,
    gamma_rank,
    gaussian_rank,
    rank_difference,
    percent_difference,
    gaussian_pooled_effect_in
  ) %>%
  print(
    n = Inf,
    width = Inf
  )


# ------------------------------------------------------------
# 13. SIMULATION-BASED RESIDUAL DIAGNOSTICS
# ------------------------------------------------------------

# DHARMa generates randomized quantile residuals.
# These are better suited to assessing GLMM fit than
# checking Gaussian residual skewness alone.
#
# This section is optional if DHARMa is not installed.

if (requireNamespace("DHARMa", quietly = TRUE)) {
  
  set.seed(2025)
  
  gamma_residuals_27 <- DHARMa::simulateResiduals(
    fittedModel = gamma_pitcher_27,
    n = 250,
    plot = FALSE
  )
  
  cat("\nGAMMA RESIDUAL DIAGNOSTICS\n")
  
  print(
    DHARMa::testUniformity(
      gamma_residuals_27,
      plot = FALSE
    )
  )
  
  print(
    DHARMa::testDispersion(
      gamma_residuals_27,
      plot = FALSE
    )
  )
  
  print(
    DHARMa::testOutliers(
      gamma_residuals_27,
      plot = FALSE
    )
  )
  
  png(
    "figures/figure_09_gamma_model_diagnostics.png",
    width = 2400,
    height = 1300,
    res = 250
  )
  
  plot(gamma_residuals_27)
  
  dev.off()
  
} else {
  
  message(
    "DHARMa is not installed. ",
    "Skipping optional simulation-based residual diagnostics."
  )
}


# ------------------------------------------------------------
# 14. BASIC GAMMA RESPONSE DIAGNOSTICS
# ------------------------------------------------------------

# These are descriptive diagnostics, not substitutes
# for simulation-based residual checks.

gamma_diagnostic_data_27 <- model_data_27 %>%
  mutate(
    predicted_error_in = as.numeric(
      predict(
        gamma_pitcher_27,
        type = "response"
      )
    ),
    
    response_residual_in =
      location_error_in - predicted_error_in,
    
    response_ratio =
      location_error_in / predicted_error_in
  )

gamma_diagnostic_summary_27 <-
  gamma_diagnostic_data_27 %>%
  summarise(
    observed_mean_error_in =
      mean(location_error_in),
    
    predicted_mean_error_in =
      mean(predicted_error_in),
    
    mean_response_residual_in =
      mean(response_residual_in),
    
    median_response_ratio =
      median(response_ratio),
    
    p95_response_ratio =
      as.numeric(quantile(response_ratio, 0.95))
  )

cat("\nGAMMA RESPONSE DIAGNOSTICS\n")

print(
  gamma_diagnostic_summary_27,
  width = Inf
)


# ------------------------------------------------------------
# 15. SAVE RESULTS
# ------------------------------------------------------------

saveRDS(
  list(
    null_model = gamma_null_27,
    
    pitcher_model = gamma_pitcher_27,
    
    sample_summary = sample_summary_27,
    
    convergence = convergence_27,
    
    variance_summary = gamma_variance_summary_27,
    
    hypothesis_test = gamma_hypothesis_test_27,
    
    bootstrap_lr = bootstrap_lr_27,
    
    gamma_rankings = gamma_rankings_27,
    
    ranking_comparison = ranking_comparison_27,
    
    rank_correlations = rank_correlations_27,
    
    diagnostic_summary = gamma_diagnostic_summary_27
  ),
  
  "data/processed/gamma_mixed_model_sensitivity.rds"
)

cat("\nFile 27 completed successfully.\n")




# Only if DHARMa is installed and its residual object exists
if (exists("gamma_residuals_27")) {
  DHARMa::testUniformity(gamma_residuals_27)
  DHARMa::testDispersion(gamma_residuals_27)
  DHARMa::testOutliers(gamma_residuals_27)
}




# ------------------------------------------------------------
# 16. INVESTIGATE GAMMA RESIDUALS BY PITCH CHARACTERISTICS
# ------------------------------------------------------------

library(tidyverse)

stopifnot(
  exists("gamma_residuals_27"),
  exists("model_data_27"),
  length(gamma_residuals_27$scaledResiduals) ==
    nrow(model_data_27)
)

# Attach simulation-based residuals to the fitted data
gamma_residual_detail_27 <- model_data_27 %>%
  mutate(
    dharma_residual = gamma_residuals_27$scaledResiduals,
    
    # Diagnostic indicators for unusually small
    # or unusually large simulated residual ranks.
    lower_tail = dharma_residual <= 0.025,
    upper_tail = dharma_residual >= 0.975
  )

# ------------------------------------------------------------
# A. CHECK BY THROWING HAND
# ------------------------------------------------------------

gamma_residual_by_hand_27 <- gamma_residual_detail_27 %>%
  group_by(p_throws) %>%
  summarise(
    pitches = n(),
    mean_residual = mean(dharma_residual),
    lower_tail_pct = 100 * mean(lower_tail),
    upper_tail_pct = 100 * mean(upper_tail),
    .groups = "drop"
  )

cat("\nGAMMA RESIDUALS BY THROWING HAND\n")

print(
  gamma_residual_by_hand_27,
  width = Inf
)

# ------------------------------------------------------------
# B. CHECK BY EVALUATION PERIOD
# ------------------------------------------------------------

gamma_residual_by_period_27 <- gamma_residual_detail_27 %>%
  group_by(period) %>%
  summarise(
    pitches = n(),
    mean_residual = mean(dharma_residual),
    lower_tail_pct = 100 * mean(lower_tail),
    upper_tail_pct = 100 * mean(upper_tail),
    .groups = "drop"
  )

cat("\nGAMMA RESIDUALS BY PERIOD\n")

print(
  gamma_residual_by_period_27,
  width = Inf
)

# ------------------------------------------------------------
# C. CHECK BY PITCH TYPE
# ------------------------------------------------------------

# Pitch type is used only to diagnose the model.
# It is not being introduced into the release-only
# prediction model.

gamma_residual_by_pitch_27 <- gamma_residual_detail_27 %>%
  filter(!is.na(pitch_type)) %>%
  group_by(pitch_type) %>%
  summarise(
    pitches = n(),
    mean_residual = mean(dharma_residual),
    lower_tail_pct = 100 * mean(lower_tail),
    upper_tail_pct = 100 * mean(upper_tail),
    .groups = "drop"
  ) %>%
  filter(pitches >= 200) %>%
  arrange(desc(upper_tail_pct))

cat("\nGAMMA RESIDUALS BY PITCH TYPE\n")

print(
  gamma_residual_by_pitch_27,
  n = Inf,
  width = Inf
)