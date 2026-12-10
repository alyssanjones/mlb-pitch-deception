
# ============================================================
# 26_hierarchical_pitcher_effects.R
# MLB Pitcher Deception Research
#
# Purpose:
# Test whether pitcher-specific differences in excess
# location prediction error remain after accounting for
# clustering within games.
#
# H1:
# H0: Between-pitcher variance = 0
# H1: Between-pitcher variance > 0
#
# Methods:
# - Linear mixed-effects model
# - Pitcher and game random intercepts
# - Parametric bootstrap likelihood-ratio test
# - Partially pooled pitcher effects
#
# IMPORTANT:
# This is an exploratory test of model-relative prediction
# errors, not a direct test of batter-perceived deception.
# ============================================================


# ------------------------------------------------------------
# 1. LOAD PACKAGES
# ------------------------------------------------------------

library(tidyverse)
library(lme4)

set.seed(2025)

dir.create(
  "data/processed",
  recursive = TRUE,
  showWarnings = FALSE
)


# ------------------------------------------------------------
# 2. LOAD RESULTS FROM FILES 23 AND 24
# ------------------------------------------------------------

pitch_data_26 <- readRDS(
  "data/processed/adaptive_location_pitch_scores.rds"
)

results_24 <- readRDS(
  "data/processed/pitcher_unpredictability_results.rds"
)

calibration_ratio_26 <- results_24$calibration_ratio

stopifnot(
  is.finite(calibration_ratio_26),
  calibration_ratio_26 > 0
)

required_columns_26 <- c(
  "pitcher",
  "game_pk",
  "period",
  "location_error_in",
  "predicted_scale_in"
)

stopifnot(
  all(required_columns_26 %in% names(pitch_data_26))
)


# ------------------------------------------------------------
# 3. RECONSTRUCT PITCH-LEVEL EXCESS ERRORS
# ------------------------------------------------------------

pitch_data_26 <- pitch_data_26 %>%
  mutate(
    expected_error_in =
      predicted_scale_in * calibration_ratio_26,
    
    excess_error_in =
      location_error_in - expected_error_in
  ) %>%
  filter(
    is.finite(excess_error_in),
    is.finite(expected_error_in),
    expected_error_in > 0,
    !is.na(pitcher),
    !is.na(game_pk),
    !is.na(period)
  )


# ------------------------------------------------------------
# 4. DEFINE ELIGIBLE PITCHERS
# ------------------------------------------------------------

# Match File 25 eligibility:
# - At least 50 pitches total
# - At least 3 games
# - At least 15 pitches in both evaluation periods
#
# Note:
# These restrictions are for exploratory score reliability.
# They change the population covered by our statistical test.

period_counts_26 <- pitch_data_26 %>%
  count(
    pitcher,
    period,
    name = "period_pitches"
  ) %>%
  group_by(pitcher) %>%
  summarise(
    qualifying_periods =
      sum(period_pitches >= 15),
    .groups = "drop"
  )

eligible_pitchers_26 <- pitch_data_26 %>%
  group_by(pitcher) %>%
  summarise(
    pitches = n(),
    games = n_distinct(game_pk),
    .groups = "drop"
  ) %>%
  left_join(
    period_counts_26,
    by = "pitcher"
  ) %>%
  filter(
    pitches >= 50,
    games >= 3,
    qualifying_periods >= 2
  )

model_data_26 <- pitch_data_26 %>%
  semi_join(
    eligible_pitchers_26,
    by = "pitcher"
  ) %>%
  mutate(
    pitcher = factor(pitcher),
    game_pk = factor(game_pk),
    period = factor(period)
  ) %>%
  droplevels()

stopifnot(
  nrow(model_data_26) > 0,
  nlevels(model_data_26$pitcher) >= 3,
  nlevels(model_data_26$game_pk) >= 3,
  nlevels(model_data_26$period) == 2
)

sample_summary_26 <- model_data_26 %>%
  summarise(
    pitches = n(),
    pitchers = n_distinct(pitcher),
    games = n_distinct(game_pk),
    mean_excess_error_in = mean(excess_error_in),
    sd_excess_error_in = sd(excess_error_in)
  )

cat("\nHIERARCHICAL MODEL SAMPLE\n")
print(sample_summary_26, width = Inf)


# ------------------------------------------------------------
# 5. FIT NULL AND ALTERNATIVE MODELS
# ------------------------------------------------------------

# Null model:
# Allows games to differ but assumes no pitcher-specific
# random effect.
#
# Alternative model:
# Adds a random intercept for each pitcher.
#
# Period is included as a fixed effect to account for
# overall differences between evaluation windows.
#
# ML estimation is used for model comparison.

model_control_26 <- lmerControl(
  optimizer = "bobyqa",
  optCtrl = list(maxfun = 200000)
)

null_model_26 <- lmer(
  excess_error_in ~
    period +
    (1 | game_pk),
  
  data = model_data_26,
  REML = FALSE,
  control = model_control_26
)

pitcher_model_26 <- lmer(
  excess_error_in ~
    period +
    (1 | pitcher) +
    (1 | game_pk),
  
  data = model_data_26,
  REML = FALSE,
  control = model_control_26
)

cat("\nNULL MODEL\n")
print(summary(null_model_26))

cat("\nPITCHER RANDOM-EFFECT MODEL\n")
print(summary(pitcher_model_26))

cat("\nSINGULAR FIT CHECK\n")

print(
  tibble(
    model = c("Null", "Pitcher + game"),
    singular = c(
      isSingular(null_model_26),
      isSingular(pitcher_model_26)
    )
  )
)


# ------------------------------------------------------------
# 6. EXTRACT VARIANCE COMPONENTS
# ------------------------------------------------------------

variance_components_26 <- as.data.frame(
  VarCorr(pitcher_model_26)
) %>%
  select(
    group = grp,
    variance = vcov,
    standard_deviation = sdcor
  ) %>%
  as_tibble()

cat("\nESTIMATED VARIANCE COMPONENTS\n")

print(
  variance_components_26,
  n = Inf,
  width = Inf
)


# ------------------------------------------------------------
# 7. OBSERVED LIKELIHOOD-RATIO STATISTIC
# ------------------------------------------------------------

# Adding the pitcher random intercept introduces a
# variance parameter constrained to be nonnegative.
#
# A conventional chi-square test is not generally
# appropriate at this boundary.
#
# We calculate the observed likelihood-ratio statistic
# and assess it using a parametric bootstrap.

observed_lr_26 <- max(
  0,
  2 * (
    as.numeric(logLik(pitcher_model_26)) -
      as.numeric(logLik(null_model_26))
  )
)

cat(
  "\nObserved likelihood-ratio statistic:",
  observed_lr_26,
  "\n"
)


# ------------------------------------------------------------
# 8. PARAMETRIC BOOTSTRAP UNDER H0
# ------------------------------------------------------------

# Simulate new outcomes from the fitted null model.
#
# For each simulation:
# 1. Refit the null model.
# 2. Refit the model with pitcher effects.
# 3. Recalculate the likelihood-ratio statistic.
#
# If H0 is true, how frequently would we see an LR
# statistic at least as large as the observed one?
#
# Start with 99 repetitions for an initial test.
# Increase to 499 or more for a more precise p-value.
#
# Model fitting may be computationally intensive.

bootstrap_reps_26 <- 99L

bootstrap_lr_26 <- rep(
  NA_real_,
  bootstrap_reps_26
)

for (b in seq_len(bootstrap_reps_26)) {
  
  simulated_response <- simulate(
    null_model_26,
    nsim = 1
  )[[1]]
  
  bootstrap_lr_26[b] <- tryCatch({
    
    simulated_null <- refit(
      null_model_26,
      simulated_response
    )
    
    simulated_full <- refit(
      pitcher_model_26,
      simulated_response
    )
    
    max(
      0,
      2 * (
        as.numeric(logLik(simulated_full)) -
          as.numeric(logLik(simulated_null))
      )
    )
    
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
      bootstrap_reps_26,
      " bootstrap simulations."
    )
  }
}

valid_bootstrap_26 <- bootstrap_lr_26[
  is.finite(bootstrap_lr_26)
]

if (
  length(valid_bootstrap_26) <
  0.90 * bootstrap_reps_26
) {
  stop(
    "Too many bootstrap refits failed. ",
    "Inspect the fitted models before inference."
  )
}

# Plus-one correction for Monte Carlo inference.
bootstrap_p_value_26 <- (
  1 + sum(valid_bootstrap_26 >= observed_lr_26)
) / (
  1 + length(valid_bootstrap_26)
)

hypothesis_test_26 <- tibble(
  observed_lr = observed_lr_26,
  
  bootstrap_repetitions =
    length(valid_bootstrap_26),
  
  bootstrap_p_value =
    bootstrap_p_value_26
)

cat("\nH1 PARAMETRIC BOOTSTRAP TEST\n")

print(
  hypothesis_test_26,
  width = Inf
)


# ------------------------------------------------------------
# 9. EXTRACT PARTIALLY POOLED PITCHER EFFECTS
# ------------------------------------------------------------

# The conditional modes of the pitcher random effects
# provide shrinkage estimates.
#
# Pitchers with less information are generally pulled
# more strongly toward the model's population center.
#
# The effects are relative to the population-average
# excess-error level, accounting for period and game.
#
# We do not call these final deception scores.

pitcher_effects_raw_26 <- ranef(
  pitcher_model_26,
  condVar = TRUE
)$pitcher

# Approximate conditional variances.
# These do not include all uncertainty in variance-component
# estimation and are not full frequentist confidence intervals.

conditional_variances_26 <- attr(
  pitcher_effects_raw_26,
  "postVar"
)

pitcher_effects_26 <- tibble(
  pitcher = rownames(
    pitcher_effects_raw_26
  ),
  
  pooled_effect_in =
    pitcher_effects_raw_26[, 1],
  
  conditional_se_in = sqrt(
    conditional_variances_26[1, 1, ]
  )
) %>%
  mutate(
    approximate_lower_in =
      pooled_effect_in -
      1.96 * conditional_se_in,
    
    approximate_upper_in =
      pooled_effect_in +
      1.96 * conditional_se_in
  )

pitcher_sample_info_26 <- model_data_26 %>%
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

pitcher_rankings_26 <- pitcher_effects_26 %>%
  left_join(
    pitcher_sample_info_26,
    by = "pitcher"
  ) %>%
  arrange(
    desc(pooled_effect_in)
  ) %>%
  mutate(
    exploratory_rank = row_number()
  )

cat("\nTOP 15 HIERARCHICAL PITCHER EFFECTS\n")

pitcher_rankings_26 %>%
  slice_head(n = 15) %>%
  select(
    exploratory_rank,
    pitcher,
    pitches,
    games,
    raw_excess_error_in,
    pooled_effect_in,
    approximate_lower_in,
    approximate_upper_in
  ) %>%
  print(
    n = Inf,
    width = Inf
  )


# ------------------------------------------------------------
# 10. BASIC MODEL DIAGNOSTICS
# ------------------------------------------------------------

# Inspect skewness, outliers, and residual distribution.
# A Gaussian mixed model is an approximation because
# location errors are nonnegative and excess errors
# can be right-skewed.

model_diagnostics_26 <- tibble(
  fitted = fitted(pitcher_model_26),
  residual = resid(pitcher_model_26)
)

residual_summary_26 <- model_diagnostics_26 %>%
  summarise(
    residual_mean = mean(residual),
    residual_sd = sd(residual),
    residual_median = median(residual),
    residual_p01 = unname(
      quantile(residual, 0.01)
    ),
    residual_p99 = unname(
      quantile(residual, 0.99)
    )
  )

cat("\nMODEL RESIDUAL SUMMARY\n")

print(
  residual_summary_26,
  width = Inf
)

diagnostic_plot_26 <- ggplot(
  model_diagnostics_26,
  aes(x = fitted, y = residual)
) +
  geom_point(
    alpha = 0.08,
    size = 0.4
  ) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) +
  labs(
    title = "Hierarchical Model Residuals",
    x = "Fitted excess error (in)",
    y = "Residual excess error (in)"
  ) +
  theme_minimal(base_size = 12)

print(diagnostic_plot_26)


# ------------------------------------------------------------
# 11. SAVE RESULTS
# ------------------------------------------------------------

saveRDS(
  list(
    null_model = null_model_26,
    
    pitcher_model = pitcher_model_26,
    
    sample_summary = sample_summary_26,
    
    variance_components = variance_components_26,
    
    hypothesis_test = hypothesis_test_26,
    
    bootstrap_lr = bootstrap_lr_26,
    
    pitcher_rankings = pitcher_rankings_26,
    
    residual_summary = residual_summary_26
  ),
  
  file = paste0(
    "data/processed/",
    "hierarchical_pitcher_effects.rds"
  )
)

cat("\nFile 26 completed successfully.\n")






# ------------------------------------------------------------
# 12. CHECK HIERARCHICAL MODEL RESIDUAL DISTRIBUTION
# ------------------------------------------------------------

residual_diagnostics_26 <- tibble(
  residual = resid(pitcher_model_26),
  fitted = fitted(pitcher_model_26)
) %>%
  summarise(
    mean_residual = mean(residual),
    median_residual = median(residual),
    sd_residual = sd(residual),
    
    residual_skewness =
      mean((residual - mean(residual))^3) /
      sd(residual)^3,
    
    residual_p01 = quantile(residual, 0.01),
    residual_p50 = quantile(residual, 0.50),
    residual_p99 = quantile(residual, 0.99),
    
    .groups = "drop"
  )

print(residual_diagnostics_26, width = Inf)
