
# ============================================================
# 25_pitcher_score_uncertainty.R
# MLB Pitcher Deception Research
#
# Purpose:
# Estimate uncertainty in pitcher-specific excess location
# prediction errors and apply empirical Bayes shrinkage.
#
# Methods:
# 1. Game-clustered bootstrap intervals
# 2. Normal-normal empirical Bayes shrinkage
# 3. Sensitivity analysis for sample-size thresholds
#
# IMPORTANT:
# These are exploratory release-model prediction errors,
# not validated batter-facing deception scores.
# ============================================================


# ------------------------------------------------------------
# 1. LOAD PACKAGES AND DATA
# ------------------------------------------------------------

library(tidyverse)

set.seed(2025)

dir.create(
  "data/processed",
  recursive = TRUE,
  showWarnings = FALSE
)

pitch_data_25 <- readRDS(
  "data/processed/adaptive_location_pitch_scores.rds"
)

results_24 <- readRDS(
  "data/processed/pitcher_unpredictability_results.rds"
)

calibration_ratio_25 <- results_24$calibration_ratio

stopifnot(
  is.finite(calibration_ratio_25),
  calibration_ratio_25 > 0,
  all(c(
    "pitcher",
    "game_pk",
    "period",
    "location_error_in",
    "predicted_scale_in"
  ) %in% names(pitch_data_25))
)


# ------------------------------------------------------------
# 2. RECONSTRUCT OBSERVED AND EXPECTED ERRORS
# ------------------------------------------------------------

# Expected error is calibrated using April 21-25,
# as established in File 24.
#
# Evaluation outcomes are not used to fit this
# calibration relationship.

pitch_data_25 <- pitch_data_25 %>%
  mutate(
    expected_error_in =
      predicted_scale_in * calibration_ratio_25,
    
    excess_error_in =
      location_error_in - expected_error_in
  )

stopifnot(
  all(is.finite(pitch_data_25$excess_error_in)),
  all(pitch_data_25$expected_error_in > 0)
)


# ------------------------------------------------------------
# 3. SUMMARIZE PITCHERS ACROSS BOTH PERIODS
# ------------------------------------------------------------

period_counts_25 <- pitch_data_25 %>%
  count(
    pitcher,
    period,
    name = "period_pitches"
  ) %>%
  group_by(pitcher) %>%
  summarise(
    periods = n(),
    
    periods_15plus =
      sum(period_pitches >= 15),
    
    .groups = "drop"
  )

pitcher_scores_25 <- pitch_data_25 %>%
  group_by(pitcher) %>%
  summarise(
    pitches = n(),
    
    games = n_distinct(game_pk),
    
    observed_mae_in =
      mean(location_error_in),
    
    expected_mae_in =
      mean(expected_error_in),
    
    raw_excess_error_in =
      mean(excess_error_in),
    
    observed_to_expected =
      sum(location_error_in) /
      sum(expected_error_in),
    
    .groups = "drop"
  ) %>%
  left_join(
    period_counts_25,
    by = "pitcher"
  )


# ------------------------------------------------------------
# 4. DEFINE ELIGIBILITY REQUIREMENTS
# ------------------------------------------------------------

# The main exploratory ranking requires:
#
# - At least 50 pitches total
# - At least 3 different games
# - At least 15 pitches in each evaluation period
#
# These thresholds are pragmatic reporting rules,
# not guarantees of statistical reliability.

min_pitches_25 <- 50
min_games_25 <- 3
min_periods_25 <- 2

eligible_pitchers_25 <- pitcher_scores_25 %>%
  filter(
    pitches >= min_pitches_25,
    games >= min_games_25,
    periods_15plus >= min_periods_25
  )

cat("\nPITCHER ELIGIBILITY\n")

tibble(
  total_pitchers = nrow(pitcher_scores_25),
  eligible_pitchers = nrow(eligible_pitchers_25),
  min_pitches = min_pitches_25,
  min_games = min_games_25,
  min_periods_with_15_pitches = min_periods_25
) %>%
  print(width = Inf)

if (nrow(eligible_pitchers_25) < 3) {
  stop("Too few eligible pitchers for shrinkage analysis.")
}


# ------------------------------------------------------------
# 5. CREATE PITCHER-GAME AGGREGATES
# ------------------------------------------------------------

# Resample games rather than individual pitches.
# This preserves the within-game clustering of errors.

game_scores_25 <- pitch_data_25 %>%
  semi_join(
    eligible_pitchers_25,
    by = "pitcher"
  ) %>%
  group_by(
    pitcher,
    game_pk
  ) %>%
  summarise(
    game_pitches = n(),
    
    excess_sum = sum(excess_error_in),
    
    .groups = "drop"
  )


# ------------------------------------------------------------
# 6. GAME-CLUSTERED BOOTSTRAP
# ------------------------------------------------------------

bootstrap_games_25 <- function(
    game_data,
    repetitions = 2000
) {
  
  n_games <- nrow(game_data)
  
  if (n_games < 3) {
    return(tibble(
      bootstrap_se = NA_real_,
      ci_lower_in = NA_real_,
      ci_upper_in = NA_real_
    ))
  }
  
  # Sample whole games with replacement.
  # Each selected game contributes its original
  # number of pitches.
  
  boot_scores <- replicate(
    repetitions,
    {
      
      sampled <- game_data[
        sample.int(
          n_games,
          size = n_games,
          replace = TRUE
        ),
        ,
        drop = FALSE
      ]
      
      sum(sampled$excess_sum) /
        sum(sampled$game_pitches)
    }
  )
  
  tibble(
    bootstrap_se = sd(boot_scores),
    
    ci_lower_in = as.numeric(
      quantile(boot_scores, 0.025)
    ),
    
    ci_upper_in = as.numeric(
      quantile(boot_scores, 0.975)
    )
  )
}


# ------------------------------------------------------------
# 7. ESTIMATE UNCERTAINTY FOR EVERY ELIGIBLE PITCHER
# ------------------------------------------------------------

pitcher_bootstrap_25 <- game_scores_25 %>%
  group_by(pitcher) %>%
  group_modify(
    ~ bootstrap_games_25(
      .x,
      repetitions = 2000
    )
  ) %>%
  ungroup()

pitcher_uncertainty_25 <- eligible_pitchers_25 %>%
  left_join(
    pitcher_bootstrap_25,
    by = "pitcher"
  )

stopifnot(
  all(is.finite(
    pitcher_uncertainty_25$bootstrap_se
  ))
)

cat("\nRAW PITCHER SCORE UNCERTAINTY\n")

pitcher_uncertainty_25 %>%
  arrange(desc(raw_excess_error_in)) %>%
  slice_head(n = 10) %>%
  select(
    pitcher,
    pitches,
    games,
    raw_excess_error_in,
    ci_lower_in,
    ci_upper_in
  ) %>%
  print(width = Inf)


# ------------------------------------------------------------
# 8. ESTIMATE BETWEEN-PITCHER VARIATION
# ------------------------------------------------------------

# Empirical Bayes normal-normal approximation:
#
# Observed pitcher scores are assumed to contain
# true pitcher effects plus sampling error.
#
# Estimate between-pitcher variance after subtracting
# average estimated sampling variance.
#
# This method is approximate and may be sensitive to
# the distribution of pitcher errors and game counts.

prior_mean_25 <- mean(
  pitcher_uncertainty_25$raw_excess_error_in
)

observed_variance_25 <- var(
  pitcher_uncertainty_25$raw_excess_error_in
)

mean_sampling_variance_25 <- mean(
  pitcher_uncertainty_25$bootstrap_se^2
)

between_pitcher_variance_25 <- max(
  observed_variance_25 -
    mean_sampling_variance_25,
  0
)

variance_summary_25 <- tibble(
  eligible_pitchers = nrow(pitcher_uncertainty_25),
  
  prior_mean_in = prior_mean_25,
  
  observed_variance = observed_variance_25,
  
  mean_sampling_variance =
    mean_sampling_variance_25,
  
  estimated_between_pitcher_variance =
    between_pitcher_variance_25
)

cat("\nVARIANCE DECOMPOSITION\n")

print(
  variance_summary_25,
  width = Inf
)


# ------------------------------------------------------------
# 9. APPLY EMPIRICAL BAYES SHRINKAGE
# ------------------------------------------------------------

# Smaller samples and less reliable scores receive
# more shrinkage toward the population average.
#
# A weight near 1 means little shrinkage.
# A weight near 0 means substantial shrinkage.
#
# Posterior intervals depend on the normal-normal
# model assumptions and estimated prior variance.
# They are not game-bootstrap confidence intervals.

if (between_pitcher_variance_25 > 0) {
  
  pitcher_shrunk_25 <- pitcher_uncertainty_25 %>%
    mutate(
      sampling_variance = bootstrap_se^2,
      
      shrinkage_weight =
        between_pitcher_variance_25 /
        (between_pitcher_variance_25 +
           sampling_variance),
      
      shrunk_excess_error_in =
        prior_mean_25 +
        shrinkage_weight *
        (raw_excess_error_in - prior_mean_25),
      
      posterior_sd_in = sqrt(
        between_pitcher_variance_25 *
          sampling_variance /
          (between_pitcher_variance_25 +
             sampling_variance)
      ),
      
      posterior_lower_in =
        shrunk_excess_error_in -
        1.96 * posterior_sd_in,
      
      posterior_upper_in =
        shrunk_excess_error_in +
        1.96 * posterior_sd_in
    )
  
} else {
  
  # No positive between-pitcher variance was identified.
  # Do not manufacture informative posterior intervals.
  
  pitcher_shrunk_25 <- pitcher_uncertainty_25 %>%
    mutate(
      sampling_variance = bootstrap_se^2,
      
      shrinkage_weight = 0,
      
      shrunk_excess_error_in = prior_mean_25,
      
      posterior_sd_in = NA_real_,
      
      posterior_lower_in = NA_real_,
      
      posterior_upper_in = NA_real_
    )
}


# ------------------------------------------------------------
# 10. CREATE EXPLORATORY SHRUNK RANKINGS
# ------------------------------------------------------------

pitcher_rankings_25 <- pitcher_shrunk_25 %>%
  arrange(
    desc(shrunk_excess_error_in)
  ) %>%
  mutate(
    exploratory_rank = row_number()
  )

cat("\nTOP 15 SHRUNK PITCHER SCORES\n")

pitcher_rankings_25 %>%
  slice_head(n = 15) %>%
  select(
    exploratory_rank,
    pitcher,
    pitches,
    games,
    raw_excess_error_in,
    shrunk_excess_error_in,
    shrinkage_weight,
    posterior_lower_in,
    posterior_upper_in
  ) %>%
  print(
    n = Inf,
    width = Inf
  )


# ------------------------------------------------------------
# 11. COMPARE RAW AND SHRUNK RANKINGS
# ------------------------------------------------------------

ranking_comparison_25 <- pitcher_rankings_25 %>%
  mutate(
    raw_rank = min_rank(
      desc(raw_excess_error_in)
    ),
    
    rank_change =
      raw_rank - exploratory_rank
  ) %>%
  arrange(exploratory_rank)

cat("\nRANKING COMPARISON\n")

ranking_comparison_25 %>%
  slice_head(n = 15) %>%
  select(
    pitcher,
    pitches,
    games,
    raw_rank,
    exploratory_rank,
    rank_change,
    raw_excess_error_in,
    shrunk_excess_error_in
  ) %>%
  print(
    n = Inf,
    width = Inf
  )


# ------------------------------------------------------------
# 12. SAMPLE-SIZE SENSITIVITY
# ------------------------------------------------------------

# Show how eligibility changes when minimum pitch
# and game counts become stricter.
#
# These results do not refit the shrinkage model.

thresholds_25 <- tibble(
  scenario = c(
    "50 pitches, 2 games",
    "50 pitches, 3 games",
    "75 pitches, 3 games",
    "100 pitches, 3 games",
    "100 pitches, 5 games"
  ),
  
  min_pitches = c(
    50, 50, 75, 100, 100
  ),
  
  min_games = c(
    2, 3, 3, 3, 5
  )
)

threshold_summary_25 <- thresholds_25 %>%
  mutate(
    eligible_pitchers = map2_int(
      min_pitches,
      min_games,
      ~ sum(
        pitcher_scores_25$pitches >= .x &
          pitcher_scores_25$games >= .y &
          pitcher_scores_25$periods_15plus >= 2
      )
    )
  )

cat("\nSAMPLE-SIZE SENSITIVITY\n")

print(
  threshold_summary_25,
  n = Inf,
  width = Inf
)


# ------------------------------------------------------------
# 13. SAVE RESULTS
# ------------------------------------------------------------

saveRDS(
  list(
    eligibility = tibble(
      min_pitches = min_pitches_25,
      min_games = min_games_25,
      min_periods_with_15_pitches =
        min_periods_25
    ),
    
    variance_summary = variance_summary_25,
    
    pitcher_rankings = pitcher_rankings_25,
    
    ranking_comparison = ranking_comparison_25,
    
    threshold_summary = threshold_summary_25
  ),
  
  "data/processed/pitcher_score_uncertainty.rds"
)

cat("\nFile 25 completed successfully.\n")






# ------------------------------------------------------------
# 14. INSPECT GAME-LEVEL SCORE STABILITY
# ------------------------------------------------------------

# Examine the top five shrunk pitchers and two pitchers
# whose bootstrap uncertainty deserves investigation.

inspect_pitchers_25 <- c(
  622554,
  642397,
  676534,
  684320,
  671131,
  676282,
  657585
)

game_stability_25 <- pitch_data_25 %>%
  filter(pitcher %in% inspect_pitchers_25) %>%
  group_by(pitcher, period, game_pk) %>%
  summarise(
    pitches = n(),
    
    observed_error_in = mean(location_error_in),
    
    expected_error_in = mean(expected_error_in),
    
    excess_error_in = mean(excess_error_in),
    
    .groups = "drop"
  ) %>%
  arrange(pitcher, period, game_pk)

cat("\nGAME-LEVEL PITCHER ERRORS\n")

print(
  game_stability_25,
  n = Inf,
  width = Inf
)

# Check how much each pitcher's game-level scores vary.

game_variation_25 <- game_stability_25 %>%
  group_by(pitcher) %>%
  summarise(
    games = n(),
    total_pitches = sum(pitches),
    
    min_game_error = min(excess_error_in),
    max_game_error = max(excess_error_in),
    
    game_score_sd = sd(excess_error_in),
    
    .groups = "drop"
  ) %>%
  arrange(desc(game_score_sd))

cat("\nBETWEEN-GAME SCORE VARIATION\n")

print(
  game_variation_25,
  n = Inf,
  width = Inf
)

