
# ============================================================
# 20_spatial_interaction_gam.R
# MLB Pitcher Deception Research
#
# Purpose:
# Test whether modeling interactions between horizontal and
# vertical decision-point coordinates improves strike-zone
# predictions.
#
# Compare:
# 1. Separate-handedness additive GAMs (existing benchmark)
# 2. Separate-handedness spatial-interaction GAMs
#
# Create Figure 8:
# Handedness-normalized predicted strike-probability surfaces.
#
# IMPORTANT:
# Decision-point coordinates are reconstructed using
# full-flight-fitted Statcast parameters. These models are
# retrospective and do not directly measure batter perception.
# ============================================================


# ------------------------------------------------------------
# 1. LOAD PACKAGES
# ------------------------------------------------------------

library(tidyverse)
library(mgcv)

dir.create("figures", showWarnings = FALSE)


# ------------------------------------------------------------
# 2. VERIFY REQUIRED OBJECTS
# ------------------------------------------------------------

# These objects come from the earlier project scripts:
# train_lhp and train_rhp: April training data
# may_week2_evaluation: May 8-14 evaluation data
# gam_lhp and gam_rhp: existing additive GAMs

required_objects <- c(
  "train_lhp",
  "train_rhp",
  "may_week2_evaluation",
  "gam_lhp",
  "gam_rhp"
)

missing_objects <- required_objects[
  !vapply(
    required_objects,
    exists,
    logical(1),
    envir = .GlobalEnv
  )
]

if (length(missing_objects) > 0) {
  stop(
    "Missing required objects: ",
    paste(missing_objects, collapse = ", "),
    "\nRun Files 11 and 12 before File 20."
  )
}

# Verify required columns
required_columns <- c(
  "strike_overlap",
  "x_decision",
  "y_decision",
  "z_decision",
  "balls",
  "strikes",
  "stand",
  "p_throws"
)

stopifnot(
  all(required_columns %in% names(train_lhp)),
  all(required_columns %in% names(train_rhp)),
  all(required_columns %in% names(may_week2_evaluation))
)


# ------------------------------------------------------------
# 3. FIT SPATIAL-INTERACTION GAMS
# ------------------------------------------------------------

# te() fits a tensor-product smooth that allows X and Z
# to interact instead of adding independent smooth effects.
#
# The Y coordinate remains a separate smooth.
#
# p_throws is excluded because each model uses only one
# pitcher throwing hand.

spatial_formula <- strike_overlap ~
  balls +
  strikes +
  stand +
  te(x_decision, z_decision, k = c(8, 8)) +
  s(y_decision, k = 10)

# Left-handed pitchers
gam_spatial_lhp <- mgcv::gam(
  formula = spatial_formula,
  data = train_lhp,
  family = binomial(link = "logit"),
  method = "REML"
)

# Right-handed pitchers
gam_spatial_rhp <- mgcv::gam(
  formula = spatial_formula,
  data = train_rhp,
  family = binomial(link = "logit"),
  method = "REML"
)


# ------------------------------------------------------------
# 4. GENERATE MAY 8-14 PREDICTIONS
# ------------------------------------------------------------

spatial_test <- may_week2_evaluation %>%
  mutate(spatial_prob = NA_real_)

# Identify pitches by throwing hand
lhp_idx <- which(spatial_test$p_throws == "L")
rhp_idx <- which(spatial_test$p_throws == "R")

# Left-handed model predictions
spatial_test$spatial_prob[lhp_idx] <- as.numeric(
  predict(
    gam_spatial_lhp,
    newdata = spatial_test[lhp_idx, ],
    type = "response"
  )
)

# Right-handed model predictions
spatial_test$spatial_prob[rhp_idx] <- as.numeric(
  predict(
    gam_spatial_rhp,
    newdata = spatial_test[rhp_idx, ],
    type = "response"
  )
)

# Validate predictions
stopifnot(
  all(is.finite(spatial_test$spatial_prob)),
  all(spatial_test$spatial_prob >= 0),
  all(spatial_test$spatial_prob <= 1)
)


# ------------------------------------------------------------
# 5. COMPARE AGAINST EXISTING SEPARATE GAMs
# ------------------------------------------------------------

# Recalculate the existing GAM predictions on the same
# May pitches to ensure both models use identical records.

spatial_test$separate_prob <- NA_real_

spatial_test$separate_prob[lhp_idx] <- as.numeric(
  predict(
    gam_lhp,
    newdata = spatial_test[lhp_idx, ],
    type = "response"
  )
)

spatial_test$separate_prob[rhp_idx] <- as.numeric(
  predict(
    gam_rhp,
    newdata = spatial_test[rhp_idx, ],
    type = "response"
  )
)

stopifnot(
  all(is.finite(spatial_test$separate_prob))
)

# Calculate accuracy, Brier score, and log loss
spatial_comparison <- spatial_test %>%
  select(
    strike_overlap,
    separate_prob,
    spatial_prob
  ) %>%
  pivot_longer(
    cols = c(separate_prob, spatial_prob),
    names_to = "model",
    values_to = "predicted"
  ) %>%
  group_by(model) %>%
  summarise(
    pitches = n(),
    
    accuracy = mean(
      (predicted >= 0.5) == strike_overlap
    ),
    
    brier = mean(
      (predicted - strike_overlap)^2
    ),
    
    log_loss = -mean(
      strike_overlap *
        log(pmax(predicted, 1e-15)) +
        (1 - strike_overlap) *
        log(pmax(1 - predicted, 1e-15))
    ),
    
    .groups = "drop"
  ) %>%
  arrange(brier)

cat("\nSPATIAL GAM COMPARISON\n")

print(
  spatial_comparison,
  n = Inf,
  width = Inf
)


# ------------------------------------------------------------
# 6. COMPARE PERFORMANCE BY THROWING HAND
# ------------------------------------------------------------

spatial_by_hand <- spatial_test %>%
  select(
    p_throws,
    strike_overlap,
    separate_prob,
    spatial_prob
  ) %>%
  pivot_longer(
    cols = c(separate_prob, spatial_prob),
    names_to = "model",
    values_to = "predicted"
  ) %>%
  group_by(p_throws, model) %>%
  summarise(
    pitches = n(),
    
    accuracy = mean(
      (predicted >= 0.5) == strike_overlap
    ),
    
    brier = mean(
      (predicted - strike_overlap)^2
    ),
    
    log_loss = -mean(
      strike_overlap *
        log(pmax(predicted, 1e-15)) +
        (1 - strike_overlap) *
        log(pmax(1 - predicted, 1e-15))
    ),
    
    .groups = "drop"
  ) %>%
  arrange(p_throws, brier)

cat("\nPERFORMANCE BY THROWING HAND\n")

print(
  spatial_by_hand,
  n = Inf,
  width = Inf
)


# ------------------------------------------------------------
# 7. PREPARE HANDEDNESS-NORMALIZED SURFACE GRID
# ------------------------------------------------------------

# Mirror left-handed X coordinates so that both pitching
# hands share a common horizontal orientation.
#
# The underlying fitted GAMs are not changed.
# The transformation is only used for visualization.

train_lhp_relative <- train_lhp %>%
  mutate(x_relative = -x_decision)

train_rhp_relative <- train_rhp %>%
  mutate(x_relative = x_decision)

relative_training <- bind_rows(
  train_lhp_relative,
  train_rhp_relative
)

# Use identical coordinate ranges in both panels.
# The ranges are based on the central 98% of training
# positions to limit extreme extrapolation.

x_limits <- quantile(
  relative_training$x_relative,
  probs = c(0.01, 0.99),
  na.rm = TRUE
)

z_limits <- quantile(
  relative_training$z_decision,
  probs = c(0.01, 0.99),
  na.rm = TRUE
)

x_seq <- seq(
  from = x_limits[1],
  to = x_limits[2],
  length.out = 160
)

z_seq <- seq(
  from = z_limits[1],
  to = z_limits[2],
  length.out = 140
)

# Hold other predictors constant.
# Match their types to the training data.

ref_balls <- 1L
ref_strikes <- 1L
ref_stand <- "R"

ref_y_decision <- median(
  relative_training$y_decision,
  na.rm = TRUE
)


# ------------------------------------------------------------
# 8. FUNCTION TO GENERATE A PROBABILITY SURFACE
# ------------------------------------------------------------

make_spatial_surface <- function(
    model,
    training_data,
    throwing_hand_code,
    throwing_hand_label
) {
  
  prediction_grid <- expand_grid(
    x_relative = x_seq,
    z_decision = z_seq
  )
  
  # Convert mirrored coordinates back to the original
  # Statcast X orientation before making predictions.
  if (throwing_hand_code == "L") {
    prediction_grid$x_decision <- -prediction_grid$x_relative
  } else {
    prediction_grid$x_decision <- prediction_grid$x_relative
  }
  
  prediction_grid <- prediction_grid %>%
    mutate(
      y_decision = ref_y_decision,
      balls = ref_balls,
      strikes = ref_strikes,
      stand = ref_stand
    )
  
  # Only create a factor if stand was a factor
  # in the data used to train this GAM.
  if (is.factor(training_data$stand)) {
    
    prediction_grid$stand <- factor(
      prediction_grid$stand,
      levels = levels(training_data$stand)
    )
  }
  
  # Predict after all required predictors are present
  prediction_grid$predicted_prob <- as.numeric(
    predict(
      model,
      newdata = prediction_grid,
      type = "response"
    )
  )
  
  prediction_grid$throwing_hand <- throwing_hand_label
  
  prediction_grid
}


# ------------------------------------------------------------
# 9. GENERATE BOTH PROBABILITY SURFACES
# ------------------------------------------------------------

surface_lhp <- make_spatial_surface(
  model = gam_spatial_lhp,
  training_data = train_lhp,
  throwing_hand_code = "L",
  throwing_hand_label = "Left-handed pitchers"
)

surface_rhp <- make_spatial_surface(
  model = gam_spatial_rhp,
  training_data = train_rhp,
  throwing_hand_code = "R",
  throwing_hand_label = "Right-handed pitchers"
)

surface_data_norm <- bind_rows(
  surface_lhp,
  surface_rhp
)

# Verify all surface predictions
surface_validation <- surface_data_norm %>%
  group_by(throwing_hand) %>%
  summarise(
    grid_points = n(),
    
    missing_predictions = sum(
      !is.finite(predicted_prob)
    ),
    
    min_probability = min(
      predicted_prob,
      na.rm = TRUE
    ),
    
    max_probability = max(
      predicted_prob,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  )

cat("\nSPATIAL SURFACE VALIDATION\n")

print(
  surface_validation,
  width = Inf
)

stopifnot(
  all(surface_validation$missing_predictions == 0)
)


# ------------------------------------------------------------
# 10. FIGURE 8: HANDEDNESS-NORMALIZED SPATIAL SURFACES
# ------------------------------------------------------------

figure_08_normalized <- ggplot(
  surface_data_norm,
  aes(
    x = x_relative,
    y = z_decision
  )
) +
  
  # Continuous probability surface
  geom_raster(
    aes(fill = predicted_prob),
    interpolate = TRUE
  ) +
  
  # Contours of constant strike probability
  geom_contour(
    aes(z = predicted_prob),
    breaks = c(0.25, 0.50, 0.75),
    color = "white",
    linewidth = 0.4
  ) +
  
  facet_wrap(
    ~ throwing_hand,
    nrow = 1
  ) +
  
  scale_fill_viridis_c(
    option = "C",
    limits = c(0, 1),
    breaks = seq(0, 1, 0.25),
    name = "Predicted strike\nprobability"
  ) +
  
  labs(
    title = "Strike Probability at the Decision Point",
    subtitle = "Spatial GAM predictions in a common handedness-relative coordinate system",
    x = "Horizontal position at decision point (ft)",
    y = "Vertical position at decision point (ft)",
    caption = paste(
      "Left-handed X coordinates are mirrored. Other predictors are held constant.",
      "White contours: 25%, 50%, and 75% predicted strike probability.",
      "Retrospective Statcast reconstruction."
    )
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 10.5),
    axis.title = element_text(size = 11),
    axis.text = element_text(size = 9),
    strip.text = element_text(face = "bold", size = 11),
    legend.title = element_text(size = 10, face = "bold"),
    legend.text = element_text(size = 9),
    panel.grid = element_blank(),
    panel.spacing.x = grid::unit(1.2, "cm"),
    plot.caption = element_text(
      size = 8.5,
      color = "grey40",
      hjust = 0,
      margin = margin(t = 12)
    ),
    plot.margin = margin(15, 20, 15, 15)
  )

# ------------------------------------------------------------
# 11. DISPLAY AND SAVE FIGURE
# ------------------------------------------------------------

print(figure_08_normalized)

ggsave(
  filename = paste0(
    "figures/",
    "figure_08_spatial_probability_surface_normalized.png"
  ),
  plot = figure_08_normalized,
  width = 12,
  height = 6.5,
  dpi = 300,
  bg = "white"
)


# ------------------------------------------------------------
# 12. SAVE EXPERIMENT RESULTS
# ------------------------------------------------------------

dir.create(
  "data/processed",
  recursive = TRUE,
  showWarnings = FALSE
)

saveRDS(
  list(
    comparison = spatial_comparison,
    by_hand = spatial_by_hand,
    surface_validation = surface_validation
  ),
  file = "data/processed/spatial_interaction_results.rds"
)

cat("\nFile 20 completed successfully.\n")
