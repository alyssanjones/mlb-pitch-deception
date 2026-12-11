# Run from the repository root in RStudio.
# Uses reported summary statistics from Files 21, 23, 24 and 31.
# No simulated pitcher-level data or fabricated calibration points.
library(tidyverse)
dir.create('figures', showWarnings = FALSE)
base_theme <- theme_minimal(base_size = 13) + theme(plot.title = element_text(face = 'bold'), panel.grid.minor = element_blank(), legend.position = 'bottom', plot.caption = element_text(hjust = 0))
cols <- c('Additive GAM' = '#64748B', 'Spatial GAM' = '#007C83', 'Fixed' = '#64748B', 'Adaptive' = '#007C83')
save_plot <- function(p, name, width = 9, height = 5) {
  ggsave(file.path('figures', paste0(name, '.png')), p, width = width, height = height, dpi = 300, bg = 'white')
}
# File 21: proper scoring rules on the later chronological holdout.
validation <- tribble(~metric, ~model, ~score,
 'Brier score', 'Additive GAM', .165,
 'Brier score', 'Spatial GAM', .161,
 'Log loss', 'Additive GAM', .499,
 'Log loss', 'Spatial GAM', .487)
p <- ggplot(validation, aes(model, score, fill = model)) + geom_col(width = .6) + geom_text(aes(label = sprintf('%.3f', score)), vjust = -.5) + facet_wrap(~metric, scales = 'free_y') + scale_fill_manual(values = cols) + scale_y_continuous(expand = expansion(mult = c(0,.15))) + labs(title = 'Spatial interaction improves retrospective forecasts', subtitle = 'May 15–21, 2025 | 26,347 complete pitches | Lower is better', x = NULL, y = 'Score', caption = 'Full-flight-fitted trajectory features; not batter-facing forecasts.') + base_theme + theme(legend.position = 'none')
save_plot(p, 'readme_spatial_validation')
# File 23: actual errors by predicted uncertainty quintile.
uncertainty <- tibble(quintile = 1:5, observed = c(11.2,11.7,11.9,12.5,13.6), radius = c(19.2,20.3,21.1,22.0,23.5)) %>% pivot_longer(-quintile, names_to = 'series', values_to = 'inches') %>% mutate(series = recode(series, observed = 'Observed mean error', radius = 'Mean 90% region radius'))
p <- ggplot(uncertainty, aes(quintile, inches, color = series)) + geom_line(linewidth = 1) + geom_point(size = 3) + scale_x_continuous(breaks = 1:5) + scale_y_continuous(limits = c(0,26)) + scale_color_manual(values = c('Observed mean error' = '#007C83', 'Mean 90% region radius' = '#64748B')) + labs(title = 'Predicted uncertainty separates easier and harder pitches', subtitle = 'Release + spin benchmark | May 15–21, 2025', x = 'Predicted uncertainty quintile (low to high)', y = 'Inches', color = NULL, caption = 'Model-relative location uncertainty; not validated deception.') + base_theme
save_plot(p, 'readme_adaptive_uncertainty')
# File 31: use actual saved simulation summaries, not estimates from screenshots.
f <- 'data/processed/multi_point_trajectory_regression.rds'
if (!file.exists(f)) stop('Run File 31 before generating the tracking-noise figure.')
noise <- readRDS(f)$model_summary %>% filter(model == 'Two-point velocity' | observations %in% c(3,21) & degree == 2 | observations == 21 & degree == 1)
p <- ggplot(noise, aes(noise_sd_in, location_mae_in, color = model)) + geom_line(linewidth = 1) + geom_point(size = 2.5) + geom_vline(xintercept = .1, linetype = 'dashed', color = 'grey45') + scale_x_continuous(breaks = c(0,.1,.25,.5,1)) + scale_color_manual(values = c('Two-point velocity' = '#374151','Quadratic regression (3 points)' = '#C2410C','Quadratic regression (21 points)' = '#007C83','Linear regression (21 points)' = '#2563EB')) + labs(title = 'Curvature estimation trades accuracy for noise sensitivity', subtitle = '500 pitches | 20 repetitions | 175 ms decision window', x = 'Assumed independent Gaussian position noise SD (in)', y = 'Mean 2D location error (in)', color = NULL, caption = 'Dashed line: 0.1-in assumed SD, not a measured Hawk-Eye SD. Synthetic full-flight-derived positions.') + base_theme + theme(legend.position = 'bottom') + guides(color = guide_legend(nrow = 2))
save_plot(p, 'readme_tracking_noise', height = 6)
