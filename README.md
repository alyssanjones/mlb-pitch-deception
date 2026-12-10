# MLB Pitcher Deception

### Can a pitcher's final location be anticipated at the batter's swing-decision point?

I am investigating how predictable MLB pitches are shortly before they reach home plate, whether that predictability differs across pitchers, and whether unexpected pitch locations are associated with pitching success.

I use **2025 MLB Statcast data**, physics-based trajectory reconstruction, and generalized additive models (GAMs) in **R**. My long-term goal is to develop a validated **Decision-Point Deception Score (DPDS)** that distinguishes pitches that appear likely to finish in the zone but miss it (*false strikes*) from pitches that appear likely to miss but finish in the zone (*hidden strikes*).

> **Project status — active research (updated December 2026).** This repository documents retrospective strike-zone forecasts, release-information location models, exploratory pitcher effects, and synthetic early-flight simulations through **File 31**. These results **do not directly measure batter perception**, and **DPDS has not yet been validated**. Public Statcast trajectory coefficients are fitted using the completed pitch flight; coordinates reconstructed from them can contain future information.

## Key results

An early finding was that **accounting for pitcher handedness improves retrospective strike-zone forecasts**. I trained the models on April 2025 data, explored model designs on May 1–7, and then evaluated the frozen candidates on **May 8–14 (27,706 usable pitches)**.

| Model | Accuracy ↑ | Brier score ↓ | Log loss ↓ |
|:--|--:|--:|--:|
| Original combined GAM | 75.1% | 0.170 | 0.513 |
| **Separate LHP / RHP GAMs** | **76.4%** | **0.162** | **0.492** |
| Mirrored X, original handedness | 76.4% | 0.162 | 0.493 |
| Mirrored X, relative handedness | 76.4% | 0.162 | 0.493 |

The separate-handedness models improved accuracy by **1.3 percentage points** over the original GAM in this follow-up week. The mirrored models performed nearly as well. Differences among the handedness-aware candidates are small and have not been established as statistically significant.

![Comparison of four GAM specifications across accuracy, Brier score, and log loss](figures/figure_02_model_comparison.png)

*Figure 1. Four April-trained GAM specifications evaluated on the same May 8–14 pitches. Each panel uses its own scale to make small model differences visible; higher accuracy is better, while lower Brier score and log loss are better.*

### Why handedness matters

The original combined GAM performed worse for left-handed pitchers. On May 8–14, the separate GAMs improved the LHP Brier score from **0.179 to 0.162** and the RHP Brier score from **0.167 to 0.162**. This suggests that some of the earlier difference in model errors by throwing hand was due to how the model represented trajectories rather than a demonstrated difference in deception.

![Brier score of combined and separate models by pitcher throwing hand](figures/figure_07_handedness_brier.png)

*Figure 2. Model performance by pitcher throwing hand on May 8–14. Lower Brier scores indicate more accurate probabilistic predictions.*

## Research hypotheses

The study follows three substantive hypotheses and two supporting methodological hypotheses. I distinguish the results obtained from the current model-relative measures from the still-unanswered decision-point research question.

| Hypothesis | Null (H₀) | Alternative (H₁) | Status |
|:--|:--|:--|:--|
| **H1 — Between-pitcher variation** | No adjusted between-pitcher variation in decision-point unpredictability | Some pitchers differ | Pitcher effects detected for **release-model errors**; true decision-point H1 is untested |
| **H2 — Chase** | No adjusted relationship between DPDS and chase probability | Higher DPDS is associated with higher chase probability | Not tested |
| **H3 — Whiffs** | No adjusted relationship between DPDS and whiff probability among swings | Higher DPDS is associated with higher whiff probability | Not tested |
| **H4 — Spatial interaction** | Spatial GAM does not improve expected out-of-sample Brier score | Spatial GAM improves Brier score | Evidence from retrospective holdout and game-clustered bootstrap |
| **H5 — Repeatability** | No positive cross-period association in pitcher deception | Positive cross-period association | Positive correlation for **exploratory release-model excess-error scores**; DPDS repeatability untested |

The directional H2 and H3 alternatives are research hypotheses rather than observed findings. Any later chase/whiff tests should adjust for pitch type or pitch characteristics, count, velocity, handedness, and relevant confounding, and should use pitcher scores constructed independently of the analyzed outcomes.

## Results added after the initial repository version

### Spatial-interaction GAM: chronological validation (Files 20–21)

The spatial model uses a tensor-product smooth of horizontal and vertical decision-point position, instead of only separate additive coordinate smooths. Left- and right-handed pitchers have separate models. No refitting occurred on the May 15–21 evaluation pitches.

| May 15–21, 2025 (26,347 complete pitches) | Additive GAM | Spatial-interaction GAM |
|:--|--:|--:|
| Accuracy | 75.7% | **76.2%** |
| Brier score | 0.165 | **0.161** |
| Log loss | 0.499 | **0.487** |
| Ten-bin expected calibration error | 0.01520 | **0.00595** |

The paired difference in Brier score (additive minus spatial) was **0.00313**, with a **95% game-clustered bootstrap interval of 0.00217–0.00409**, based on 91 games and conditional on the fitted models. Spatial GAMs improved Brier score and log loss in both throwing-hand groups, although the LHP ten-bin ECE was slightly higher than for the additive model (**0.0166 versus 0.0133**). ECE is bin-dependent and should not substitute for proper scoring rules.

These are **retrospective forecasting** results: the decision-point features depend on complete-flight Statcast fits. The holdout tests generalization under that information regime, not batter-facing predictability. Model selection was influenced by prior May periods, so the results are not a final untouched-season test.

### Release + spin final-location uncertainty (File 22)

I separately fitted horizontal and vertical plate-location GAMs using release geometry, release speed, release spin rate and axis, count, and handedness. This benchmark excludes the fitted trajectory velocity/acceleration parameters and reconstructed decision-point coordinates.

The April 21–25 calibration data yielded a **90% split-conformal circular prediction radius of 21.385 inches**. Later evaluation:

| Evaluation period | Pitches | Mean 2D location error | Region coverage |
|:--|--:|--:|--:|
| April 26–30 | 20,595 | 12.2 in | 90.0% |
| May 15–21 | 26,330 | 12.2 in | 90.2% |

The radius is global rather than pitch-specific. Its approximate coverage on these periods is encouraging, but formal split-conformal guarantees assume exchangeability; sequential MLB data and subgroup differences may violate that assumption. The **±0.1-inch Hawk-Eye tracking accuracy claim is not this 21.385-inch forecasting radius**: they describe fundamentally different quantities.

### Adaptive uncertainty and pitch-type differences (File 23)

A second GAM was trained on **chronological out-of-fold location errors** from April 1–20; April 21–25 remained reserved for conformal scaling. This allows the conformal radius to vary by the pitch's release-information features.

| May 15–21 result | Fixed radius | Adaptive radius |
|:--|--:|--:|
| Coverage | 90.2% | 90.0% |
| Mean radius | 21.4 in | 21.2 in |
| Mean area | 1,437 in² | 1,423 in² |

The average radius fell **0.76%**, and mean area fell **0.97%**. The model also ranked expected error magnitude: May pitches in the lowest predicted-uncertainty quintile averaged **11.2 inches** of actual 2D error, versus **13.6 inches** in the highest quintile. These are **model-specific prediction difficulties**, not proven intrinsic unpredictability.

Subgroup coverage differs. In May, curveball (CU) coverage improved from **86.3% fixed** to **88.4% adaptive**; knuckle curve (KC) from **85.7%** to **88.2%**; four-seam (FF) coverage shifted from **92.5%** to **91.5%**. The recorded pitch type is used for diagnostics, not as a batter-known predictor.

### Pitcher-level excess errors, repeatability, and pooling (Files 24–25)

The exploratory pitch-level quantity is:

`excess_error_in = observed_2D_location_error_in - calibrated_expected_error_in`

The expected error comes from the release-information uncertainty model with a separate April calibration adjustment. Consequently, positive excess error means **our model underpredicted that pitcher's actual location error**, not that a hitter was fooled.

Across **226 pitchers** with at least 25 pitches in each of the April 26–30 and May 15–21 periods, the Pearson correlation of mean pitcher excess error was **0.327** (2,000 matched-pitcher bootstrap resamples; **95% interval 0.197–0.459**); Spearman was **0.330**. More demanding pitch/game requirements retained positive correlations, but their eligible populations changed and one comparison had only 13 pitchers.

For descriptive pitcher rankings, I required **at least 50 pitches, three games, and 15 pitches in each period**. This retained **177 of 496 pitchers**. Game-resampled uncertainty and empirical-Bayes-style shrinkage change some extreme ranks considerably. Especially with only three appearances, nominally narrow game-bootstrap intervals can be misleading. These preliminary leaderboards are **not final DPDS rankings**.

### Hierarchical pitcher effects and diagnostics (Files 26–28)

A Gaussian mixed model of excess error included fixed evaluation-period effects and crossed pitcher/game random intercepts. A Gamma mixed model of **positive raw location error**, with `log(expected_error_in)` as an offset, tested whether pitcher differences persisted with a right-skewed response. A third Gamma model retrospectively adjusted for recorded pitch type.

| Analysis | Observed result |
|:--|:--|
| Gaussian pitcher variance | 0.636 in²; game variance 0.0961 in² |
| Gaussian null-bootstrap likelihood ratio | LR 77.8; reported p 0.010 with 99 simulations |
| Gamma pitcher variance | 0.00383 on log scale; game variance 0.000272 |
| Gamma null-bootstrap likelihood ratio | LR 58.9; reported p 0.0105 with 94 valid simulations |
| Gamma vs Gaussian pitcher-ranking Spearman correlation | 0.996 |
| Pitch-type-adjusted Gamma pitcher variance | 0.00392 (approximately +2.35% over unadjusted) |
| Adjusted vs unadjusted Gamma ranking correlation | Spearman 0.992 |
| Adding pitch type to Gamma full model | LR 17.19, df 8, nominal p 0.0282; AIC approximately 1 point lower |

The bootstrap p-values are **resolution-limited**, and inference remains **provisional** because the fitted distributions have detectable shortcomings. In the unadjusted Gamma model, DHARMa reported **uniformity p = 5.31×10⁻¹⁵**, **dispersion = 0.89281 (underdispersion; p < 2.2×10⁻¹⁶)**, and **198/18,739 outliers (p = 0.0001295)**. Adding recorded pitch type did not resolve these issues. These findings justify further work on robust H1 inference; they do **not** establish a validated pitcher deception skill.

### Synthetic observation-limited trajectory experiments (Files 29–31)

These experiments calculate synthetic ball positions from the public **full-flight-fitted trajectory**, then perturb them with **assumed tracking errors** and extrapolate to the plate. They are feasibility/sensitivity studies, **not independent camera observations** and **not leakage-free forecasts**.

File 29 used two positions at **225 and 175 ms before plate crossing**, extrapolated with constant velocity. File 30 compared three observations at **275, 225, and 175 ms** using a quadratic acceleration estimate. File 31 extended this to linear/quadratic least-squares fits with **3, 5, 11, and 21 positions**, all ending at 175 ms before the plate. A consistent 500-pitch pilot was used.

| Assumed independent Gaussian position-noise SD | Two-point velocity MAE | Three-point quadratic MAE | 21-point quadratic MAE |
|:--|--:|--:|--:|
| 0 in | 6.42 in | 0.0457 in | Approximately the reconstruction residual |
| 0.10 in | 6.45 in | 3.07 in | **1.66 in** |
| 0.25 in | 6.61 in | 7.53 in | **4.17 in** |
| 0.50 in | 7.19 in | 15.2 in | Not the best-performing method |
| 1.00 in | 9.37 in | 30.4 in | Not the best-performing method |

At 0.50-inch assumed noise, **two-point velocity** had the lowest reported MAE (**7.19 in**). At 1.00-inch noise, **21-point linear regression** did best (**8.28 in**). Under the specified independent-error assumptions, theoretical noise amplification for two-point extrapolation was **5.70×**, versus **24.2×** for three-point acceleration, **13.4×** for 21-point quadratic regression, and **1.64×** for 21-point linear regression.

The apparent near-exact quadratic performance at zero noise is a consequence of reconstructing a trajectory from the same constant-acceleration family used to generate the points. It is **not** independent physical validation.

### Published Statcast/Hawk-Eye accuracy reference

In an **August 20, 2020** announcement, Hawk-Eye Innovations and MLB stated approximately **±0.1-inch** ball/player tracking accuracy. MLB also describes the 2023 upgrade of five high-frame-rate Statcast cameras from **100 to 300 frames per second**.

Sources:
- [Hawk-Eye/MLB 2020 press release](https://sony.mediaroom.com/2020-08-20-Hawk-Eye-Innovations-and-MLB-Introduce-Next-Gen-Baseball-Tracking-and-Analytics-Platform)
- [MLB Statcast glossary](https://www.mlb.com/glossary/statcast)
- [MLB 2020 technology overview](https://www.mlb.com/news/mlb-technology-updates-for-2020)

**Interpretation:** ±0.1 inch is a vendor-reported system accuracy claim, **not** a documented standard deviation, independent-frame noise distribution, strict per-coordinate bound, or time-correlation estimate. Similarly, 300 fps is camera capture speed, not proof that independently accurate 3D positions are available every 3.33 ms. Future simulations will use this published claim as an **accuracy reference**, with explicit alternative assumptions about independent noise, serial correlation, and systematic bias. I will not describe assumed `rnorm(sd = 0.1)` as a measured Hawk-Eye noise model.

## How the analysis works

### 1. Reconstruct pitch flight

I download regular-season pitch-level data using [`baseballr`](https://billpetti.github.io/baseballr/) and use Statcast's fitted velocity and acceleration coefficients to reconstruct each pitch's trajectory. The coordinate calculation follows a constant-acceleration representation:

```text
x(t) = x0 + vx0*t + 0.5*ax*t²
z(t) = z0 + vz0*t + 0.5*az*t²
```

The model aligns release coordinates to the **50-foot reference plane** before calculating the ball's position. I estimate a decision point **175 milliseconds before plate crossing** and have explored 150 ms and 200 ms alternatives. The reconstructed plate positions match Statcast's reported locations very closely (approximately **0.0025 ft mean absolute error per axis**), which checks the reconstruction arithmetic—not the independence of the original tracking data.

![Reconstructed pitch flight with the estimated decision point marked](figures/figure_01_trajectory_example.png)

*Figure 3. Example reconstructed pitch in side view. The colored segments distinguish flight before and after the assumed decision point. This is a reconstruction of a full-flight fit, not a set of independently observed pre-decision positions.*

### 2. Define the strike-zone outcome

I calculate a geometric strike-zone label (`strike_overlap`) using the pitch's recorded plate-crossing coordinates, pitch-specific `sz_top` and `sz_bot`, the plate's **8.5-inch half-width**, and a **1.45-inch ball radius**. A pitch is labeled a strike if any part of the modeled ball overlaps the zone. I retain a stricter ball-center label for sensitivity analyses. These labels describe geometry, not an umpire's call.

### 3. Predict whether the pitch finishes in the zone

I began with a constant strike-probability model and a logistic regression using pre-pitch context. I then trained a GAM using count, batter and pitcher handedness, and the reconstructed three-dimensional decision-point location.

The GAM uses smooth terms to model nonlinear relationships between position and the probability of a strike. After observing differences by throwing hand, I compared:

- A single combined GAM.
- Separate GAMs for left-handed and right-handed pitchers.
- A combined GAM with left-handed horizontal decision-point coordinates mirrored into a common orientation, using two handedness representations.

I evaluate **classification accuracy**, **Brier score**, **log loss**, and probability calibration, with chronological separation between model training and later evaluation dates.

![Calibration curve comparing predicted and observed strike probabilities](figures/figure_03_calibration_plot.png)

*Figure 4. Calibration of the selected available model predictions on the plotted May evaluation period. The dashed diagonal represents perfect calibration.*

### 4. Examine unexpected outcomes

I distinguish two kinds of incorrect strike-zone forecasts:

| Error type | Prediction | Actual location |
|:--|:--|:--|
| **False strike** | Inside the zone | Outside the zone |
| **Hidden strike** | Outside the zone | Inside the zone |

The basic classification uses a **0.50** probability threshold. A more restrictive exploratory analysis counts *confident* false strikes when the model predicts a strike probability of at least **0.70**, and *confident* hidden strikes when it predicts at most **0.30**.

![Breakdown of correct classifications, false strikes, and hidden strikes](figures/figure_04_prediction_breakdown.png)

*Figure 5. Distribution of prediction outcomes. These are model errors and should not be interpreted as directly observed visual deception.*

The frequency of confident errors also varies by pitch type. To avoid confusing different base rates, I calculate false-strike rates among **actual balls** and hidden-strike rates among **actual strikes**.

![Coxcomb visualization of conditional error rates by pitch type](figures/figure_05_pitch_type_errors.png)

*Figure 6. Conditional error rates by pitch type, displayed as two coxcomb charts. The wedge areas represent rates rather than pitch counts; only pitch types meeting the script's sample thresholds are included.*

### 5. Explore pitcher-level differences

I began an observed-versus-expected adjustment to account for characteristics such as pitch type, velocity, movement, count, and handedness. A positive value means a pitcher produced more confident forecast errors than expected under the adjustment model.

![Exploratory ranking of pitchers by adjusted excess confident-error rates](figures/figure_06_exploratory_pitchers.png)

*Figure 7. Exploratory pitcher rankings from the earlier May 1–7 adjustment analysis. These values use the original combined GAM, have limited game-level samples, and are **not** validated DPDS rankings.*

This early diagnostic is not a finished leaderboard. Later Files 24–28 assess sample-size sensitivity, repeatability, shrinkage, and hierarchical pitcher effects, but none of those error-based rankings constitutes a validated DPDS.

## Data and reproducibility

### Data windows

| Period | Purpose | Usable pitches |
|:--|:--|--:|
| April 2025 | Model development and April validation | 108,400 complete trajectory records across the month |
| May 1–7, 2025 | Initial evaluation and handedness-model exploration | 27,640 |
| May 8–14, 2025 | Frozen-model chronological follow-up | 27,706 |
| May 15–21, 2025 | Later retrospective spatial-GAM holdout | 26,347 complete trajectory records |
| May 15–21, 2025 | Release + spin location-model evaluation | 26,330 complete release/spin records |

The April model-fitting, tuning, and development-evaluation dates are separated within the month. See the training scripts for those boundaries. I download May data by individual day to avoid truncated multi-day responses, and I check for duplicate pitch identifiers.

### Repository layout

```text
MLB-Pitcher-Deception/
├── README.md
├── RUN_ORDER.md
├── CODE_REVIEW.md
├── .gitignore
├── scripts/
│   ├── 01_data_collection.R
│   ├── 02_trajectory_reconstruction.R
│   ├── 03_strike_zone.R
│   ├── 04_deception_model.R
│   ├── 05_expand_statcast.R
│   ├── 06_may_validation.R
│   ├── 07_verify_may_download.R
│   ├── 08_may_evaluation.R
│   ├── 09_pitch_mix_adjustment.R
│   ├── 10_expand_may.R
│   ├── 11_handedness_models.R
│   ├── 12_handedness_validation.R
│   ├── 13_generate_figures.R
│   ├── ...                  # Additional modeling experiments (Files 14–19)
│   ├── 20_spatial_interaction_gam.R
│   ├── 21_spatial_gam_validation.R
│   ├── 22_probabilistic_location_model.R
│   ├── 23_adaptive_location_uncertainty.R
│   ├── 24_pitcher_unpredictability.R
│   ├── 25_pitcher_score_uncertainty.R
│   ├── 26_hierarchical_pitcher_effects.R
│   ├── 27_gamma_mixed_model_sensitivity.R
│   ├── 28_pitch_type_adjusted_gamma_model.R
│   ├── 29_early_flight_direction_feasibility.R
│   ├── 30_three_point_trajectory_feasibility.R
│   └── 31_multi_point_trajectory_regression.R
├── figures/                 # Committed PNG and PDF figures
├── data/                    # Local Statcast data; not committed
└── models/                  # Local trained objects; not committed
```

### Run the analysis

I use **R / RStudio** with the packages `baseballr`, `tidyverse`, `mgcv`, and `scales`. Later experiments also use `lme4`, `glmmTMB`, and (optionally) `DHARMa`.

```r
install.packages(c("baseballr", "tidyverse", "mgcv", "scales", "lme4", "glmmTMB", "DHARMa"))
```

Once the raw data files have been downloaded and verified using the acquisition scripts, run the analysis **from the repository root**, in the order below:

```r
source("scripts/01_data_collection.R")
source("scripts/02_trajectory_reconstruction.R")
source("scripts/03_strike_zone.R")
source("scripts/04_deception_model.R")
source("scripts/08_may_evaluation.R")
source("scripts/09_pitch_mix_adjustment.R")
source("scripts/11_handedness_models.R")
source("scripts/12_handedness_validation.R")
source("scripts/13_generate_figures.R")
```

For first-time data acquisition, additional setup, and script dependencies, see **[RUN_ORDER.md](RUN_ORDER.md)**. The plotting script generates both PNG and PDF versions. Raw Statcast downloads and trained objects are intentionally excluded from version control; scripts currently exchange some objects through the R session, so follow the documented execution order. **Files 20–31 have additional state/data dependencies described in their comments. Confirm the script files and generated figures are present before committing; this README does not create those files.**

## Limitations and next steps

**The central obstacle is the information set available to the batter.** Reconstructed positions at 175 ms before plate crossing are derived from coefficients fitted using the entire pitch. Synthetic observations drawn from those fits retain this retrospective dependence. A model can be excellent at predicting Statcast plate location and still fail to represent what a hitter could see.

Other limitations include an assumed decision time (175 ms, with alternatives to test), approximations to the strike zone, selection and repeated analysis of May validation periods, small numbers of games for some pitchers, possible omitted trajectory predictors, model-dependent error definitions, imperfect Gamma residual diagnostics, and unknown per-frame tracking error distributions.

**Next research phase:**
1. Test **serially correlated and systematic measurement error** in multi-point trajectory simulations, using the published Hawk-Eye accuracy claim only as a reference, not an assumed Gaussian SD.
2. Obtain independent timestamped pre-decision ball positions, if accessible; otherwise label this line of work simulation-only.
3. Explore models that use only **observations actually available up to the decision point**, and test sensitivity to 150, 175, and 200 ms.
4. Re-estimate pitcher effects with robust uncertainty and untouched chronological data; develop false-strike versus hidden-strike measures only after validating the information set.
5. Evaluate H2 and H3 (chase and whiff associations) without using the same outcomes to construct pitcher scores, controlling for relevant pitch and game characteristics.

**The central question remains open:** Which pitchers make their pitches' final locations hardest to anticipate at the batter's swing-decision point—and does that unpredictability contribute to pitching success?
