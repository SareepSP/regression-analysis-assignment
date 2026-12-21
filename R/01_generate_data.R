# =============================================================================
# 01_generate_data.R  —  Part A, Dataset 1 (linear regression)
#
# Simulates quality of life (qol, 0-100) in Malaysian working adults as a
# function of years working, physical activity, obesity, and a
# physical activity x obesity interaction.
#
# Run from the project root:   Rscript R/01_generate_data.R
#
# Outputs
#   data/raw/qol_data.csv         the dataset an analyst receives (n = 400)
#   data/raw/true_parameters.csv  every parameter used, for later comparison
#   data/raw/planted_points.csv   4 deliberately unusual rows (for Part D checks)
#   data/README.md                how the data were generated + codebook
#
# Data-generating model (the "truth")
#   qol = b0 + b1*years_working + b2*phys_activity + b3*obese
#            + b4*phys_activity*obese + e,          e ~ Normal(0, sigma^2)
#   then clipped to [0, 100].
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tibble)
  library(glue)
})

# Paths are relative to the project root; stop early if run from elsewhere.
if (!file.exists("R/01_generate_data.R")) {
  stop("Run this script from the project root, e.g.  Rscript R/01_generate_data.R")
}
dir.create("data/raw", recursive = TRUE, showWarnings = FALSE)

# -----------------------------------------------------------------------------
# 0. Reproducibility
# -----------------------------------------------------------------------------
# The seed is today's date (2026-12-21), which is easy to remember and cite.
# Every random draw below happens in a fixed order after this call, so
# re-running the script reproduces the dataset exactly.
SEED <- 20261221
set.seed(SEED)
n <- 400 # required by the brief

# -----------------------------------------------------------------------------
# 1. years_working (continuous, 0-40 years)
# -----------------------------------------------------------------------------
# A uniform 0-40 would say a 39-year veteran is as common as a 5-year worker,
# which is unrealistic. In a working population, early- and mid-career workers
# outnumber people near retirement (Malaysia's retirement age is 60, so 40
# years of work is near the maximum). A scaled Beta(1.6, 2.4) gives:
#   * hard bounds of exactly 0 and 40 (no clipping needed),
#   * mean = 40 * 1.6 / (1.6 + 2.4) = 16 years,
#   * SD of about 8.8 years and a right skew (long tail towards 40).
yw_shape1 <- 1.6
yw_shape2 <- 2.4
yw_max <- 40
years_working <- round(yw_max * rbeta(n, yw_shape1, yw_shape2), 1)

# -----------------------------------------------------------------------------
# 2. phys_activity (continuous score, 0-10)
# -----------------------------------------------------------------------------
# Physical activity tends to fall with age and career length (time pressure,
# family duties, ageing). The mean score is modelled on the logit scale so
# that it always stays inside (0, 10):
#   mean proportion = plogis(0.20 - 0.015 * years_working)
#     0 years  -> plogis(0.20)  = 0.55 -> mean score 5.5
#     40 years -> plogis(-0.40) = 0.40 -> mean score 4.0
# A mild decline of 1.5 points over a whole career gives a modest negative
# correlation (about -0.2) with years_working. This is realistic, and it makes
# the multicollinearity checks meaningful without causing real collinearity.
# The score itself is 10 * Beta(mu * phi, (1 - mu) * phi). With precision
# phi = 5 the SD is about 2 points, so the full 0-10 range gets used.
pa_logit_int <- 0.20
pa_logit_slope <- -0.015
pa_phi <- 5
pa_mu <- plogis(pa_logit_int + pa_logit_slope * years_working)
phys_activity <- round(10 * rbeta(n, pa_mu * pa_phi, (1 - pa_mu) * pa_phi), 1)

# -----------------------------------------------------------------------------
# 3. obesity (factor: "not obese" = reference, "obese")
# -----------------------------------------------------------------------------
# Target prevalence 25%: an illustrative value for working adults. (Recent
# Malaysian national survey figures for adult obesity appear to be around one in
# five, but the exact figure and BMI cut-off were not verified against the
# primary report, so no survey is cited.) It also gives
# about 100 obese participants, enough to estimate the obese group's activity
# slope with useful precision.
# Obesity depends on the other covariates (logistic model):
#   * -0.25 per activity point (OR = 0.78): more active people are less often
#     obese. This is the main source of covariate correlation.
#   * +0.03 per year working (OR = 1.03/yr, about 1.35 per decade): weight
#     gain with age and sedentary years.
# Covariates are centred (activity at 5, years at 15) so that the intercept is
# the log-odds for a "typical" worker. That intercept is then solved
# numerically, so the expected prevalence in this sample is exactly 25%.
ob_target_prev <- 0.25
ob_b_pa <- -0.25
ob_b_yrs <- 0.03
ob_lp_rest <- ob_b_pa * (phys_activity - 5) + ob_b_yrs * (years_working - 15)
ob_int <- uniroot(
  function(a) mean(plogis(a + ob_lp_rest)) - ob_target_prev,
  interval = c(-5, 5)
)$root
obese01 <- rbinom(n, 1, plogis(ob_int + ob_lp_rest))
obesity <- factor(ifelse(obese01 == 1, "obese", "not obese"),
                  levels = c("not obese", "obese"))

# -----------------------------------------------------------------------------
# 4. qol (continuous, 0-100) — the outcome
# -----------------------------------------------------------------------------
# Think of a 0-100 transformed QoL score (as in SF-36 or WHOQOL-BREF domain
# scores). Working-adult means are typically in the 60s-70s with SDs around
# 15, and minimal important differences are a few points (about 3-5).
#
# b0 = 62    QoL of a non-obese person with 0 years working and activity 0.
#            Inactive people sit below the population mean. With average
#            covariates the predicted mean is about 63, a typical value.
# b1 = -0.25 per year working: cumulative work strain, ageing and chronic
#            conditions. Over a 40-year career that is -10 points: modest
#            yearly, but meaningful over a career.
# b2 = +1.8  per activity point in NON-obese people. Going from inactive (2)
#            to active (8) adds about 11 points, consistent with the robust
#            positive link between activity and HRQoL.
# b3 = -24   obese vs not obese at activity = 0 (the extrapolated corner).
#            Set to -10 * b4, so the obesity gap closes exactly at the top
#            of the activity scale and the lines never cross:
#              gap(pa) = -24 + 2.4 * pa  ->  -24 at 0, -12 at 5, 0 at 10.
#            At the typical activity of obese people (about 4) the gap is
#            about -14, a clear but plausible HRQoL deficit for obesity.
# b4 = +2.4  INTERACTION: the activity slope in obese people is
#            1.8 + 2.4 = 4.2 points per unit, more than double. This reflects
#            the "fitness offsets fatness" idea: obese people start lower, so
#            they have more to gain from activity (physical functioning,
#            mood, pain). The lines converge and meet at pa = 10.
# sigma = 10 residual SD: everything not measured here (income, illness,
#            family, personality). The covariates then explain about 40-45%
#            of the variance and the total SD is about 13-14, realistic for
#            QoL.
#
# DESIGN CHECK (revised 2026-12-21). The first version used b3 = -16,
# b4 = +1.6, sigma = 9 and planted points about 5 SD from their true means.
# In 600 simulated datasets, those planted points cut the power to detect b4
# from 82% to about 26%, so the interaction was usually hidden. With the
# values above and the planted points at 3-3.5 SD (section 5), the simulated
# power is about 90%, the mean estimate of b4 is about 1.9 (the planted points
# still pull it down visibly) and the mean model R^2 is about 0.43. The values
# were chosen from these simulations, NOT from the result of this seed.
b0 <- 62
b_years <- -0.25
b_pa <- 1.8
b_obese <- -24
b_pa_obese <- 2.4
sigma <- 10

mu <- b0 + b_years * years_working + b_pa * phys_activity +
  b_obese * obese01 + b_pa_obese * phys_activity * obese01
qol_unbounded <- mu + rnorm(n, mean = 0, sd = sigma)

# Keep qol inside its 0-100 scale. A real questionnaire score cannot fall
# outside it, so out-of-range values are set to the nearest bound (floor and
# ceiling effects). The number of clipped values is reported, so readers know
# how much the bounds distort the otherwise linear model.
n_clip_low <- sum(qol_unbounded < 0)
n_clip_high <- sum(qol_unbounded > 100)
qol <- round(pmin(pmax(qol_unbounded, 0), 100), 1)

dat <- tibble(
  id = seq_len(n),
  years_working = years_working,
  phys_activity = phys_activity,
  obesity = obesity,
  qol = qol
)

# How strong is the signal in the clean data? Squared correlation between the
# true mean and the observed outcome = the R^2 the true model would reach.
signal_r2 <- cor(mu, qol)^2

# -----------------------------------------------------------------------------
# 5. Planted influential / unusual observations (for Part D)
# -----------------------------------------------------------------------------
# Four rows (random ids) are overwritten with unusual but possible values.
# n stays 400. Each planted QoL is set k residual SDs away from the TRUE mean
# at its covariate values (qol = true mean + k * sigma). Its unusualness is
# therefore defined on the model's own scale, and stays consistent if the
# parameters change. |k| of 3-3.5 is rare under normal errors (about 1 in 400
# to 1 in 2000) but not absurd. Each point teaches something different in the
# influence analysis:
#   P1  obese, very active, long career, very low QoL. High leverage
#       (activity 9.8 is rare among obese people) AND a large negative
#       residual, so it should pull the interaction (b4) down: high Cook's D
#       and a large DFBETAS for the interaction.
#   P2  non-obese, inactive, new worker, near-maximal QoL. An extreme corner of
#       the covariate space with a large positive residual, so it should pull
#       the activity slope (b2) down.
#   P3  obese, inactive, new worker, high QoL. Opposes the obesity gap, so it
#       should show in the DFBETAS for obesity (b3) and the interaction.
#   P4  non-obese, average everything, very low QoL. A pure outlier: huge
#       residual but LOW leverage, so little influence. This contrasts
#       "outlier" with "influential".
true_mean <- function(years_working, phys_activity, obese01) {
  b0 + b_years * years_working + b_pa * phys_activity +
    b_obese * obese01 + b_pa_obese * phys_activity * obese01
}
planted_spec <- tribble(
  ~label, ~years_working, ~phys_activity, ~obesity, ~k_sigma,
  ~expected_role,
  "P1", 38.5, 9.8, "obese",     -3.0,
  "high leverage + large negative residual -> pulls interaction down",
  "P2",  0.5, 0.2, "not obese",  3.5,
  "covariate-space corner + large positive residual -> pulls activity slope down",
  "P3",  2.0, 0.4, "obese",      3.0,
  "obese, inactive, high QoL -> shrinks obesity gap, pulls interaction down",
  "P4", 15.0, 5.0, "not obese", -5.0,
  "outlier with low leverage -> large residual, little influence"
) %>%
  mutate(qol = round(true_mean(years_working, phys_activity, obesity == "obese") +
                       k_sigma * sigma, 1),
         obesity = factor(obesity, levels = levels(dat$obesity)))
stopifnot(all(between(planted_spec$qol, 0, 100)))

planted_ids <- sort(sample(dat$id, nrow(planted_spec)))
planted <- planted_spec %>% mutate(id = planted_ids, .before = 1)

# Keep the values each row had before it was overwritten, for transparency.
original_values <- dat %>%
  filter(id %in% planted_ids) %>%
  rename_with(~ paste0("original_", .x), -id)

dat <- rows_update(dat, select(planted, id, years_working, phys_activity, obesity, qol),
                   by = "id")

planted_out <- planted %>%
  mutate(true_mean_qol = round(true_mean(years_working, phys_activity, obesity == "obese"), 1),
         deviation_from_true_mean = qol - true_mean_qol) %>%
  left_join(original_values, by = "id") %>%
  relocate(expected_role, .after = last_col())

# -----------------------------------------------------------------------------
# 6. Checks
# -----------------------------------------------------------------------------
stopifnot(
  nrow(dat) == n,
  all(between(dat$years_working, 0, 40)),
  all(between(dat$phys_activity, 0, 10)),
  all(between(dat$qol, 0, 100)),
  identical(levels(dat$obesity), c("not obese", "obese")),
  !anyNA(dat)
)

# -----------------------------------------------------------------------------
# 7. Save outputs
# -----------------------------------------------------------------------------
write_csv(dat, "data/raw/qol_data.csv")

true_params <- tribble(
  ~component, ~parameter, ~lm_term, ~value, ~description,
  "outcome", "b0", "(Intercept)", b0, "qol for not obese, 0 years working, phys_activity 0",
  "outcome", "b1", "years_working", b_years, "change in qol per year working",
  "outcome", "b2", "phys_activity", b_pa, "change in qol per activity point (not obese)",
  "outcome", "b3", "obesityobese", b_obese, "obese minus not obese at phys_activity 0",
  "outcome", "b4", "phys_activity:obesityobese", b_pa_obese, "extra activity slope in obese (obese slope = b2 + b4)",
  "outcome", "sigma", NA, sigma, "residual SD of qol before clipping",
  "years_working", "shape1", NA, yw_shape1, "years_working = 40 * Beta(shape1, shape2)",
  "years_working", "shape2", NA, yw_shape2, "years_working = 40 * Beta(shape1, shape2)",
  "phys_activity", "logit_intercept", NA, pa_logit_int, "logit of mean activity proportion at 0 years",
  "phys_activity", "logit_slope_years", NA, pa_logit_slope, "change in logit mean activity per year working",
  "phys_activity", "precision_phi", NA, pa_phi, "Beta precision (higher = less spread)",
  "obesity", "target_prevalence", NA, ob_target_prev, "expected proportion obese",
  "obesity", "logit_intercept", NA, round(ob_int, 4), "calibrated; log-odds at phys_activity 5, years 15",
  "obesity", "logit_phys_activity", NA, ob_b_pa, "log-odds change per activity point (centred at 5)",
  "obesity", "logit_years_working", NA, ob_b_yrs, "log-odds change per year (centred at 15)",
  "design", "seed", NA, SEED, "set.seed() value",
  "design", "n", NA, n, "number of observations",
  "design", "n_clipped_at_0", NA, n_clip_low, "simulated qol values set to 0",
  "design", "n_clipped_at_100", NA, n_clip_high, "simulated qol values set to 100",
  "design", "n_planted", NA, nrow(planted), "rows overwritten with planted unusual values (see planted_points.csv)",
  "design", "simulated_power_b4", NA, 0.90, "approx. power to detect b4 at alpha 0.05, n = 400, with planted points (600 simulated datasets)"
)
write_csv(true_params, "data/raw/true_parameters.csv")
write_csv(planted_out, "data/raw/planted_points.csv")

# -----------------------------------------------------------------------------
# 8. data/README.md (written from the live values so it can never go stale)
# -----------------------------------------------------------------------------
md_table <- function(df) {
  df <- mutate(df, across(everything(), ~ ifelse(is.na(.x), "", as.character(.x))))
  header <- paste0("| ", paste(names(df), collapse = " | "), " |")
  rule <- paste0("|", paste(rep("---", ncol(df)), collapse = "|"), "|")
  rows <- apply(df, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))
  paste(c(header, rule, rows), collapse = "\n")
}

n_obese <- sum(dat$obesity == "obese")
codebook <- tribble(
  ~variable, ~type, ~`units / levels`, ~`observed range`, ~description,
  "id", "integer", "1-400", glue("{min(dat$id)}-{max(dat$id)}"), "participant identifier",
  "years_working", "continuous (1 dp)", "years, 0-40",
  glue("{min(dat$years_working)}-{max(dat$years_working)}"), "total years in paid employment",
  "phys_activity", "continuous (1 dp)", "score, 0-10",
  glue("{min(dat$phys_activity)}-{max(dat$phys_activity)}"), "physical activity score (higher = more active)",
  "obesity", "factor", "\"not obese\" (reference), \"obese\"",
  glue("{n - n_obese} not obese / {n_obese} obese"), "obesity status (BMI >= 30)",
  "qol", "continuous (1 dp)", "score, 0-100",
  glue("{min(dat$qol)}-{max(dat$qol)}"), "quality-of-life score (higher = better); outcome"
)

readme <- glue(
"# Dataset 1 — simulated quality-of-life data (linear regression)

Generated by `R/01_generate_data.R` on {Sys.Date()} with {R.version.string}.
**Seed:** `set.seed({SEED})` · **n:** {n}

Re-create it exactly by running, from the project root:

```
Rscript R/01_generate_data.R
```

## Files in `data/raw/`
- `qol_data.csv`: the analysis dataset (one row per participant).
- `true_parameters.csv`: every parameter used to simulate the data. Compare fitted coefficients
  with the `outcome` rows (column `lm_term` matches the names `coef(lm(...))` returns).
- `planted_points.csv`: four rows deliberately overwritten with unusual values (see below).

## How the data were generated
The context is Malaysian working adults. Covariates are drawn first, then the outcome.

1. **years_working** = 40 × Beta({yw_shape1}, {yw_shape2}): bounded at 0 and 40, mean 16 years,
   right-skewed, because there are more early- and mid-career workers than workers near retirement.
2. **phys_activity** = 10 × Beta(μφ, (1−μ)φ) with μ = logit⁻¹({pa_logit_int} {pa_logit_slope} × years_working)
   and φ = {pa_phi}. The mean score falls from about 5.5 (new workers) to about 4.0 (40 years); the SD is about 2.
3. **obesity** ~ Bernoulli(p), logit(p) = {round(ob_int, 3)} {ob_b_pa} × (phys_activity − 5) + {ob_b_yrs} × (years_working − 15).
   The intercept was calibrated so the expected prevalence is {ob_target_prev * 100}% (an illustrative
   value for working adults). Less active and longer-working people are more often obese, so the covariates are mildly correlated.
4. **qol** = {b0} {b_years} × years_working + {b_pa} × phys_activity {b_obese} × obese
   + {b_pa_obese} × phys_activity × obese + ε, with ε ~ N(0, {sigma}²), then clipped to [0, 100].
   - Activity slope: {b_pa} points per unit if not obese, {b_pa + b_pa_obese} if obese. Activity helps obese
     people more, so the obesity gap shrinks from {b_obese} at activity 0 to {b_obese + 5 * b_pa_obese} at 5
     and {b_obese + 10 * b_pa_obese} at 10.
   - **Clipping:** {n_clip_low} value(s) were set to 0 and {n_clip_high} value(s) to 100.
   - The true mean explains about {round(100 * signal_r2)}% of the variance in qol (R² of the true model,
     before the planted rows).
5. **Planted unusual observations:** after simulation, {nrow(planted)} rows (ids {paste(planted_ids, collapse = ', ')})
   were overwritten to test the influence diagnostics in Part D. Each planted QoL is the true mean at
   its covariate values plus k × σ (column `k_sigma`). Their original values and intended roles are in
   `planted_points.csv`:

{md_table(select(planted_out, label, id, years_working, phys_activity, obesity, k_sigma, qol, true_mean_qol, expected_role))}

## Design check (why these values)
The first version (b3 = −16, b4 = +1.6, σ = 9, planted points about 5σ from their true means) was
checked by simulating 600 datasets. The planted points cut the power to detect the interaction from 82%
to about 26%. In this seed the interaction came out at +0.11 (p = 0.85), so effect modification was
effectively hidden. The parameters were revised **from those simulations, not from this seed's result**:
b3 = −24 (= −10 × b4, so the lines still meet at activity 10), b4 = +2.4, σ = 10, and planted points at
3–3.5σ. Simulated power for b4 with the planted points is now about 90%, the mean b4 estimate is about 1.9
(the planted points still pull it below the true 2.4), and the mean model R² is about 0.43. The seed was not changed.

The simulation is in [`R/00_design_check.R`](../R/00_design_check.R) (run `Rscript R/00_design_check.R`).
Its results table is [`output/tables/00_design_check.csv`](../output/tables/00_design_check.csv): v1 vs v2,
each with and without the planted rows, plus two alternatives that were considered.

Everything else satisfies the classical linear-model assumptions (linear mean, independent normal errors
with constant variance), apart from the small distortion that clipping causes.

## True parameters

{md_table(select(true_params, component, parameter, lm_term, value, description))}

## Codebook (`qol_data.csv`)

{md_table(codebook)}

When reading the data, set the reference level explicitly:

```r
qol_data <- readr::read_csv(\"data/raw/qol_data.csv\") |>
  dplyr::mutate(obesity = factor(obesity, levels = c(\"not obese\", \"obese\")))
```

These data are **simulated** for teaching purposes and describe no real people.
")
writeLines(readme, "data/README.md")

# -----------------------------------------------------------------------------
# 9. Console report
# -----------------------------------------------------------------------------
cat("\n==== Dataset 1 generated (seed ", SEED, ", n = ", n, ") ====\n", sep = "")
cat(glue("qol clipped at 0:   {n_clip_low}"), "\n")
cat(glue("qol clipped at 100: {n_clip_high}"), "\n")
cat(glue("Obese: {n_obese} ({round(100 * n_obese / n, 1)}%)  [target {ob_target_prev * 100}%]"), "\n")
cat(glue("Signal R^2 of the true model (before planting): {round(signal_r2, 3)}"), "\n")
cat(glue("Planted ids: {paste(planted_ids, collapse = ', ')}"), "\n")
cat("\nCorrelations (continuous variables):\n")
print(round(cor(select(dat, years_working, phys_activity, qol)), 2))
cat("\nsummary(qol_data):\n")
print(summary(dat))
cat("\nFiles written: data/raw/qol_data.csv, data/raw/true_parameters.csv,",
    "data/raw/planted_points.csv, data/README.md\n")
