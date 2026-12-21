# =============================================================================
# 07_interpretation.R  —  Interpretation: the few NEW numbers the narrative needs
#
# docs/05_interpretation.md uses numbers that already exist in output/tables/ or
# docs/04_results.md. Anything it needs beyond those is computed HERE, so each
# new number has one traceable source:
#   output/tables/07_interpretation_numbers.csv   (column `key` is cited in the text)
#
# New numbers (and why they are needed):
#   1. Rescaled Model 1 effects (per 10 years working, per 2 activity points) and
#      Model 2 activity slopes per 2 points: a more practical scale than "per 1 unit".
#      A linear coefficient and its CI scale exactly: b*c, (lo*c, hi*c).
#   2. Practical-significance benchmarks for QoL (0-100):
#      - a fixed minimal important difference (MID) of 5 points (convention, to verify);
#      - the distribution-based half-SD rule: 0.5 * SD(QoL) in this sample.
#   3. Worked example with predict() on the final model (Model 1): 15 years working,
#      activity 5, obese vs not obese; 95% confidence interval (mean QoL) and 95%
#      prediction interval (one new person). Checked against a hand calculation.
#   4. Data support at the activity extremes, by obesity group (limitation).
#
# Run from the project root:  Rscript R/07_interpretation.R
# Reads: output/models.rds (fitted models), data/processed/qol_clean.rds,
#        output/tables/04_simple_slopes.csv
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(purrr)
  library(tibble)
})

models <- readRDS("output/models.rds")
m1  <- models$m1
qol <- readRDS(models$data)          # models$data stores the path: data/processed/qol_clean.rds
stopifnot(models$final_model == "Model 1", nrow(qol) == 400, nobs(m1) == 400)

slopes <- read_csv("output/tables/04_simple_slopes.csv", show_col_types = FALSE)

# Helper: one output row
row_out <- function(key, section, quantity, estimate, conf.low = NA_real_, conf.high = NA_real_,
                    how) {
  tibble(key, section, quantity, estimate, conf.low, conf.high, how)
}

# ---- 1. Rescaled effects -----------------------------------------------------
# Wald CIs from confint() scale exactly with the constant, so b*c with (lo*c, hi*c)
# is the same as refitting with the predictor divided by c.
ci1 <- confint(m1)
b1  <- coef(m1)
rescaled <- bind_rows(
  row_out("m1_years_per10", "2 Main effects", "Model 1: years working, per 10 years",
          10 * b1[["years_working"]], 10 * ci1["years_working", 1], 10 * ci1["years_working", 2],
          "10 x Model 1 coefficient and its 95% CI"),
  row_out("m1_activity_per2", "2 Main effects", "Model 1: physical activity, per 2 points",
          2 * b1[["phys_activity"]], 2 * ci1["phys_activity", 1], 2 * ci1["phys_activity", 2],
          "2 x Model 1 coefficient and its 95% CI"),
  row_out("m2_slope_notobese_per2", "4 Interaction", "Model 2: activity slope in not obese, per 2 points",
          2 * slopes$estimate[slopes$obesity == "not obese"],
          2 * slopes$conf.low[slopes$obesity == "not obese"],
          2 * slopes$conf.high[slopes$obesity == "not obese"],
          "2 x emtrends slope (04_simple_slopes.csv)"),
  row_out("m2_slope_obese_per2", "4 Interaction", "Model 2: activity slope in obese, per 2 points",
          2 * slopes$estimate[slopes$obesity == "obese"],
          2 * slopes$conf.low[slopes$obesity == "obese"],
          2 * slopes$conf.high[slopes$obesity == "obese"],
          "2 x emtrends slope (04_simple_slopes.csv)")
)

# ---- 2. Practical-significance benchmarks -------------------------------------
sd_qol <- sd(qol$qol)
benchmarks <- bind_rows(
  row_out("mid_fixed", "6 Practical significance", "MID, fixed convention (QoL points)", 5,
          how = "Assumed convention for a 0-100 QoL scale (reference to verify)"),
  row_out("sd_qol", "6 Practical significance", "SD of QoL in the sample", sd_qol,
          how = "sd(qol) over all 400 participants"),
  row_out("mid_halfsd", "6 Practical significance", "MID, half-SD rule (QoL points)", 0.5 * sd_qol,
          how = "0.5 x sd(qol) (distribution-based rule; reference to verify)")
)

# ---- 3. Worked example: predict() on Model 1 -----------------------------------
newd <- tibble(years_working = 15, phys_activity = 5,
               obesity = factor(c("not obese", "obese"), levels = levels(qol$obesity)))
pc <- predict(m1, newdata = newd, interval = "confidence", level = 0.95)
pp <- predict(m1, newdata = newd, interval = "prediction", level = 0.95)

# Hand check: b0 + b1*15 + b2*5 + b3*obese must equal predict()
hand <- b1[["(Intercept)"]] + b1[["years_working"]] * 15 + b1[["phys_activity"]] * 5 +
  b1[["obesityobese"]] * c(0, 1)
stopifnot(isTRUE(all.equal(unname(pc[, "fit"]), hand)))

example <- bind_rows(
  row_out("pred_notobese_ci", "10 Prediction", "Model 1: predicted mean QoL, 15 y, activity 5, not obese (95% CI)",
          pc[1, "fit"], pc[1, "lwr"], pc[1, "upr"], "predict(m1, interval = 'confidence')"),
  row_out("pred_obese_ci", "10 Prediction", "Model 1: predicted mean QoL, 15 y, activity 5, obese (95% CI)",
          pc[2, "fit"], pc[2, "lwr"], pc[2, "upr"], "predict(m1, interval = 'confidence')"),
  row_out("pred_notobese_pi", "10 Prediction", "Model 1: one new person, 15 y, activity 5, not obese (95% PI)",
          pp[1, "fit"], pp[1, "lwr"], pp[1, "upr"], "predict(m1, interval = 'prediction')"),
  row_out("pred_obese_pi", "10 Prediction", "Model 1: one new person, 15 y, activity 5, obese (95% PI)",
          pp[2, "fit"], pp[2, "lwr"], pp[2, "upr"], "predict(m1, interval = 'prediction')"),
  row_out("pred_diff", "10 Prediction", "Model 1: obese minus not obese at the same covariates",
          pc[2, "fit"] - pc[1, "fit"], ci1["obesityobese", 1], ci1["obesityobese", 2],
          "difference of the two predictions = obesity coefficient (no interaction in Model 1)")
)

# ---- 4. Data support at the activity extremes ------------------------------------
# How many participants sit where the interaction contrasts are estimated?
support <- qol %>%
  mutate(band = cut(phys_activity, breaks = c(-Inf, 2, 7.5, Inf), right = FALSE,
                    labels = c("activity < 2", "activity 2 to < 7.5", "activity >= 7.5"))) %>%
  count(obesity, band, .drop = FALSE) %>%
  mutate(key = paste0("n_", ifelse(obesity == "obese", "obese", "notobese"), "_",
                      c("lt2", "2to7.5", "ge7.5")[as.integer(band)]))
support_rows <- support %>%
  transmute(key, section = "11 Limitations",
            quantity = paste0("n ", obesity, ", ", band), estimate = n,
            conf.low = NA_real_, conf.high = NA_real_,
            how = "count of participants, cut(phys_activity, c(-Inf, 2, 7.5, Inf), right = FALSE)")

# ---- 5. Interaction on the practical scale; truth recovery without planted rows ----
# 5a. Change in the obesity gap between activity 2.5 and 7.5 (from the saved gaps).
#     Equals 5 x interaction coefficient (gap(a) = b_obese + b_int * a).
gaps <- read_csv("output/tables/04_obesity_gaps.csv", show_col_types = FALSE)
gap_change <- gaps$estimate[gaps$phys_activity == 7.5] - gaps$estimate[gaps$phys_activity == 2.5]
stopifnot(isTRUE(all.equal(gap_change, 5 * coef(models$m2)[["phys_activity:obesityobese"]])))

# 5b. Model 2 refitted without the 4 planted rows (05_diagnostics.R object):
#     residual SD and the obesity gaps at activity 5 and 7.5, with 95% CIs from the
#     linear combination b_obese + a * b_int and its variance from vcov().
sens   <- readRDS("output/models_sensitivity.rds")
m2_red <- sens$reduced_no_planted[["Model 2"]]
stopifnot(nobs(m2_red) == 396)
sig_red    <- sigma(m2_red)
sig_red_ci <- sig_red * sqrt(df.residual(m2_red) / qchisq(c(0.975, 0.025), df.residual(m2_red)))
gap_red <- map_dfr(c(5, 7.5), function(a) {
  L  <- setNames(rep(0, length(coef(m2_red))), names(coef(m2_red)))
  L[c("obesityobese", "phys_activity:obesityobese")] <- c(1, a)
  est <- sum(L * coef(m2_red)); se <- sqrt(drop(t(L) %*% vcov(m2_red) %*% L))
  tq  <- qt(0.975, df.residual(m2_red))
  row_out(paste0("red_gap_", a), "9 Truth recovery",
          paste0("Model 2 without planted rows: obesity gap at activity ", a, " (95% CI)"),
          est, est - tq * se, est + tq * se,
          "b_obese + a x b_int from the refit without ids 74, 80, 331, 377; SE from vcov()")
})

truth_extra <- bind_rows(
  row_out("gap_change_2.5_to_7.5", "4 Interaction",
          "Model 2: change in obesity gap from activity 2.5 to 7.5 (QoL points)", gap_change,
          how = "gap(7.5) - gap(2.5) from 04_obesity_gaps.csv (= 5 x interaction b)"),
  row_out("red_sigma", "9 Truth recovery", "Model 2 without planted rows: residual SD (95% CI)",
          sig_red, sig_red_ci[1], sig_red_ci[2],
          "sigma() of the refit without ids 74, 80, 331, 377; chi-square CI, same method as 04_models.R"),
  gap_red
)

# ---- Save --------------------------------------------------------------------------
out <- bind_rows(rescaled, benchmarks, example, support_rows, truth_extra)
write_csv(out, "output/tables/07_interpretation_numbers.csv")

options(width = 160)
print(out %>% mutate(across(c(estimate, conf.low, conf.high), ~ round(.x, 3))) %>% select(-how),
      n = Inf)
cat("\nWrote output/tables/07_interpretation_numbers.csv\n")
