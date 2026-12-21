# Interpretation — draft (Part E narrative)

*Draft for the report. Every number comes from `output/tables/` or `docs/04_results.md`. The source is
given in square brackets: a table or figure label (e.g. [tbl-regression]) or a saved CSV
(e.g. [04_model_fit]). Numbers that were not available before were computed in `R/07_interpretation.R`.
They are cited as [07: key], where key is the `key` column of `output/tables/07_interpretation_numbers.csv`.
References are not yet cited; the list at the end is marked "to verify".*

---

## 1. Summary of the analysis

This analysis examined whether physical activity is associated with quality of life (QoL) among working
adults after accounting for years of working and obesity status, and whether obesity modifies that
association. The outcome was the QoL score (0–100). The predictors were years working (0–40), the
physical activity score (0–10) and obesity status (not obese = reference). The data were a simulated
cross-sectional sample of 400 participants, 92 (23.0%) of whom were obese [tbl-descriptive].

Two multiple linear regression models were fitted:
- **Model 1:** main effects only.
- **Model 2:** adds a physical activity × obesity interaction.

Under the pre-set rule, the interaction was retained only if its two-sided p-value was below α = 0.05. The
interaction gave p = 0.062, so **Model 1 is the final model**. Model 1 explained 43.9% of the variance in
QoL (R² = 0.439, adjusted R² = 0.435; F(3, 396) = 103.4, p < 0.001) [tbl-regression].

## 2. Main effects (Model 1)

- **Physical activity:** For every 1-point higher physical activity score, QoL was higher by 2.45 points
  (95% CI 1.90 to 2.99), p < 0.001, holding years working and obesity constant [tbl-regression]. On a more
  practical scale, a 2-point higher activity score corresponded to 4.89 points higher QoL
  (95% CI 3.80 to 5.99) [07: m1_activity_per2].
- **Years working:** For every additional year of working, QoL was lower by 0.16 points
  (b = −0.16; 95% CI −0.29 to −0.04), p = 0.008, holding physical activity and obesity constant
  [tbl-regression]. Per 10 years of working, QoL was lower by 1.65 points (b = −1.65; 95% CI −2.86 to
  −0.44) [07: m1_years_per10].
- **Obesity:** Obese participants had a QoL score 16.27 points lower than not obese participants
  (b = −16.27; 95% CI −18.98 to −13.55), p < 0.001, holding years working and physical activity constant
  [tbl-regression].

All three associations were in the expected direction (docs/01_reason.md, section 5).

## 3. Crude versus adjusted estimates

All three estimates moved towards zero after mutual adjustment [tbl-regression; 04_confounding]:

| Covariate | Crude b | Adjusted b | Change, relative to the adjusted b |
|---|---|---|---|
| Years working | −0.35 | −0.16 | 109.5% |
| Physical activity | 3.34 | 2.45 | 36.4% |
| Obesity | −19.75 | −16.27 | 21.4% |

Each change exceeds the conventional 10% change-in-estimate criterion, so each covariate confounds the
crude association of the others to some degree. The pattern follows from how the covariates are related:
- **Obese participants differed on both other covariates.** They had worked longer (mean 19.0 vs 15.6
  years; p = 0.001) and were less active (mean activity score 3.9 vs 5.1; p < 0.001) [tbl-descriptive].
- **Years working and activity were weakly correlated** (r = −0.12, p = 0.013) [tbl-correlation].
- **Years working:** its crude association therefore partly reflected the higher proportion of obese and
  less active people among those with longer service. More than half of it disappeared after adjustment.
- **Activity and obesity:** the crude advantage of activity and the crude disadvantage of obesity each
  partly carried the effect of the other.

The change-in-estimate criterion cannot tell confounding from mediation. If obesity lies on the causal
pathway from physical activity to QoL, adjusting for obesity removes part of the total effect of activity.
The adjusted coefficient for activity is then better read as its association with QoL at a given obesity
status. It should not be read as the whole effect of activity.

## 4. Interaction (Model 2)

- **The interaction term:** b = 1.20 (95% CI −0.06 to 2.47), p = 0.062 [tbl-regression]. The partial
  F-test comparing Model 2 with Model 1 gave the same result, F(1, 395) = 3.51, p = 0.062
  [tbl-modelcompare].
- **Activity slopes by group:** the slope was 2.15 points per activity point (95% CI 1.52 to 2.78) in not
  obese participants and 3.35 (95% CI 2.26 to 4.45) in obese participants [tbl-stratified]. Per 2 activity
  points, that is 4.30 versus 6.70 points of QoL [07: m2_slope_notobese_per2, m2_slope_obese_per2].
- **The obesity gap narrowed as activity rose:** −18.3 points (95% CI −21.7 to −14.8) at an activity score
  of 2.5, −15.3 (−18.2 to −12.4) at 5 and −12.3 (−17.3 to −7.3) at 7.5 [tbl-stratified]. That is a
  narrowing of 6.0 points between activity 2.5 and 7.5 [07: gap_change_2.5_to_7.5].

The direction agrees with the hypothesis that physical activity is more strongly associated with QoL in
obese participants (fig-interaction). However, the interaction **did not reach significance under the
pre-set rule** (p = 0.062 ≥ 0.05). It is therefore reported as **borderline evidence of effect
modification**, not as an established finding. The 95% CI for the interaction runs from a negligible
negative value to a value larger than the estimate itself. The data are thus compatible with anything from
no effect modification to strong effect modification.

Two points limit how far this can be read:
- **The Model 2 obesity coefficient is not interpreted on its own.** In Model 2 it (−21.29) is the obesity
  gap at an activity score of 0. That lies at the edge of the observed data, so the gaps at 2.5, 5 and 7.5
  are reported instead.
- **The gap at 7.5 rests on very few obese participants.** Only 5 obese participants had an activity score
  of 7.5 or more [07: n_obese_ge7.5], which explains its wide CI.

## 5. Model comparison

| | R² | Adjusted R² | AIC | BIC |
|---|---|---|---|---|
| Model 1 | 0.439 | 0.435 | 3072.6 | 3092.5 |
| Model 2 | 0.444 | 0.439 | 3071.1 | 3095.0 |

[tbl-modelcompare]

- **Fit gain:** adding the interaction raised R² from 0.439 to 0.444 and adjusted R² from 0.435 to 0.439.
- **Partial F-test:** F(1, 395) = 3.51, p = 0.062.
- **Information criteria disagree:** AIC was slightly lower for Model 2 (by 1.5), while BIC, which
  penalises extra parameters more heavily, was lower for Model 1 (by 2.5).

The gain in explained variance is therefore small, and the criteria do not agree on a direction. Model 1
is the final model for two reasons:
- it is the model selected by the rule recorded before the formal fits (interaction p ≥ 0.05);
- it is the more parsimonious model.

Model 2 is still reported, because effect modification was a specific objective and its estimates inform
the sensitivity analysis (section 8).

## 6. Practical significance

Statistical significance indicates that an association is unlikely to be zero given the data. It does not
indicate that the association is large enough to matter. Two benchmarks are used for a meaningful
difference on the 0–100 QoL scale:
- **Fixed MID:** a minimal important difference (MID) of 5 points, a common convention for 0–100 QoL scales
  (reference to verify) [07: mid_fixed].
- **Half-SD rule:** half the sample SD of QoL, 0.5 × 14.88 = 7.44 points [07: sd_qol, mid_halfsd].

Against these benchmarks:
- **Obesity:** a gap of 16.27 points (95% CI −18.98 to −13.55) is more than twice either benchmark across
  the whole CI. It is clearly practically important.
- **Physical activity:** a 2-point higher score corresponded to 4.89 points of QoL (95% CI 3.80 to 5.99)
  [07: m1_activity_per2]. That is close to the 5-point MID and below the half-SD benchmark, so an activity
  difference of about 2–3 points is needed to reach a meaningful QoL difference.
- **Years working:** a 10-year difference corresponded to 1.65 points (95% CI −2.86 to −0.44)
  [07: m1_years_per10]. Even the CI limit is below both benchmarks. The association is statistically
  significant but small in practical terms.
- **Interaction:** the narrowing of the obesity gap between activity 2.5 and 7.5 (6.0 points
  [07: gap_change_2.5_to_7.5]) lies between the two benchmarks. That would be practically relevant if
  confirmed.

Neither form of significance implies causation. The data are cross-sectional (simulated), so these
estimates are associations conditional on the other covariates. They are not effects of changing activity,
obesity or years of work.

## 7. Assumptions

Verdicts are as given in [tbl-assumptions]:
- **Linearity — met.** The residual smoothers stayed close to zero, and the quadratic terms in the
  exploratory analysis were not significant (p = 0.067, 0.642, 0.308). A straight line is an adequate
  description of each continuous predictor.
- **Independence — met.** Each record is a separate participant with no clustering. The Durbin-Watson
  statistic was 2.03 (Model 1), although row order carries no meaning here. The standard errors are not
  biased by within-cluster correlation.
- **Normality of residuals — minor violation.** The Shapiro-Wilk test gave p = 0.025 (Model 1) and 0.023
  (Model 2), and 3 studentised residuals lay beyond ±3 (ids 80, 88, 377). The Q-Q plot stayed close to the
  line apart from the tails (fig-diagnostics-m1).
  - With n = 400, the sampling distribution of the coefficients is close to normal by the central limit
    theorem, so the confidence intervals and p-values are little affected.
  - The Shapiro-Wilk test is very sensitive at this sample size and flags departures of no practical
    importance.
- **Equal variance — met.** Breusch-Pagan p = 0.747 (Model 1) and 0.790 (Model 2). The usual standard
  errors are appropriate.
- **No multicollinearity — met.** VIF was 1.03 to 1.08 (Model 1), and the GVIF was 1.03 with physical
  activity centred (Model 2). The standard errors are not inflated by correlated predictors.
- **No unduly influential points — violated.** Removing four observations changed which coefficients
  were significant (section 8). This is the main threat to inference in this analysis.

## 8. Influential points

The influence cut-offs (Cook's distance > 4/n = 0.010, |DFBETAS| > 2/√n = 0.10, leverage > 2p/n) are
**screening tools, not rejection rules**. Because they shrink as n grows, many points are flagged in a
sample of 400 even when nothing is wrong. DFBETAS is also assessed for every coefficient, which multiplies
the chances of a flag.

As expected, 67 (Model 1) and 82 (Model 2) points breached at least one cut-off, but only 6 and 10
breached all three [tbl-influence]. The largest Cook's distances in Model 2 belonged to the four planted
rows: ids 74 (0.140), 331 (0.082) and 80 (0.078). The largest unplanted value was id 88 (0.053)
[tbl-influence]. All of these are far below 1, the conventional level for a single dominant point.

The pre-set sensitivity analysis refitted both models without the four planted rows (ids 74, 80, 331,
377; 396 observations) [tbl-sensitivity]:
- **Years working (Model 1) lost significance.** The coefficient moved from −0.165 (p = 0.008) to −0.114
  (95% CI −0.23 to 0.00; p = 0.056), a 31.0% shift towards zero.
- **The interaction (Model 2) gained significance.** It moved from 1.20 (p = 0.062) to 1.77
  (95% CI 0.52 to 3.03; p = 0.006), a 47.4% increase.
- **Physical activity (Model 1)** rose from 2.45 to 2.73 (11.7%).
- **Obesity (Model 1)** was essentially unchanged (0.4%).

Four observations, 1% of the sample, were therefore enough to reverse the significance verdict for
years working (in both models; Model 2: p = 0.006 → 0.056) and for the interaction. This fragility has three implications:
- **Neither verdict should be presented as firm.** Both p-values lie close to 0.05 with or without the
  four rows, and a dichotomous verdict exaggerates the difference between p = 0.056 and p = 0.008.
- **Lead with estimates and CIs.** The point estimates and confidence intervals, which change more
  gradually, are a better basis for interpretation than the significance labels.
- **The main conclusions are robust.** Activity and obesity remained strongly associated with QoL in every
  fit.

Influence alone does not justify deleting data. Here the four rows are documented as planted, which
justifies the sensitivity analysis. In real data, an observation would be removed only for a substantive
reason, such as a recording error. Removing every flagged point, reported only as a caution, moved the
interaction in the opposite direction (b = 0.87, p = 0.398) [tbl-sensitivity]. This illustrates how
unprincipled deletion can push results either way.

Remedies that could be applied (not run here):
- **Robust standard errors:** heteroscedasticity-consistent (HC3) standard errors with
  `sandwich::vcovHC`, to check that the inference does not depend on a few observations.
- **Robust regression:** M- or MM-estimation, e.g. `MASS::rlm` with Huber or bisquare weights, which
  down-weights observations with large residuals instead of deleting them.
- **Bootstrap confidence intervals** for the coefficients.
- **Checking source records** for the flagged participants and reporting both the full and the reduced
  analyses.

## 9. Recovery of the true parameters

Because the data were simulated, the estimates can be compared with the values used to generate them
[tbl-truth]:
- **Model 2 coefficients:** all five 95% CIs covered the true values. Overall, 9 of 12 quantities were
  covered.
  - Physical activity: 2.15 versus a true 1.80.
  - Years working: −0.17 versus −0.25.
  - Obesity: −21.29 versus −24.00.
  - Intercept: 59.34 versus 62.00.
- **Interaction:** the estimate, 1.20, was half its true value of 2.40, and its CI (−0.06 to 2.47) only
  just covered it. The activity slope in obese participants (3.35 versus a true 4.20) was correspondingly
  too low.
- **Residual SD:** 11.15 (95% CI 10.42 to 11.98), above the true 10.00 and not covered.
- **Obesity gaps at activity 5 and 7.5:** −15.27 and −12.26, against true values of −12.00 and −6.00; neither
  was covered.

These misses are consistent with the planted rows:
- **Two planted rows pull the interaction downwards.** Id 74 is an obese participant with high activity
  (9.8) and low QoL (39.5); id 331 is an obese participant with low activity (0.4) and high QoL (69.2)
  [tbl-influence]. Both pull the obese activity slope, and so the interaction, downwards.
- **Without the four rows, the estimates moved towards the truth.**
  - The interaction rose to 1.77 [tbl-sensitivity].
  - The residual SD fell to 10.52 (95% CI 9.83 to 11.32), which covers 10 [07: red_sigma].
  - The gap at activity 7.5 became −10.24 (95% CI −15.18 to −5.31), which covers −6 [07: red_gap_7.5].
  - The gap at activity 5, −14.68 (95% CI −17.48 to −11.89), still did not cover −12 [07: red_gap_5].
- **The design simulation shows the same bias across many datasets.** In 600 datasets with planted points,
  the mean interaction estimate was 1.91 against the true 2.40, and its CI covered the truth in 89%
  rather than 95% of datasets [00_design_check]. The planted points therefore bias the interaction towards
  zero, not just in this sample.
- **Model 1 cannot be fully checked against the truth.** It omits the interaction, so only years working
  has a true value; its estimate (−0.16; 95% CI −0.29 to −0.04) covered the true −0.25 [tbl-truth].

## 10. Prediction equation (final model)

From Model 1 [04_model1_coefs]:

> Predicted QoL = 57.76 − 0.165 × years working + 2.446 × physical activity score − 16.27 × obese

where obese = 1 for obese participants and 0 otherwise.

**Worked example:** a participant with 15 years of working and a physical activity score of 5.
- **Not obese:** 57.76 − 0.1648 × 15 + 2.4462 × 5 = 67.52 points. `predict()` gave a predicted mean QoL of
  67.5 (95% CI 66.3 to 68.8) [07: pred_notobese_ci].
- **Obese:** with the same covariate values, the prediction is 51.3 (95% CI 48.8 to 53.7)
  [07: pred_obese_ci].
- **The difference, −16.3 points, equals the obesity coefficient** [07: pred_diff]. Model 1 has no
  interaction, so the gap is the same at every activity level.

These intervals describe the **mean** QoL of such participants. The 95% prediction intervals for a
**single** new participant are much wider: 45.5 to 89.5 (not obese) and 29.1 to 73.4 (obese)
[07: pred_notobese_pi, pred_obese_pi]. That reflects the residual SD of about 11 points, which is larger
than either MID benchmark. The model describes group averages well but predicts an individual's QoL only
roughly.

## 11. Limitations and suggestions for improvement

**Limitations**
- **Simulated, cross-sectional data.** The data came from one simulated cross-sectional sample. The
  results describe associations, not causal effects, and the direction of influence (for example, whether
  low QoL reduces activity) cannot be established. The data were generated from a linear model, so the
  model form is correct by construction, which is rarely true for real data.
- **Planted influential points.** Four deliberately unusual observations were included. They decided the
  significance of years working and of the interaction (section 8). The magnitude of their influence is a
  feature of this dataset and should not be generalised.
- **Sparse data at the activity extremes.** Only 18 obese participants had an activity score below 2, and
  5 had a score of 7.5 or more [07: n_obese_lt2, n_obese_ge7.5]. The obesity gap at high activity, and
  hence the interaction, is estimated imprecisely.
- **A single seed.** One realisation of the simulation was analysed. The design simulation estimated
  about 90% power for the interaction with planted points (0.895) [00_design_check], so roughly one dataset
  in ten would miss it at α = 0.05, as happened here.
- **Analytic choices.**
  - Obesity was a binary variable, which discards information compared with a continuous measure such as
    BMI.
  - Several hypotheses were tested at α = 0.05 without adjustment for multiple testing.
  - The pre-set model-selection rule was recorded before the formal fits, but after informal checks made
    while designing the data (IMPLEMENTATION.md, "Pre-set analysis decisions"). The rule is the
    conventional α = 0.05 and was not tuned to that result.

**Suggestions for improvement**
- **Increase precision where data are sparse:** a larger sample, or deliberate sampling of obese
  participants with high physical activity, would sharpen the interaction estimate.
- **Use continuous measures:** BMI or waist circumference in place of a binary obesity variable.
- **Strengthen the design:** longitudinal data would address temporal order, and an explicit causal
  diagram would clarify whether obesity is a confounder or a mediator.
- **Pre-specify robust analyses:** robust regression or HC3 standard errors alongside the main analysis.
- **Centre physical activity** (e.g. at its mean) so that the Model 2 obesity coefficient refers to a
  typical activity level.
- **Repeat the analysis over many seeds** (a full simulation study) to describe the bias and CI coverage
  of each estimator, rather than relying on one sample.

## 12. Conclusion

In this simulated sample of 400 working adults, the final model (Model 1) shows the following:
- higher physical activity was associated with higher QoL (2.45 points per activity point);
- obesity was associated with substantially lower QoL (−16.27 points), a difference well above any
  plausible minimal important difference;
- longer working life was associated with slightly lower QoL (−1.65 points per 10 years), a difference of
  little practical importance.

There was borderline evidence that the association of activity with QoL is stronger in obese participants
(interaction p = 0.062), but this did not meet the pre-set criterion. Both this result and the years-working
association were sensitive to four influential observations. They should therefore be treated as
tentative, whereas the associations for physical activity and obesity were robust across all analyses.

---

## References needed (to verify — not yet checked or cited)

- Cook RD (1977). Detection of influential observation in linear regression. *Technometrics*. — Cook's distance.
- Belsley DA, Kuh E, Welsch RE (1980). *Regression Diagnostics*. Wiley. — DFBETAS and the 2/√n cut-off; leverage.
- Hoaglin DC, Welsch RE (1978). The hat matrix in regression and ANOVA. *American Statistician*. — 2p/n leverage cut-off.
- Fox J, Weisberg S (2019). *An R Companion to Applied Regression*, 3rd ed. Sage. — `car` diagnostics, VIF/GVIF.
- Kutner MH, Nachtsheim CJ, Neter J, Li W (2005). *Applied Linear Statistical Models*, 5th ed. — VIF > 10 rule; regression assumptions.
- Shapiro SS, Wilk MB (1965); Breusch TS, Pagan AR (1979); Durbin J, Watson GS (1950). — the assumption tests.
- Lumley T, Diehr P, Emerson S, Chen L (2002). The importance of the normality assumption in large public health data sets. *Annual Review of Public Health*. — robustness to non-normality at large n.
- Greenland S (1989). Modeling and variable selection in epidemiologic analysis. *American Journal of Public Health*; and Mickey RM, Greenland S (1989). — 10% change-in-estimate criterion.
- Schisterman EF, Cole SR, Platt RW (2009). Overadjustment bias and unnecessary adjustment in epidemiologic studies. *Epidemiology*. — confounding versus mediation.
- Norman GR, Sloan JA, Wyrwich KW (2003). Interpretation of changes in health-related quality of life: the remarkable universality of half a standard deviation. *Medical Care*. — half-SD rule.
- Osoba D, Rodrigues G, Myles J, Zee B, Pater J (1998). Interpreting the significance of changes in health-related quality-of-life scores. *Journal of Clinical Oncology*. — 5–10 point MID on 0–100 scales.
- Wasserstein RL, Lazar NA (2016). The ASA statement on p-values: context, process, and purpose. *American Statistician*. — statistical vs practical significance.
- Long JS, Ervin LH (2000). Using heteroscedasticity consistent standard errors in the linear regression model. *American Statistician*. — HC3.
- Zeileis A (2004). Econometric computing with HC and HAC covariance matrix estimators. *Journal of Statistical Software*. — `sandwich`.
- Venables WN, Ripley BD (2002). *Modern Applied Statistics with S*, 4th ed. Springer. — `MASS::rlm`.
- Huber PJ (1981). *Robust Statistics*. Wiley. — M-estimation.
- Lenth RV. *emmeans: Estimated Marginal Means* (R package). — simple slopes.
- Green SB (1991). How many subjects does it take to do a regression analysis? *Multivariate Behavioral Research*. — 50 + 8k rule.
- Harrell FE (2015). *Regression Modeling Strategies*, 2nd ed. Springer. — events/observations per parameter.
- Morris TP, White IR, Crowther MJ (2019). Using simulation studies to evaluate statistical methods. *Statistics in Medicine*. — single seed vs simulation study.
- R Core Team (2026). *R: A language and environment for statistical computing*; Wickham H et al. (2019) tidyverse, *JOSS*; Sjoberg DD et al. (2021) gtsummary, *R Journal*. — software.
