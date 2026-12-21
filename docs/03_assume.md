# Assume — assumptions of multiple linear regression and how we will check them

*Draft for the Methods / Part D section of the report. Writing only: no tests have been run yet.
The checks will be run in `R/05_diagnostics.R` on both models, with the main focus on Model 2 (interaction).*

Models:
- Model 1: `qol ~ years_working + phys_activity + obesity` (p = 4 parameters incl. intercept)
- Model 2: `qol ~ years_working + phys_activity + obesity + phys_activity:obesity` (p = 5)

n = 400, so the influence cut-offs below are: 4/n = **0.010**; 2/√n = **0.100**;
2p/n = **0.020** (Model 1) and **0.025** (Model 2).

## General approach
1. **Plots first.** Residual plots show the *kind* and *size* of a problem. Formal tests only show
   whether it is statistically detectable. With n = 400, tests can flag departures too small to matter.
2. **Tests second**, as supporting evidence (Shapiro–Wilk, Breusch–Pagan).
3. **Flag, don't delete.** A violation or an influential point leads to investigation and a
   sensitivity analysis (e.g. refit without the points, robust SEs). It never leads to silent removal.

All tests use α = 0.05.

---

## The four core assumptions (LINE)

### 1. Linearity
**Meaning.** The mean of QoL is a linear function of the predictors as specified. Each continuous
predictor has a straight-line relation with QoL, holding the others fixed (within each obesity group
in Model 2).

**How we check.**
- Residuals vs fitted values, with a LOESS smoother.
- Component + residual (partial residual) plots for `years_working` and `phys_activity` (`car::crPlots`).
- Residuals vs each continuous predictor.

**Decision rule.** Linearity holds if the residuals scatter randomly around 0 with a roughly flat smoother
and no systematic U- or arch-shaped pattern. A clear curve means the assumption is violated. The remedy
is to add a polynomial or spline term, or to transform the predictor.

*From EDA:* the LOESS smoothers sit close to the straight lines and the quadratic terms are not
significant (p = 0.067, 0.64, 0.31), so no curvature is expected.

### 2. Independence
**Meaning.** The residuals of different participants are uncorrelated: each row is a different, independently
sampled person, with no clustering (e.g. same workplace or household) and no repeated measures.

**How we check.**
- Mainly **by design**: one record per participant, simple random sample, no grouping variable.
- Supplementary: Durbin–Watson test (`car::durbinWatsonTest`). Row order here is arbitrary (by id),
  so this is a formality, not a real test of independence.

**Decision rule.** Independence is accepted on design grounds. Durbin–Watson statistic ≈ 2 (roughly
1.5–2.5, p ≥ 0.05) gives no evidence of serial correlation. If the design had clustering, the remedy
would be a multilevel model or cluster-robust SEs.

### 3. Normality of residuals
**Meaning.** The errors are normally distributed. This matters most for small-sample inference. With
n = 400 the central limit theorem makes the t- and F-tests robust to moderate non-normality.

**How we check.**
- Normal Q–Q plot of standardised residuals (plot first).
- Histogram of residuals with a normal curve overlaid.
- Shapiro–Wilk test on the residuals.

**Decision rule.** Normality is acceptable if the Q–Q points lie close to the line, with no more than
a few points straying at the tails. Shapiro–Wilk p ≥ 0.05 supports normality. If p < 0.05 but the
Q–Q plot shows only small tail departures, we judge the departure unimportant at n = 400 and say so.
Heavy tails or skew driven by a few points lead to the influence analysis. A systematic skew would
lead us to consider a transformation or bootstrap CIs.

### 4. Equal variance (homoscedasticity)
**Meaning.** The residual spread is the same across fitted values and predictors.

**How we check.**
- Residuals vs fitted, and scale-location plot (√|standardised residuals| vs fitted), looking for a
  funnel shape.
- Residual spread by obesity group (box plot of residuals).
- Breusch–Pagan test (`lmtest::bptest`).

**Decision rule.** Equal variance is acceptable if the band of residuals has constant width (flat
scale-location smoother) and Breusch–Pagan p ≥ 0.05. If p < 0.05 or a funnel is visible, we report
heteroscedasticity-consistent (HC3) standard errors alongside the usual ones (`sandwich`/`lmtest`)
and check whether conclusions change.

---

## Additional conditions

### 5. No (severe) multicollinearity
**Meaning.** The predictors are not so strongly correlated that their separate effects cannot be estimated.

**How we check.** Variance inflation factors (`car::vif`) for each model. For Model 2, the interaction
term is built from `phys_activity` and `obesity`, so high VIFs for those three terms are expected
(*structural* collinearity). We will also compute VIFs with `phys_activity` mean-centred, which removes
the structural part without changing the interaction estimate or the model fit.

**Decision rule.** VIF > 10 means serious multicollinearity; 5–10 is a caution. For Model 2 we
judge collinearity on the centred version (or on Model 1). Structural VIFs from the uncentred
interaction are explained, not treated as a violation.

*From EDA:* the predictor correlation is weak (r = −0.12 between years working and physical activity),
so no problematic collinearity is expected in Model 1.

### 6. No unduly influential observations
**Meaning.** No single participant drives the estimates. Outliers (large residuals) and high-leverage
points (unusual predictor values) are not harmful in themselves, but the combination of the two is.

**How we check.**

| Measure | What it detects | Cut-off (flag if) |
|---|---|---|
| Cook's distance | overall influence on all fitted values | D > 4/n = 0.010 |
| DFBETAS (per coefficient) | influence on each coefficient | \|DFBETAS\| > 2/√n = 0.100 |
| Leverage (hat value) | unusual combination of predictor values | h > 2p/n = 0.020 (M1), 0.025 (M2) |
| Studentised residual (supporting) | outlying QoL given the predictors | \|r\| > 3 |

Plots: Cook's distance index plot, residuals vs leverage with Cook's contours, `car::influencePlot`,
and DFBETAS index plots, with the cut-offs drawn in.

**Decision rule.** Each point above a cut-off is *flagged and examined*: are its values plausible, which
coefficient does it move, and in which direction? Points flagged on several measures, especially
DFBETAS for the interaction term, get a **sensitivity analysis**: refit the model without them and compare
coefficients, CIs, p-values and the interaction conclusion. A point is not deleted just because it
crosses a cut-off. With n = 400, 4/n flags about 5% of points by chance.

*From EDA, points to watch:* id 377 (QoL 17.2, |z| > 3) and id 88 (QoL 90.4, an outlier within the
obese group). Only 4 obese participants have activity ≥ 8 and 7 have activity ≤ 1. Points at those ends
(e.g. ids 74 and 331, visible in the scatter plot far from the obese trend line) have high leverage
within the obese group even though they are not univariate outliers. The obese-group slope, and
therefore the interaction, may be sensitive to them. Points like these are found by leverage, Cook's D
and DFBETAS, not by box plots.
