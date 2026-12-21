# Introduction — draft (Reason)

*Draft text for the Introduction of the Quarto report (`report/linear_regression.qmd`).
Dataset 1: simulated quality of life (QoL) in Malaysian working adults, n = 400.*

---

## 1. Research question

Among working adults, is physical activity associated with quality of life after accounting for years
of working and obesity status, and does obesity modify the effect of physical activity on quality of life?

## 2. Objectives

### General objective
To determine the factors associated with quality of life among working adults, and to examine whether
obesity modifies the association between physical activity and quality of life.

### Specific objectives
1. To determine the crude (unadjusted) association between each of years working, physical activity
   score and obesity status and QoL score.
2. To determine the adjusted association between each of these factors and QoL score, controlling for
   the other two (Model 1: main effects).
3. To determine whether obesity modifies the association between physical activity and QoL score,
   using a physical activity × obesity interaction term (Model 2).
4. To compare the main-effects model (Model 1) with the interaction model (Model 2) and identify the
   model that best explains QoL. Comparison uses a partial F-test, adjusted R² and AIC.

## 3. Hypotheses

All tests are two-sided at α = 0.05. β denotes the population regression coefficient for the named term.

### 3.1 Crude associations (simple linear regression, one covariate at a time)

| Covariate | H0 | H1 |
|---|---|---|
| years_working | There is no association between years working and QoL (β = 0). | There is an association between years working and QoL (β ≠ 0). |
| phys_activity | There is no association between physical activity score and QoL (β = 0). | There is an association between physical activity score and QoL (β ≠ 0). |
| obesity | Mean QoL does not differ between obese and non-obese adults (β = 0). | Mean QoL differs between obese and non-obese adults (β ≠ 0). |

### 3.2 Adjusted associations (Model 1: `qol ~ years_working + phys_activity + obesity`)

| Covariate | H0 | H1 |
|---|---|---|
| years_working | Controlling for physical activity and obesity, years working is not associated with QoL (β = 0). | Controlling for physical activity and obesity, years working is associated with QoL (β ≠ 0). |
| phys_activity | Controlling for years working and obesity, physical activity is not associated with QoL (β = 0). | Controlling for years working and obesity, physical activity is associated with QoL (β ≠ 0). |
| obesity | Controlling for years working and physical activity, mean QoL does not differ by obesity status (β = 0). | Controlling for years working and physical activity, mean QoL differs by obesity status (β ≠ 0). |

### 3.3 Interaction (Model 2: Model 1 + `phys_activity:obesity`)

- **H0:** Obesity does not modify the association between physical activity and QoL; the physical
  activity slope is the same in obese and non-obese adults (β<sub>PA×obese</sub> = 0).
- **H1:** Obesity modifies the association between physical activity and QoL; the physical activity
  slope differs between obese and non-obese adults (β<sub>PA×obese</sub> ≠ 0).

The interaction has a single degree of freedom, so this test is equivalent to the partial F-test
comparing Model 2 with Model 1 (F = t²). That partial F-test answers specific objective 4.

*Interpretation note:* in Model 2 the "main effects" of physical activity and obesity are conditional.
The physical activity coefficient is the slope in non-obese adults, and the obesity coefficient is the
obese – non-obese difference at a physical activity score of 0.

### 3.4 Overall model (global F-test), for each of Model 1 and Model 2

- **H0:** None of the predictors in the model is associated with QoL; all slope coefficients are zero
  (β<sub>1</sub> = β<sub>2</sub> = … = β<sub>k</sub> = 0), so R² = 0 in the population.
- **H1:** At least one slope coefficient is non-zero (the model explains some variation in QoL).

## 4. Study variables

| Variable | Role | Type | Unit / levels | Reference category |
|---|---|---|---|---|
| `qol` | Outcome | Continuous | Score 0–100 (higher = better QoL) | — |
| `phys_activity` | Main exposure | Continuous | Score 0–10 (higher = more active) | — |
| `obesity` | Covariate and effect modifier | Binary (factor) | "not obese", "obese" | "not obese" |
| `years_working` | Covariate (potential confounder) | Continuous | Years, 0–40 | — |

*Notes:* obesity enters both as a main effect (covariate) and as the modifier of the physical
activity–QoL association. Years working is treated as a potential confounder because it may relate
both to physical activity (less activity with longer careers) and to QoL (cumulative occupational strain).

## 5. Expected direction of effects

| Effect | Expected direction | Public-health rationale |
|---|---|---|
| years_working → QoL | Negative (−) | Longer working life brings cumulative occupational strain, ageing and chronic conditions that erode health-related QoL. |
| phys_activity → QoL | Positive (+) | Regular activity improves physical function, mood, sleep and chronic-disease control, all of which raise QoL. |
| obesity → QoL | Negative (−): obese < not obese | Obesity brings comorbidities, musculoskeletal pain, reduced mobility and weight stigma, which lower QoL. |
| phys_activity × obesity | Positive (+): steeper activity slope in obese adults | Obese adults start from a lower baseline and have more functional capacity to regain, so each unit of activity yields a larger QoL gain ("fitness offsets fatness"). |

---

*References:* added and verified in `references.bib` (Bize 2007; Kolotkin 2017; Barry 2014). No source
was verified for working years and HRQoL (kept as a hypothesis) or for a Malaysian obesity prevalence
figure (the 25% target is described as illustrative).
