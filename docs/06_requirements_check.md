# Requirements check — brief vs report (Dataset 1)

Checked on 2026-12-21 against the brief (`00. CA STatistical Computation, Linear & Logisti.pdf`) and
the rendered `regression-analysis.html`. The section, table and figure numbers are those of the rendered
report.

**Status key**
- ✅ done
- ⚠ done, with a caveat
- ⬜ waiting for the user's go-ahead
- ✖ not done

**Rubric weights:** Data Generation (DG) 15%, Exploratory Data Analysis (EDA) 10%, Regression Analysis (RA)
25%, Model Checking (MC) 15%, Results Interpretation (RI) 15%, Code Quality & Documentation (CQ) 5%,
Quarto Document (QD) 12.5%, GitHub Repository (GH) 2.5%.

## Analysis requirements (Parts A–E)

| # | Brief requirement | Rubric | Where in the report | Status |
|---|---|---|---|---|
| A1 | 400 observations | DG | §2.1; Table 4 (N = 400); `data/README.md` | ✅ |
| A2 | `qol` continuous, 0–100 | DG | §2.1 (clipping: 0 values); codebook | ✅ |
| A3 | `years_working` 0–40; `phys_activity` 0–10; `obesity` binary | DG | §2.1; Table 1; §2.5 (range checks) | ✅ |
| A4 | Interaction phys_activity × obesity | DG | §2.1–2.2; Table 1 (b4 = 2.4) | ✅ |
| A5 | (Rubric) parameters justified, documentation, creative additions | DG | Table 1 (justification column); §2.3 design check (Table 2); §2.4 planted rows (Table 3); truth recovery (Table 12) | ✅ |
| A6 | Use of generative AI | DG | §2.1 note; README "Use of generative AI" | ✅ |
| B1 | Mean, SD, median, IQR (continuous) | EDA | Table 4 (mean (SD), median (Q1, Q3), IQR row) | ✅ |
| B2 | Frequencies and proportions (categorical) | EDA | Table 4 column headers, n (%); Figure 1 panel I | ✅ |
| B3 | Histograms | EDA | Figure 1 A–C | ✅ |
| B4 | Box plots by categorical variable | EDA | Figure 1 D–F | ✅ |
| B5 | Scatter plots between continuous variables | EDA | Figure 2 A–C (all three pairs); Figure 1 G–H | ✅ |
| B6 | Bar plots for categorical variables | EDA | Figure 1 I | ✅ |
| B7 | Correlation matrix | EDA | Table 5 | ✅ |
| B8 | (Rubric) interpretation of the visualisations | EDA | §3.1–3.3 text | ✅ |
| C1 | Model 1: QoL ~ years + activity + obesity | RA | §4.1 (formula printed from the saved model) | ✅ |
| C2 | Model 2: Model 1 + activity:obesity | RA | §4.1 | ✅ |
| C3 | (Rubric) model comparison | RA | Table 6 (partial F, R², adjusted R², AIC, BIC); §6.6 | ✅ |
| C4 | (Rubric) additional insights | RA | crude vs adjusted (§6.4); simple slopes and gaps (Table 11); pre-set rule (§4.2) | ✅ |
| D1 | Linearity | MC | Table 7; Figures 3–4 (A–C); EDA quadratic checks (§3.3) | ✅ |
| D2 | Normality of residuals | MC | Table 7; Figures 3–4 (E–F); Shapiro-Wilk | ✅ |
| D3 | Homoscedasticity | MC | Table 7; Figures 3–4 (A, D); Breusch-Pagan | ✅ |
| D4 | Independence | MC | Table 7 (design + Durbin-Watson) | ✅ |
| D5 | Cook's distance | MC | Table 8; Figures 5–6 panel A | ✅ |
| D6 | DFBETAS | MC | Table 8; Figures 5–6 panels C–E | ✅ |
| D7 | Leverage | MC | Table 8; Figures 5–6 panel B | ✅ |
| D8 | (Rubric) remedial measures suggested | MC | §6.9 (HC3, robust M-estimation, bootstrap, source checks); sensitivity refit (Table 9) | ✅ |
| E1 | Regression table: coefficients, SE, p, CI | RA / RI | Table 10 (b, SE, t, 95% CI, p for Models 1–2; crude block b, CI, p, R²) | ✅ |
| E2 | R², adjusted R², F-statistic | RA / RI | Table 10 (rows under each model); Table 6 | ✅ |
| E3 | Interaction plot: predicted QoL vs activity, lines for obese / not obese | RI | Figure 7 (95% CI ribbons, years at its mean) | ✅ |
| E4 | Interpret main effects and interaction terms | RI | §6.3, §6.5 | ✅ |
| E5 | Compare models with and without interaction | RI | §6.6 | ✅ |
| E6 | Practical significance | RI | §6.7 (5-point illustrative benchmark; half-SD rule) | ✅ |
| E7 | Address violations of assumptions | RI | §6.8 | ✅ |
| E8 | Influential points and their impact | RI | §6.9; Table 9 | ✅ |
| E9 | (Rubric) limitations and suggestions for improvement | RI | §6.12 | ✅ |

## Deliverables

| # | Brief requirement | Rubric | Where | Status |
|---|---|---|---|---|
| Q1 | YAML: title, author, date, output format | QD | `regression-analysis.qmd` header | ✅ |
| Q2 | Names of members | QD | author list; "Group members" table at the top | ✅ |
| Q3 | Section headers matching the assignment parts | QD | Introduction; Parts A–E; Conclusion; References | ✅ |
| Q4 | Code chunks with labels and options | QD | 21 of 21 chunks labelled; `echo`, `warning: false`, `message: false` set globally | ✅ |
| Q5 | Narrative text | QD | all sections | ✅ |
| Q6 | All tables and figures captioned | QD | 12 tables and 7 figures, numbered and cross-referenced | ✅ |
| Q7 | References | QD | 42 entries. Literature checked against DOI / WorldCat; software via `citation()` | ✅ |
| Q8 | Code runs (render) | QD / CQ | clean render in a fresh R session, no warnings or errors | ✅ |
| P1 | Publish to Posit Connect | QD | Posit Cloud: https://posit.cloud/spaces/854359/content/13558921 (Posit Cloud workspace, not Connect Cloud) | ⚠ published, but the link requires a Posit sign-in |
| P2 | Interactive elements work | QD | code folding, code tools, table of contents | ⚠ not checked on the published page (login required) |
| P3 | Appropriate visibility settings | QD | link redirects to the Posit login page when signed out | ⚠ not public |
| P4 | Link to the GitHub repository | QD | callout at the top of the report (`SareepSP/regression-analysis-assignment`) | ✅ (link live) |
| G1 | Public repo named `regression-analysis-assignment` | GH | https://github.com/SareepSP/regression-analysis-assignment (public; commit 7f005f4) | ✅ |
| G2 | All R scripts | GH / CQ | `R/00`–`R/08` | ✅ (ready to commit) |
| G3 | Raw data files | GH | `data/raw/*.csv` (kept by `.gitignore`) | ✅ (ready to commit) |
| G4 | Documentation of the data generation | GH / DG | `data/README.md`; README.md | ✅ (ready to commit) |
| G5 | (Rubric) professional README | GH | `README.md` (purpose, members, reproduction, file map) | ✅ (Posit link added; it requires a sign-in) |
| C1 | (Rubric) organised, commented code, consistent style | CQ | numbered scripts, header blocks, tidyverse style | ✅ |

## Flags

1. **Dataset 2 (logistic regression) is not done.** It is out of scope by decision (CLAUDE.md), but the
   brief asks for both datasets. The rubric's Regression, Model Checking and Interpretation components cover
   both parts.
2. **Repository name:** the user chose the required name `regression-analysis-assignment` (2026-12-21). The
   existing GitHub repo must be renamed on github.com before the push.
3. **Due date:** the brief shows *Sunday, 20 December 2026, 11:00 PM*.
4. **Publishing is incomplete** (P1–P3): the report is on Posit Cloud, but the link opens a login page for anyone who is not signed in. The GitHub push is done.
