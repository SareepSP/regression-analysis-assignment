# CLAUDE.md — PracticalMLR (GDT500 regression assignment, Dataset 1)

## What this project is
Coursework for GDT500 Multivariable Analysis: the **linear regression part (Dataset 1) only**
of the "Statistical Analysis Assignment" (brief: `00. CA STatistical Computation, Linear & Logisti.pdf`).
Dataset 2 (logistic regression / depression) is **out of scope**. Do not build it unless asked.

Simulated outcome `qol` (0–100) explained by `years_working` (0–40), `phys_activity` (0–10),
`obesity` ("not obese" = reference, "obese"), plus a `phys_activity:obesity` interaction.
Models to fit (Part C):
- Model 1: `qol ~ years_working + phys_activity + obesity`
- Model 2: `qol ~ years_working + phys_activity + obesity + phys_activity:obesity`

The step-by-step plan and status live in **IMPLEMENTATION.md**. Update its status when a step is done.

## How to work here
- **Ask clarifying questions before starting a new step.** The user wants the task fully understood
  before anything is executed. Then do the step and stop for review.
- Run every script from the project root: `Rscript R/<script>.R`. Paths in code are relative to the root.
- R 4.6.2 with tidyverse is installed. Write tidyverse-style code (dplyr, readr, ggplot2).
  Check that a package is installed before depending on it.
- Number scripts in run order: `R/01_generate_data.R`, `R/02_read.R`, `R/03_explore.R`, `R/04_models.R`, …
  Later scripts read `data/processed/qol_clean.rds` (factor levels already set), not the raw CSV.
- Comment generously. The marking rubric rewards justified parameter choices and documentation.

## Data rules
- `data/raw/` is produced only by `R/01_generate_data.R` (seed `20261221`). Never edit those files by hand.
  If the data must change, change the script and re-run it.
- When reading `qol_data.csv`, set `obesity` as a factor with levels `c("not obese", "obese")`
  so "not obese" is the reference.
- `data/raw/true_parameters.csv` holds the true coefficients. Use it to compare estimates with the truth.
- `data/raw/planted_points.csv` lists 4 deliberately unusual rows. The analysis should find them through
  diagnostics (Cook's D, DFBETAS, leverage), not by reading this file. Use the file only afterwards, to check.
- Derived/processed data go in `data/processed/`. Figures go in `output/figures/`, tables in `output/tables/`.

## Deliverables (from the brief)
- Quarto document (`.qmd`) with a YAML header (title, author, date, format), member names, sections that
  match Parts A–E, labelled chunks, captions on all tables and figures, and references. Published to Posit Connect.
- Public GitHub repository named `regression-analysis-assignment` with the R scripts, raw data and
  data-generation documentation. Do not create, commit or push without the user's go-ahead.

## Don't touch
- The lecture PDFs (`01.`–`03.`) and the brief PDF are reference material. Do not modify, move or rename them.
