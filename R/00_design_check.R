# =============================================================================
# 00_design_check.R  —  Design check (power simulation) for Dataset 1
#
# Why this script exists
#   The first version of the generator (v1) planted unusual points about 5
#   residual SDs from their true means. In the seeded dataset they hid the
#   phys_activity x obesity interaction (b4 = +0.11, p = 0.85). This script
#   shows that this was a DESIGN problem, not bad luck: it simulates many
#   datasets under each candidate design and records how often Model 2
#   detects the interaction. The v2 parameters used in R/01_generate_data.R
#   were chosen from these results, not from the result of the seeded dataset.
#
# It is not needed to reproduce the data. It documents why the data-generating
# values are what they are.
#
# Run from the project root:   Rscript R/00_design_check.R   (about 1 minute)
# Output: output/tables/00_design_check.csv
#
# The generator below mirrors R/01_generate_data.R (same distributions,
# rounding, obesity calibration and clipping). If one changes, change both.
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(purrr)
})

if (!file.exists("R/00_design_check.R")) {
  stop("Run this script from the project root, e.g.  Rscript R/00_design_check.R")
}
dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)

set.seed(2026)   # seed for the simulation study (separate from the data seed)
n_reps <- 600    # datasets per design; Monte Carlo SE of a power near 0.9 is ~0.012
n <- 400

# Covariate settings of the 4 planted rows (P1-P4), identical in every design.
planted_x <- tibble(
  label = c("P1", "P2", "P3", "P4"),
  years_working = c(38.5, 0.5, 2.0, 15.0),
  phys_activity = c(9.8, 0.2, 0.4, 5.0),
  obese01 = c(1, 0, 1, 0)
)

# -----------------------------------------------------------------------------
# simulate_once(): one dataset under a design, then fit Model 2.
#   design$planted = "none"  : no planted rows
#                    "fixed" : planted QoL = design$planted_qol (v1 approach)
#                    "k"     : planted QoL = true mean + k * sigma (v2 approach)
# -----------------------------------------------------------------------------
simulate_once <- function(design) {
  b0 <- 62; b1 <- -0.25; b2 <- 1.8
  b3 <- design$b3; b4 <- design$b4; sigma <- design$sigma
  true_mean <- function(yw, pa, ob) b0 + b1 * yw + b2 * pa + b3 * ob + b4 * pa * ob

  # Covariates, as in 01_generate_data.R
  yw <- round(40 * rbeta(n, 1.6, 2.4), 1)
  mu_pa <- plogis(0.20 - 0.015 * yw)
  pa <- round(10 * rbeta(n, mu_pa * 5, (1 - mu_pa) * 5), 1)
  lp <- -0.25 * (pa - 5) + 0.03 * (yw - 15)
  a <- uniroot(function(a) mean(plogis(a + lp)) - 0.25, c(-5, 5))$root
  ob <- rbinom(n, 1, plogis(a + lp))

  # Outcome, clipped to 0-100 and rounded
  qol <- round(pmin(pmax(true_mean(yw, pa, ob) + rnorm(n, 0, sigma), 0), 100), 1)
  d <- data.frame(years_working = yw, phys_activity = pa, obese01 = ob, qol = qol)

  # Planted rows overwrite 4 random rows (n stays 400)
  if (design$planted != "none") {
    p_qol <- if (design$planted == "fixed") {
      design$planted_qol[[1]]
    } else {
      true_mean(planted_x$years_working, planted_x$phys_activity, planted_x$obese01) +
        design$planted_k[[1]] * sigma
    }
    idx <- sample(n, 4)
    d[idx, ] <- data.frame(planted_x[, c("years_working", "phys_activity", "obese01")],
                           qol = round(p_qol, 1))
  }

  fit <- lm(qol ~ years_working + phys_activity * obese01, data = d)
  cf <- summary(fit)$coefficients["phys_activity:obese01", ]
  ci <- confint(fit)["phys_activity:obese01", ]
  c(b4_hat = cf[["Estimate"]], p = cf[["Pr(>|t|)"]],
    covers = ci[1] <= b4 && b4 <= ci[2], r2 = summary(fit)$r.squared)
}

# -----------------------------------------------------------------------------
# Designs compared
# -----------------------------------------------------------------------------
# v1        : the original generator (b3 -16, b4 1.6, sigma 9, planted QoL
#             fixed at 22, 97, 88, 18, i.e. about 5 SD from the true mean).
# alt_2.0   : smaller interaction considered (b4 2.0, b3 -20, sigma 9).
# alt_s9    : chosen b4 with sigma 9 (clearer, but R^2 above the target band).
# v2        : the final generator (b3 -24, b4 2.4, sigma 10).
# Every design with planted rows is also run without them, to isolate their
# effect. In all k-designs: P1 -3, P2 +3.5, P3 +3, P4 -5 residual SDs.
k_v2 <- list(c(-3, 3.5, 3, -5))
designs <- tribble(
  ~design,   ~b3, ~b4, ~sigma, ~planted, ~planted_qol,             ~planted_k,
  "v1",      -16, 1.6,  9,     "fixed",  list(c(22, 97, 88, 18)),  list(NULL),
  "v1",      -16, 1.6,  9,     "none",   list(NULL),               list(NULL),
  "alt_2.0", -20, 2.0,  9,     "k",      list(NULL),               k_v2,
  "alt_s9",  -24, 2.4,  9,     "k",      list(NULL),               k_v2,
  "v2",      -24, 2.4, 10,     "k",      list(NULL),               k_v2,
  "v2",      -24, 2.4, 10,     "none",   list(NULL),               list(NULL)
) %>% mutate(planted_qol = map(planted_qol, 1), planted_k = map(planted_k, 1))

results <- designs %>%
  mutate(sims = pmap(list(b3, b4, sigma, planted, planted_qol, planted_k),
                     function(b3, b4, sigma, planted, planted_qol, planted_k) {
    d <- list(b3 = b3, b4 = b4, sigma = sigma, planted = planted,
              planted_qol = list(planted_qol), planted_k = list(planted_k))
    t(replicate(n_reps, simulate_once(d)))
  })) %>%
  mutate(
    mean_b4_hat = map_dbl(sims, ~ mean(.x[, "b4_hat"])),
    power_b4 = map_dbl(sims, ~ mean(.x[, "p"] < 0.05)),
    ci_coverage_b4 = map_dbl(sims, ~ mean(.x[, "covers"])),
    mean_r2 = map_dbl(sims, ~ mean(.x[, "r2"]))
  ) %>%
  select(design, b3, b4, sigma, planted, mean_b4_hat, power_b4, ci_coverage_b4, mean_r2) %>%
  mutate(n_reps = n_reps, across(c(mean_b4_hat, power_b4, ci_coverage_b4, mean_r2), ~ round(.x, 3)))

write_csv(results, "output/tables/00_design_check.csv")
cat("\n==== Design check: Model 2 interaction, ", n_reps, " simulated datasets per design ====\n", sep = "")
print(as.data.frame(results), row.names = FALSE)
cat("\nSaved output/tables/00_design_check.csv\n")
