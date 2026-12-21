# =============================================================================
# 04_models.R  —  Analyse part 2: Apply (Part C of the brief)
#
# Crude regressions, Model 1 (main effects), confounding check, Model 2
# (with phys_activity x obesity), model comparison, conditional effects, the
# pre-set final-model rule, and a comparison with the true parameters.
# Raw outputs only (CSV + model objects); polished tables come later.
#
# Run from the project root:   Rscript R/04_models.R
# Input : data/processed/qol_clean.rds, data/raw/true_parameters.csv
# Output: output/models.rds, output/tables/04_*.csv
#
# Pre-set rule (IMPLEMENTATION.md, recorded before this script was run):
#   keep the interaction only if its two-sided p < 0.05; otherwise Model 1.
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(purrr)
  library(broom)
})

if (!file.exists("R/04_models.R")) {
  stop("Run this script from the project root, e.g.  Rscript R/04_models.R")
}
dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)

qol <- readRDS("data/processed/qol_clean.rds")
truth <- read_csv("data/raw/true_parameters.csv", show_col_types = FALSE)
true_val <- function(term) truth$value[match(term, truth$lm_term)]
true_b <- setNames(truth$value[truth$component == "outcome" & !is.na(truth$lm_term)],
                   truth$lm_term[truth$component == "outcome" & !is.na(truth$lm_term)])
true_sigma <- truth$value[truth$parameter == "sigma"]
alpha <- 0.05

coef_table <- function(fit) {
  tidy(fit, conf.int = TRUE, conf.level = 1 - alpha) %>%
    select(term, estimate, std.error, t = statistic, p.value, conf.low, conf.high)
}
fit_stats <- function(fit, label) {
  g <- glance(fit)
  tibble(model = label, n = g$nobs, r2 = g$r.squared, adj_r2 = g$adj.r.squared,
         sigma = g$sigma, f = g$statistic, df_num = g$df, df_den = g$df.residual,
         f_p = g$p.value, aic = AIC(fit), bic = BIC(fit))
}

# Linear combination L'b of coefficients with SE, t-test and CI (t on the
# residual df). Used for conditional slopes and gaps in Model 2.
lincom <- function(fit, L, label) {
  b <- coef(fit); V <- vcov(fit)
  L <- L[names(b)]; L[is.na(L)] <- 0
  est <- sum(L * b); se <- sqrt(drop(t(L) %*% V %*% L))
  df <- df.residual(fit); tq <- qt(1 - alpha / 2, df)
  tibble(quantity = label, estimate = est, std.error = se, t = est / se,
         p.value = 2 * pt(-abs(est / se), df), conf.low = est - tq * se, conf.high = est + tq * se)
}

# =============================================================================
# 1. Crude (simple) regressions: qol on each covariate separately
# =============================================================================
covariates <- c("years_working", "phys_activity", "obesity")
crude_fits <- map(covariates, ~ lm(reformulate(.x, "qol"), data = qol)) %>% set_names(covariates)
crude <- imap_dfr(crude_fits, function(fit, v) {
  coef_table(fit) %>% filter(term != "(Intercept)") %>%
    mutate(covariate = v, r2 = summary(fit)$r.squared, .before = 1)
})
write_csv(crude, "output/tables/04_crude.csv")

# =============================================================================
# 2. Model 1: main effects
# =============================================================================
m1 <- lm(qol ~ years_working + phys_activity + obesity, data = qol)
m1_coefs <- coef_table(m1)
write_csv(m1_coefs, "output/tables/04_model1_coefs.csv")

# =============================================================================
# 3. Confounding: crude vs adjusted (Model 1)
# =============================================================================
# % change = 100 * (crude - adjusted) / adjusted (change-in-estimate, as in
# Hosmer & Lemeshow). A change of more than 10% is a common flag that the
# other covariates confound the crude association.
confounding <- crude %>% select(covariate, term, crude_b = estimate) %>%
  left_join(select(m1_coefs, term, adjusted_b = estimate), by = "term") %>%
  mutate(abs_change = crude_b - adjusted_b,
         pct_change = 100 * (crude_b - adjusted_b) / adjusted_b,
         over_10pct = abs(pct_change) > 10)
write_csv(confounding, "output/tables/04_confounding.csv")

# =============================================================================
# 4. Model 2: adds the phys_activity x obesity interaction
# =============================================================================
m2 <- lm(qol ~ years_working + phys_activity + obesity + phys_activity:obesity, data = qol)
m2_coefs <- coef_table(m2)
write_csv(m2_coefs, "output/tables/04_model2_coefs.csv")
int_row <- filter(m2_coefs, term == "phys_activity:obesityobese")

model_fit <- bind_rows(fit_stats(m1, "Model 1"), fit_stats(m2, "Model 2"))
write_csv(model_fit, "output/tables/04_model_fit.csv")

# Nested comparison (partial F-test). With one extra term, F = t^2.
cmp <- anova(m1, m2)
anova_tbl <- tibble(model = c("Model 1", "Model 2"), res_df = cmp$Res.Df, rss = cmp$RSS,
                    df = cmp$Df, sum_sq = cmp$`Sum of Sq`, f = cmp$F, p.value = cmp$`Pr(>F)`)
write_csv(anova_tbl, "output/tables/04_anova_m1_m2.csv")

# =============================================================================
# 5. Activity slope within each obesity group (Model 2)
# =============================================================================
# emmeans::emtrends() is used if installed. Otherwise the same slopes are
# computed exactly from the coefficient covariance matrix:
#   not obese: b2          obese: b2 + b4
slope_L <- list(
  "not obese" = c(phys_activity = 1),
  "obese" = c(phys_activity = 1, `phys_activity:obesityobese` = 1)
)
slopes <- imap_dfr(slope_L, ~ lincom(m2, .x, .y)) %>% rename(obesity = quantity)
slope_method <- "linear combination of Model 2 coefficients (vcov)"
if (requireNamespace("emmeans", quietly = TRUE)) {
  et <- summary(emmeans::emtrends(m2, ~ obesity, var = "phys_activity"), infer = TRUE)
  stopifnot(all.equal(unname(et$phys_activity.trend), slopes$estimate, tolerance = 1e-8))
  slopes <- tibble(obesity = as.character(et$obesity), estimate = et$phys_activity.trend,
                   std.error = et$SE, t = et$t.ratio, p.value = et$p.value,
                   conf.low = et$lower.CL, conf.high = et$upper.CL)
  slope_method <- "emmeans::emtrends()"
}
slopes <- mutate(slopes, method = slope_method)
write_csv(slopes, "output/tables/04_simple_slopes.csv")

# =============================================================================
# 6. Obesity gap (obese - not obese) at activity 2.5, 5 and 7.5 (Model 2)
# =============================================================================
#   gap(pa) = b3 + b4 * pa   (years working held at any fixed value)
gap_at <- c(2.5, 5, 7.5)
gaps <- map_dfr(gap_at, ~ lincom(m2, c(obesityobese = 1, `phys_activity:obesityobese` = .x),
                                 paste0("gap at phys_activity = ", .x))) %>%
  mutate(phys_activity = gap_at, .after = quantity)
write_csv(gaps, "output/tables/04_obesity_gaps.csv")

# =============================================================================
# 7. Pre-set rule: which model is final?
# =============================================================================
final_model <- if (int_row$p.value < alpha) "Model 2" else "Model 1"
decision <- tibble(
  rule = "keep phys_activity:obesity only if two-sided p < 0.05",
  interaction_b = int_row$estimate, interaction_p = int_row$p.value,
  partial_f = anova_tbl$f[2], partial_f_p = anova_tbl$p.value[2],
  final_model = final_model
)
write_csv(decision, "output/tables/04_final_model.csv")

# =============================================================================
# 8. Comparison with the true (data-generating) parameters
# =============================================================================
# Model 2 has the same form as the data-generating model, so every
# coefficient has a true value. Model 1 omits the interaction, so its activity
# and obesity coefficients average over groups and have no single true value.
# Only its years_working coefficient is compared with the truth (approximately).
sigma_ci <- function(fit) {
  df <- df.residual(fit); s2 <- sigma(fit)^2
  sqrt(df * s2 / qchisq(c(1 - alpha / 2, alpha / 2), df))
}
truth_cmp <- bind_rows(
  m2_coefs %>% transmute(model = "Model 2", quantity = term, true = true_b[term],
                         estimate, conf.low, conf.high),
  tibble(model = "Model 2", quantity = "sigma (residual SD)", true = true_sigma,
         estimate = sigma(m2), conf.low = sigma_ci(m2)[1], conf.high = sigma_ci(m2)[2]),
  slopes %>% transmute(model = "Model 2", quantity = paste0("activity slope: ", obesity),
                       true = true_b[["phys_activity"]] +
                         (obesity == "obese") * true_b[["phys_activity:obesityobese"]],
                       estimate, conf.low, conf.high),
  gaps %>% transmute(model = "Model 2", quantity, true = true_b[["obesityobese"]] +
                       true_b[["phys_activity:obesityobese"]] * phys_activity,
                     estimate, conf.low, conf.high),
  m1_coefs %>% transmute(model = "Model 1", quantity = term,
                         true = ifelse(term == "years_working", true_b[term], NA_real_),
                         estimate, conf.low, conf.high)
) %>%
  mutate(difference = estimate - true,
         ci_covers_true = ifelse(is.na(true), NA, conf.low <= true & true <= conf.high),
         note = case_when(
           model == "Model 1" & is.na(true) ~ "no single true value: Model 1 omits the interaction",
           model == "Model 1" ~ "approximate: Model 1 is misspecified",
           TRUE ~ ""))
write_csv(truth_cmp, "output/tables/04_truth_comparison.csv")

# =============================================================================
# 9. Save model objects
# =============================================================================
saveRDS(list(
  crude = crude_fits, m1 = m1, m2 = m2,
  final_model = final_model,
  rule = "keep phys_activity:obesity only if two-sided p < 0.05",
  data = "data/processed/qol_clean.rds", created = Sys.time()
), "output/models.rds")

# =============================================================================
# 10. Console report
# =============================================================================
op <- options(width = 170, digits = 4)
show <- function(title, df) { cat("\n====", title, "====\n"); print(as.data.frame(df), row.names = FALSE) }
show("1. Crude regressions", crude)
show("2. Model 1 coefficients", m1_coefs)
show("Model fit (Model 1 and Model 2)", model_fit)
show("3. Confounding: crude vs adjusted (Model 1)", confounding)
show("4. Model 2 coefficients", m2_coefs)
show("anova(m1, m2)", anova_tbl)
show(paste0("5. Activity slope by obesity group [", slope_method, "]"), slopes)
show("6. Obesity gap (obese - not obese), Model 2", gaps)
show("7. Pre-set rule", decision)
show("8. Estimates vs true values", select(truth_cmp, -note))
options(op)
cat("\nSaved output/models.rds and output/tables/04_*.csv\n")
