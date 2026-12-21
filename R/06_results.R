# =============================================================================
# 06_results.R  —  Result: reader-facing tables and figures (Part E)
#
# Turns the saved model objects and raw outputs from 03-05 into labelled,
# captioned tables (gtsummary / gt) and figures (ggplot2), and writes the
# factual results text in docs/04_results.md. No new modelling is done here:
# every number comes from output/models.rds, output/models_sensitivity.rds or
# the raw CSVs that 04/05 saved. The guard in section 0 stops the script if
# those objects no longer give the numbers reported at the end of Step 4.
#
# Run from the project root:   Rscript R/06_results.R
# Output: output/tables/tbl-*.html + .rds, output/figures/fig-*.png (300 dpi),
#         output/tables/06_registry.csv (label, caption, files),
#         docs/04_results.md
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(purrr)
  library(ggplot2)
  library(patchwork)
  library(gtsummary)
  library(gt)
  library(glue)
  # ggrepel is called with ggrepel:: (repelled labels in the influence plots)
})

if (!file.exists("R/06_results.R")) {
  stop("Run this script from the project root, e.g.  Rscript R/06_results.R")
}
dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)
dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)

qol <- readRDS("data/processed/qol_clean.rds")
mods <- readRDS("output/models.rds")
sens <- readRDS("output/models_sensitivity.rds")
m1 <- mods$m1; m2 <- mods$m2
n <- nrow(qol)
alpha <- 0.05

# =============================================================================
# 0. Guard: the saved objects must reproduce the numbers reported in Step 4
# =============================================================================
cf <- function(f, t) unname(coef(f)[t])
pv <- function(f, t) summary(f)$coefficients[t, 4]
guard <- tribble(
  ~quantity, ~value, ~reported, ~digits,
  "Model 1 b activity", cf(m1, "phys_activity"), 2.45, 2,
  "Model 1 b obese", cf(m1, "obesityobese"), -16.27, 2,
  "Model 1 R2", summary(m1)$r.squared, 0.439, 3,
  "Model 2 b interaction", cf(m2, "phys_activity:obesityobese"), 1.20, 2,
  "Model 2 p interaction", pv(m2, "phys_activity:obesityobese"), 0.062, 3,
  "Model 2 R2", summary(m2)$r.squared, 0.444, 3,
  "anova F", anova(m1, m2)$F[2], 3.51, 2,
  "Reduced Model 2 b interaction", cf(sens$reduced_no_planted[["Model 2"]], "phys_activity:obesityobese"), 1.77, 2,
  "Reduced Model 2 p interaction", pv(sens$reduced_no_planted[["Model 2"]], "phys_activity:obesityobese"), 0.006, 3,
  "Caution Model 2 n used", nobs(sens$all_flagged_removed[["Model 2"]]), 318, 0
) %>% mutate(match = round(value, digits) == reported)
if (!all(guard$match)) {
  print(as.data.frame(guard))
  stop("Saved model objects do not reproduce the Step 4 numbers. Stopping.")
}
stopifnot(mods$final_model == "Model 1")

# =============================================================================
# Shared helpers, labels and styling
# =============================================================================
var_labels <- list(qol ~ "QoL score (0-100)", years_working ~ "Years working",
                   phys_activity ~ "Physical activity score (0-10)", obesity ~ "Obesity")
term_lab <- c("(Intercept)" = "Intercept", years_working = "Years working",
              phys_activity = "Physical activity score", obesityobese = "Obese (vs not obese)",
              "phys_activity:obesityobese" = "Physical activity \u00d7 obese")
term_abbr <- c("(Intercept)" = "Int", years_working = "Yrs", phys_activity = "PA",
               obesityobese = "Ob", "phys_activity:obesityobese" = "PA\u00d7Ob")

fmt_p <- function(p) ifelse(is.na(p), NA_character_,
                            ifelse(p < 0.001, "<0.001", formatC(p, format = "f", digits = 3)))
f <- function(x, d = 2) formatC(x, format = "f", digits = d)
ptxt <- function(p) ifelse(p < 0.001, "p < 0.001", paste0("p = ", fmt_p(p)))
ci <- function(lo, hi, d = 2) paste0(f(lo, d), " to ", f(hi, d))

registry <- list()
register <- function(label, type, caption, files) {
  registry[[label]] <<- tibble(label = label, type = type, caption = caption,
                               files = paste(files, collapse = "; "))
}
save_table <- function(obj, label, caption) {
  g <- if (inherits(obj, "gtsummary")) as_gt(obj) else obj
  html <- file.path("output/tables", paste0(label, ".html"))
  rds <- file.path("output/tables", paste0(label, ".rds"))
  gtsave(g, html)
  saveRDS(obj, rds)
  register(label, "table", caption, c(html, rds))
}
save_figure <- function(p, label, caption, w, h) {
  png <- file.path("output/figures", paste0(label, ".png"))
  ggsave(png, p, width = w, height = h, dpi = 300, bg = "white")
  register(label, "figure", caption, png)
}
gt_base <- function(df, caption, notes = character()) {
  g <- gt(df) %>% tab_caption(caption) %>%
    tab_options(table.font.size = px(13), source_notes.font.size = px(11),
                column_labels.font.weight = "bold") %>%
    sub_missing(missing_text = "")
  for (nt in notes) g <- tab_source_note(g, nt)
  g
}

grp_cols <- c("not obese" = "#257de0", "obese" = "#f47230")
ink <- "#191919"; ink2 <- "#666666"; flag_col <- "#ec4647"
theme_set(
  theme_minimal(base_size = 11) +
    theme(text = element_text(colour = ink), axis.text = element_text(colour = ink2),
          axis.title = element_text(colour = ink2),
          panel.grid.major = element_line(colour = "#e7e7e7", linewidth = 0.3),
          panel.grid.minor = element_blank(), legend.position = "top",
          plot.tag = element_text(face = "bold"),
          plot.title = element_text(face = "bold", size = 11))
)

# Raw outputs from 03-05
cor_raw <- read_csv("output/tables/03_correlations.csv", show_col_types = FALSE)
anova_raw <- read_csv("output/tables/04_anova_m1_m2.csv", show_col_types = FALSE)
fit_raw <- read_csv("output/tables/04_model_fit.csv", show_col_types = FALSE)
slopes_raw <- read_csv("output/tables/04_simple_slopes.csv", show_col_types = FALSE)
gaps_raw <- read_csv("output/tables/04_obesity_gaps.csv", show_col_types = FALSE)
truth_raw <- read_csv("output/tables/04_truth_comparison.csv", show_col_types = FALSE)
tests_raw <- read_csv("output/tables/05_assumption_tests.csv", show_col_types = FALSE)
vif_raw <- read_csv("output/tables/05_vif.csv", show_col_types = FALSE)
counts_raw <- read_csv("output/tables/05_influence_counts.csv", show_col_types = FALSE)
flag_raw <- read_csv("output/tables/05_influence_flagged.csv", show_col_types = FALSE)
sens_raw <- read_csv("output/tables/05_sensitivity_planted_removed.csv", show_col_types = FALSE)
caution_raw <- read_csv("output/tables/05_caution_all_flagged_removed.csv", show_col_types = FALSE)
curv_raw <- read_csv("output/tables/03_curvature_checks.csv", show_col_types = FALSE)
planted <- read_csv("data/raw/planted_points.csv", show_col_types = FALSE)

# =============================================================================
# TABLES
# =============================================================================

# ---- 1. tbl-descriptive -----------------------------------------------------
cap_desc <- paste(
  "Characteristics of the 400 participants, overall and by obesity status.",
  "Continuous variables are shown as mean (SD), median (Q1, Q3) and interquartile range (IQR = Q3 - Q1);",
  "group sizes as n (%) in the column headers.",
  "p-values compare the obese and not obese groups (Welch two-sample t-test).")
# The brief asks for the IQR itself, so it gets its own row. gtsummary accepts any
# function named in the statistic string; iqr() is defined here for that purpose.
iqr <- function(x) IQR(x, na.rm = TRUE)
tbl_desc <- qol %>% select(obesity, qol, years_working, phys_activity) %>%
  tbl_summary(by = obesity, type = all_continuous() ~ "continuous2",
              statistic = all_continuous() ~ c("{mean} ({sd})", "{median} ({p25}, {p75})", "{iqr}"),
              digits = all_continuous() ~ 1, label = var_labels[1:3]) %>%
  add_overall(last = FALSE) %>%
  add_p(test = all_continuous() ~ "t.test", pvalue_fun = label_style_pvalue(digits = 3)) %>%
  # Rename the custom statistic's row last (add_overall() re-runs the summary)
  modify_table_body(~ .x %>% mutate(label = ifelse(label == "iqr", "IQR", label))) %>%
  modify_header(all_stat_cols() ~ "**{level}**<br>N = {n} ({style_percent(p)}%)",
                label ~ "**Characteristic**") %>%
  modify_spanning_header(c(stat_1, stat_2) ~ "**Obesity status**") %>%
  bold_labels() %>%
  modify_caption(cap_desc) %>%
  modify_source_note("Q1, Q3 = first and third quartiles; IQR = Q3 - Q1. Reference group: not obese.")
save_table(tbl_desc, "tbl-descriptive", cap_desc)

# ---- 2. tbl-correlation -----------------------------------------------------
cap_cor <- paste(
  "Pearson correlation matrix of the continuous variables (n = 400): r (p-value).",
  "Pearson was chosen because all variables are roughly symmetric (|skewness| < 1) and no pair shows curvature;",
  "Spearman coefficients (in the source notes) lead to the same strength grading.")
cvars <- c(qol = "QoL score", years_working = "Years working", phys_activity = "Physical activity score")
cor_cell <- function(a, b) {
  if (a == b) return("1")
  r <- cor_raw %>% filter((var1 == a & var2 == b) | (var1 == b & var2 == a))
  if (match(a, names(cvars)) < match(b, names(cvars))) return(NA_character_)  # lower triangle only
  sprintf("%s (%s)", f(r$pearson_r), fmt_p(r$pearson_p))
}
cor_tbl <- tibble(Variable = unname(cvars)) %>%
  bind_cols(map_dfc(names(cvars), function(b) {
    tibble(!!cvars[[b]] := map_chr(names(cvars), ~ cor_cell(.x, b)))
  }))
sp_note <- paste0("Spearman rho: ", paste(sprintf("%s-%s %s", cvars[cor_raw$var1], cvars[cor_raw$var2],
                                                  f(cor_raw$spearman_rho)), collapse = "; "), ".")
tbl_cor <- gt_base(cor_tbl, cap_cor, c(
  "Strength: weak |r| < 0.3; moderate 0.3 to < 0.5; strong >= 0.5.", sp_note)) %>%
  cols_align("center", columns = -Variable)
save_table(tbl_cor, "tbl-correlation", cap_cor)

# ---- 3. tbl-assumptions -----------------------------------------------------
cap_assump <- paste(
  "Assumptions of multiple linear regression for Model 1 (final model) and Model 2:",
  "how each was checked, the pre-set decision rule (docs/03_assume.md), the result and the verdict.")
tv <- function(m, pat) tests_raw %>% filter(model == m, grepl(pat, test))
sw <- map(c("Model 1", "Model 2"), ~ tv(.x, "Shapiro")); bp <- map(c("Model 1", "Model 2"), ~ tv(.x, "Breusch"))
dw <- map(c("Model 1", "Model 2"), ~ tv(.x, "Durbin"))
tails <- map(c("Model 1", "Model 2"), ~ flag_raw %>% filter(model == .x, breach_rstudent) %>% pull(id) %>% sort())
vif_m1 <- vif_raw %>% filter(model == "Model 1")
vif_m2 <- vif_raw %>% filter(model != "Model 1")
cnt <- split(counts_raw, counts_raw$model)
flips <- sens_raw %>% filter(term != "(Intercept)") %>%
  mutate(flip = (p_full < alpha) != (p_reduced < alpha)) %>% filter(flip)
flip_txt <- function(m) {
  x <- filter(flips, model == m)
  if (nrow(x) == 0) "no term changes significance" else
    paste0(paste(sprintf("%s p %s \u2192 %s", term_lab[x$term], fmt_p(x$p_full), fmt_p(x$p_reduced)),
                 collapse = "; "))
}
planted_all3 <- flag_raw %>% filter(planted, n_main_criteria == 3) %>% distinct(model, id)
verdict_norm <- function(i) if (sw[[i]]$p.value >= alpha) "Met" else
  if (length(tails[[i]]) <= 5) "Minor violation" else "Violated"
verdict_var <- function(i) if (bp[[i]]$p.value >= alpha) "Met" else "Violated"
verdict_infl <- function(m) if (nrow(filter(flips, model == m)) > 0) "Violated" else
  if (cnt[[m]]$all_three_main > 0) "Minor violation" else "Met"

assump <- tribble(
  ~Assumption, ~`How checked`, ~`Decision rule`, ~`Result: Model 1`, ~`Result: Model 2`, ~`Verdict: Model 1`, ~`Verdict: Model 2`,
  "Linearity",
  "Residuals vs fitted and vs each continuous predictor, with LOESS smoother; quadratic terms in EDA",
  "Residuals scatter randomly around 0 with a roughly flat smoother; no U or arch shape",
  sprintf("Smoother close to 0 across fitted values (visual); EDA quadratic p = %s", paste(f(curv_raw$quadratic_p, 3), collapse = ", ")),
  "Same pattern as Model 1 (visual)",
  "Met", "Met",
  "Independence",
  "Study design; Durbin-Watson as supporting check (row order arbitrary)",
  "One record per independent participant, no clustering; DW about 2 (1.5-2.5)",
  sprintf("Design: independent participants; DW = %s (p = %s)", f(dw[[1]]$statistic), fmt_p(dw[[1]]$p.value)),
  sprintf("DW = %s (p = %s)", f(dw[[2]]$statistic), fmt_p(dw[[2]]$p.value)),
  "Met", "Met",
  "Normality of residuals",
  "Histogram, box plot and Q-Q plot of residuals; Shapiro-Wilk",
  "Q-Q close to line; Shapiro-Wilk p >= 0.05. If p < 0.05 with only small tail departures: minor at n = 400",
  sprintf("W = %s, p = %s; %d points with |studentised residual| > 3 (ids %s)", f(sw[[1]]$statistic, 4),
          fmt_p(sw[[1]]$p.value), length(tails[[1]]), paste(tails[[1]], collapse = ", ")),
  sprintf("W = %s, p = %s; %d points with |studentised residual| > 3 (ids %s)", f(sw[[2]]$statistic, 4),
          fmt_p(sw[[2]]$p.value), length(tails[[2]]), paste(tails[[2]], collapse = ", ")),
  verdict_norm(1), verdict_norm(2),
  "Equal variance",
  "Residuals vs fitted, scale-location plot, residuals by obesity; Breusch-Pagan",
  "Constant residual spread; Breusch-Pagan p >= 0.05",
  sprintf("BP = %s on %d df, p = %s", f(bp[[1]]$statistic), bp[[1]]$df, fmt_p(bp[[1]]$p.value)),
  sprintf("BP = %s on %d df, p = %s", f(bp[[2]]$statistic), bp[[2]]$df, fmt_p(bp[[2]]$p.value)),
  verdict_var(1), verdict_var(2),
  "No multicollinearity",
  "Variance inflation factor (Model 2: GVIF with physical activity centred)",
  "VIF > 10 = serious; 5-10 = caution",
  sprintf("VIF %s to %s", f(min(vif_m1$vif)), f(max(vif_m1$vif))),
  sprintf("GVIF %s to %s (centred)", f(min(vif_m2$vif)), f(max(vif_m2$vif))),
  if (max(vif_m1$vif) <= 10) "Met" else "Violated", if (max(vif_m2$vif) <= 10) "Met" else "Violated",
  "No unduly influential points",
  "Cook's distance, DFBETAS (every coefficient), leverage; refit without the 4 planted rows",
  sprintf("Flag Cook > 4/n = %s, |DFBETAS| > 2/sqrt(n) = %s, leverage > 2p/n; examine flagged points; sensitivity refit",
          f(4 / n, 3), f(2 / sqrt(n), 2)),
  sprintf("Cook %d, leverage %d, DFBETAS %d, all three %d; planted rows breaching all three: %s. Without planted rows: %s",
          cnt[["Model 1"]]$cook, cnt[["Model 1"]]$leverage, cnt[["Model 1"]]$dfbetas_any, cnt[["Model 1"]]$all_three_main,
          paste(sort(planted_all3$id[planted_all3$model == "Model 1"]), collapse = ", "), flip_txt("Model 1")),
  sprintf("Cook %d, leverage %d, DFBETAS %d, all three %d; planted rows breaching all three: %s. Without planted rows: %s",
          cnt[["Model 2"]]$cook, cnt[["Model 2"]]$leverage, cnt[["Model 2"]]$dfbetas_any, cnt[["Model 2"]]$all_three_main,
          paste(sort(planted_all3$id[planted_all3$model == "Model 2"]), collapse = ", "), flip_txt("Model 2")),
  verdict_infl("Model 1"), verdict_infl("Model 2")
)
tbl_assump <- gt_base(assump, cap_assump, c(
  "Verdicts: Met = decision rule satisfied; Minor violation = rule not fully satisfied but the departure is small (pre-set rule for normality at n = 400); Violated = rule not satisfied.",
  "Influence verdict: Violated if removing the 4 planted rows changes whether any coefficient is significant at alpha = 0.05.",
  "Linearity verdict is from visual inspection of the residual plots (Figure fig-diagnostics-m1/-m2).")) %>%
  cols_width(Assumption ~ px(120), `How checked` ~ px(200), `Decision rule` ~ px(220),
             starts_with("Result") ~ px(230), starts_with("Verdict") ~ px(95))
save_table(tbl_assump, "tbl-assumptions", cap_assump)

# ---- 4. tbl-regression ------------------------------------------------------
cap_reg <- paste(
  "Linear regression of QoL score on years working, physical activity and obesity (n = 400).",
  "Crude estimates from simple linear regression (SLR) of QoL on each covariate alone;",
  "Model 1 adjusts for all three covariates; Model 2 adds the physical activity \u00d7 obesity interaction.")
est_fun <- label_style_number(digits = 2)
p_fun <- label_style_pvalue(digits = 3)
r2_crude <- imap_dfr(mods$crude, ~ tibble(variable = .y, r2 = summary(.x)$r.squared))

t_crude <- tbl_uvregression(qol %>% select(qol, years_working, phys_activity, obesity),
                            method = lm, y = qol, hide_n = TRUE, label = var_labels[2:4],
                            estimate_fun = est_fun, pvalue_fun = p_fun) %>%
  modify_table_body(~ .x %>% left_join(r2_crude, by = "variable") %>%
                      mutate(r2 = ifelse(row_type == "label", r2, NA_real_))) %>%
  modify_table_styling(columns = "r2", hide = FALSE, label = "**R\u00b2**",
                       fmt_fun = label_style_number(digits = 3))

glance_rows <- function(tbl) {
  add_glance_table(tbl, include = c(r.squared, adj.r.squared, statistic, df, df.residual, p.value),
                   label = list(r.squared ~ "R\u00b2", adj.r.squared ~ "Adjusted R\u00b2",
                                statistic ~ "F statistic", df ~ "F df (model)",
                                df.residual ~ "F df (residual)", p.value ~ "p-value (F test)"),
                   fmt_fun = list(r.squared ~ label_style_number(digits = 3),
                                  adj.r.squared ~ label_style_number(digits = 3),
                                  statistic ~ label_style_number(digits = 2),
                                  df ~ label_style_number(digits = 0),
                                  df.residual ~ label_style_number(digits = 0),
                                  p.value ~ label_style_pvalue(digits = 3)))
}
reg_one <- function(fit) {
  tbl_regression(fit, label = var_labels[2:4], estimate_fun = est_fun, pvalue_fun = p_fun) %>%
    modify_column_unhide(columns = c(std.error, statistic)) %>%
    modify_header(std.error ~ "**SE**", statistic ~ "**t**") %>%
    modify_fmt_fun(c(std.error, statistic) ~ label_style_number(digits = 2)) %>%
    glance_rows()
}
t_m1 <- reg_one(m1); t_m2 <- reg_one(m2)
glance_vars <- c("r.squared", "adj.r.squared", "statistic", "df", "df.residual", "p.value")
tbl_reg <- tbl_merge(list(t_crude, t_m1, t_m2), quiet = TRUE,
                     tab_spanner = c("**Crude (SLR)**", "**Model 1: adjusted**",
                                     "**Model 2: adjusted + interaction**")) %>%
  # Model-fit rows last (tbl_merge appends Model 2's interaction rows after them),
  # and a readable interaction label.
  modify_table_body(~ .x %>%
    arrange(variable %in% glance_vars) %>%
    mutate(label = case_when(
      variable == "phys_activity:obesity" & row_type == "label" ~ "Physical activity \u00d7 obesity",
      variable == "phys_activity:obesity" & label == "Physical activity score (0-10) * obese" ~ "Physical activity \u00d7 obese",
      TRUE ~ label))) %>%
  # Row-specific formats for the model-fit rows
  modify_fmt_fun(c(estimate_2, estimate_3) ~ label_style_number(digits = 0),
                 rows = variable %in% c("df", "df.residual")) %>%
  modify_fmt_fun(c(estimate_2, estimate_3) ~ label_style_number(digits = 3),
                 rows = variable %in% c("r.squared", "adj.r.squared")) %>%
  modify_header(label ~ "**Characteristic**", all_of(c("estimate_1", "estimate_2", "estimate_3")) ~ "**b**") %>%
  bold_labels() %>%
  modify_caption(cap_reg) %>%
  modify_source_note(paste(
    "SLR = simple linear regression; b = unstandardised regression coefficient; SE = standard error; CI = confidence interval.",
    "Crude b: each covariate alone. Adjusted b: controlling for the other covariates in the model.",
    "Reference category for obesity = not obese. In Model 2, the physical activity coefficient is the slope in",
    "not obese participants and the obese coefficient is the obese - not obese difference at physical activity = 0.",
    "R\u00b2 in the crude block is from each SLR. The F test is the overall (global) test of each model."))
save_table(tbl_reg, "tbl-regression", cap_reg)

# ---- 5. tbl-modelcompare ----------------------------------------------------
cap_cmp <- paste(
  "Comparison of Model 1 (main effects) and Model 2 (adds physical activity \u00d7 obesity):",
  "partial F-test (anova(m1, m2)), R\u00b2, adjusted R\u00b2, AIC and BIC.")
cmp_tbl <- anova_raw %>% left_join(fit_raw, by = "model") %>%
  transmute(Model = model, `Residual df` = res_df, RSS = rss, `df` = df, `Sum of squares` = sum_sq,
            F = f.x, `p-value` = fmt_p(p.value), R2 = r2, adjR2 = adj_r2,
            AIC = aic, BIC = bic)
tbl_cmp <- gt_base(cmp_tbl, cap_cmp, c(
  "df, Sum of squares, F and p-value refer to the partial F-test of Model 2 against Model 1 (one extra term, so F = t\u00b2 of the interaction).",
  "Pre-set rule: keep the interaction only if p < 0.05.")) %>%
  fmt_number(columns = c(RSS, `Sum of squares`, AIC, BIC), decimals = 1) %>%
  fmt_number(columns = F, decimals = 2) %>%
  fmt_number(columns = c(R2, adjR2), decimals = 3) %>%
  fmt_number(columns = c(`Residual df`, df), decimals = 0) %>%
  cols_label(R2 = "R\u00b2", adjR2 = "Adjusted R\u00b2")
save_table(tbl_cmp, "tbl-modelcompare", cap_cmp)

# ---- 6. tbl-stratified ------------------------------------------------------
cap_strat <- paste(
  "Conditional effects from Model 2: the physical activity slope (change in QoL per 1-point increase in activity)",
  "within each obesity group, and the obesity gap (obese minus not obese QoL) at physical activity 2.5, 5 and 7.5.",
  "Years working is held constant.")
strat_tbl <- bind_rows(
  slopes_raw %>% transmute(Group = "Physical activity slope, by obesity status",
                           Estimate = paste0("Slope in ", obesity), b = estimate,
                           `95% CI` = ci(conf.low, conf.high), SE = std.error, t = t,
                           `p-value` = fmt_p(p.value)),
  gaps_raw %>% transmute(Group = "Obesity gap (obese - not obese), by physical activity",
                         Estimate = paste0("Gap at physical activity = ", phys_activity), b = estimate,
                         `95% CI` = ci(conf.low, conf.high), SE = std.error, t = t,
                         `p-value` = fmt_p(p.value))
)
tbl_strat <- gt(strat_tbl, groupname_col = "Group") %>% tab_caption(cap_strat) %>%
  fmt_number(columns = c(b, SE, t), decimals = 2) %>%
  tab_source_note(paste("Slopes from emmeans::emtrends(); gaps as b(obese) + physical activity \u00d7 b(interaction),",
                        "with SEs from the coefficient covariance matrix. Model 2 is shown although Model 1 is the final model,",
                        "because these effects describe the interaction the study asks about.")) %>%
  tab_options(table.font.size = px(13), source_notes.font.size = px(11), column_labels.font.weight = "bold")
save_table(tbl_strat, "tbl-stratified", cap_strat)

# ---- 7. tbl-influence -------------------------------------------------------
cap_infl <- paste(
  "Influential and outlying observations: participants flagged on at least two of Cook's distance, leverage and DFBETAS,",
  "or with |studentised residual| > 3, in either model; cut-offs breached in each model and whether the row was planted.")
code_row <- function(cook, lev, dfb, rst) {
  dfb_codes <- if (is.na(dfb) || dfb == "") "" else
    paste0("D[", paste(term_abbr[trimws(strsplit(dfb, ",(?![^(]*\\))", perl = TRUE)[[1]])], collapse = ", "), "]")
  paste(c(if (cook) "C", if (lev) "L", if (dfb_codes != "") dfb_codes, if (rst) "R"), collapse = ", ")
}
infl_long <- flag_raw %>%
  mutate(code = pmap_chr(list(breach_cook, breach_leverage, dfbetas_breached, breach_rstudent), code_row))
keep_ids <- infl_long %>% filter(n_main_criteria >= 2 | breach_rstudent | planted) %>% pull(id) %>% unique()
infl_tbl <- infl_long %>% filter(id %in% keep_ids) %>%
  select(id, obesity, phys_activity, years_working, qol, model, code, planted_label) %>%
  pivot_wider(names_from = model, values_from = code) %>%
  left_join(flag_raw %>% filter(model == "Model 2") %>% select(id, cook_m2 = cooks_d), by = "id") %>%
  mutate(planted_label = ifelse(is.na(planted_label), "", planted_label),
         Planted = ifelse(planted_label != "", paste0("Yes (", planted_label, ")"), "No")) %>%
  arrange(desc(Planted != "No"), desc(coalesce(cook_m2, 0))) %>%
  transmute(id, Obesity = obesity, `Physical activity` = phys_activity, `Years working` = years_working,
            QoL = qol, `Model 1 breaches` = `Model 1`, `Model 2 breaches` = `Model 2`, Planted)
tbl_infl <- gt_base(infl_tbl, cap_infl, c(
  sprintf("C = Cook's distance > 4/n = %s; L = leverage > 2p/n (%s for Model 1, %s for Model 2); D[...] = |DFBETAS| > 2/sqrt(n) = %s for the listed coefficients; R = |studentised residual| > 3.",
          f(4 / n, 3), f(cnt[["Model 1"]]$cut_leverage, 3), f(cnt[["Model 2"]]$cut_leverage, 3), f(2 / sqrt(n), 2)),
  "Coefficients: Int = intercept, Yrs = years working, PA = physical activity, Ob = obese, PA\u00d7Ob = interaction. Blank = not flagged in that model.",
  sprintf("Points flagged on at least one main cut-off: %d (Model 1) and %d (Model 2); the full list is in output/tables/05_influence_flagged.csv. Rows are ordered planted first, then by Model 2 Cook's distance.",
          cnt[["Model 1"]]$any_main, cnt[["Model 2"]]$any_main))) %>%
  fmt_number(columns = c(`Physical activity`, `Years working`, QoL), decimals = 1)
save_table(tbl_infl, "tbl-influence", cap_infl)

# ---- 8. tbl-sensitivity -----------------------------------------------------
cap_sens <- paste(
  "Sensitivity analysis (pre-set): Model 1 and Model 2 fitted to the full data (n = 400) and without the",
  "4 planted rows (ids 74, 80, 331, 377; n = 396). % change = 100 \u00d7 (reduced - full) / |full|.")
sens_tbl <- sens_raw %>%
  transmute(Model = model, Term = term_lab[term],
            `b (full)` = b_full, `95% CI (full)` = ci(ci_low_full, ci_high_full), `p (full)` = fmt_p(p_full),
            `b (reduced)` = b_reduced, `95% CI (reduced)` = ci(ci_low_reduced, ci_high_reduced),
            `p (reduced)` = fmt_p(p_reduced), `% change` = 100 * (b_reduced - b_full) / abs(b_full))
caution_m <- caution_raw %>% distinct(model, n_dropped)
caution_int <- caution_raw %>% filter(model == "Model 2", term == "phys_activity:obesityobese")
tbl_sens <- gt(sens_tbl, groupname_col = "Model") %>% tab_caption(cap_sens) %>%
  fmt_number(columns = c(`b (full)`, `b (reduced)`), decimals = 2) %>%
  fmt_number(columns = `% change`, decimals = 1) %>%
  tab_spanner("Full data (n = 400)", columns = ends_with("(full)")) %>%
  tab_spanner("Planted rows removed (n = 396)", columns = ends_with("(reduced)")) %>%
  tab_source_note(sprintf(paste(
    "Caution only (not an analysis): dropping every point flagged on any main cut-off removes %d rows from Model 1 and %d from Model 2;",
    "the Model 2 interaction then becomes %s (95%% CI %s, p = %s). Full results: output/tables/05_caution_all_flagged_removed.csv."),
    caution_m$n_dropped[caution_m$model == "Model 1"], caution_m$n_dropped[caution_m$model == "Model 2"],
    f(caution_int$b), ci(caution_int$ci_low, caution_int$ci_high), fmt_p(caution_int$p))) %>%
  tab_options(table.font.size = px(13), source_notes.font.size = px(11), column_labels.font.weight = "bold")
save_table(tbl_sens, "tbl-sensitivity", cap_sens)

# ---- 9. tbl-truth -----------------------------------------------------------
cap_truth <- paste(
  "Recovery of the data-generating (true) parameters: true value, estimate, difference (estimate - true), 95% CI",
  "and whether the CI covers the true value. Model 2 has the same form as the generating model; for Model 1 only",
  "years working has a comparable true value.")
qty_lab <- function(q) {
  q <- ifelse(q %in% names(term_lab), term_lab[q], q)
  q <- sub("^gap at phys_activity = ", "Obesity gap at physical activity ", q)
  q <- sub("^activity slope: ", "Physical activity slope, ", q)
  sub("^sigma \\(residual SD\\)$", "Residual SD (\u03c3)", q)
}
truth_tbl <- truth_raw %>% filter(!is.na(true)) %>%
  transmute(Model = model, Quantity = qty_lab(quantity), True = true, Estimate = estimate,
            Difference = difference, `95% CI` = ci(conf.low, conf.high),
            `CI covers true value` = ifelse(ci_covers_true, "Yes", "No"))
tbl_truth <- gt(truth_tbl, groupname_col = "Model") %>% tab_caption(cap_truth) %>%
  fmt_number(columns = c(True, Estimate, Difference), decimals = 2) %>%
  tab_source_note(paste("True values from data/raw/true_parameters.csv (generator v2). Slopes and gaps are the true",
                        "conditional effects implied by those parameters. The residual SD CI is from the chi-square distribution.",
                        "Model 1 omits the interaction, so its activity and obesity coefficients have no single true value and are not shown.")) %>%
  tab_options(table.font.size = px(13), source_notes.font.size = px(11), column_labels.font.weight = "bold")
save_table(tbl_truth, "tbl-truth", cap_truth)

# =============================================================================
# FIGURES
# =============================================================================

# ---- 1. fig-eda -------------------------------------------------------------
cap_eda <- paste(
  "Exploratory plots (n = 400). A-C: histograms of QoL, years working and physical activity (solid line = median,",
  "dashed line = mean). D-F: the same variables by obesity status (box = IQR with median, whiskers = 1.5 \u00d7 IQR, points = participants).",
  "G-H: QoL against years working and physical activity, coloured by obesity status, with a least-squares line and 95% CI per group.",
  "I: number (%) of participants by obesity status.")
lab_txt <- c(qol = "QoL score (0-100)", years_working = "Years working",
             phys_activity = "Physical activity score (0-10)")
hist_one <- function(v, bw) ggplot(qol, aes(.data[[v]])) +
  geom_histogram(binwidth = bw, boundary = 0, fill = grp_cols[[1]], colour = "white", linewidth = 0.3) +
  geom_vline(xintercept = median(qol[[v]]), colour = ink, linewidth = 0.4) +
  geom_vline(xintercept = mean(qol[[v]]), colour = ink, linetype = "dashed", linewidth = 0.4) +
  labs(x = lab_txt[[v]], y = "Count")
box_one <- function(v) ggplot(qol, aes(obesity, .data[[v]], colour = obesity)) +
  geom_boxplot(outlier.shape = NA, width = 0.5, linewidth = 0.4) +
  geom_jitter(width = 0.15, height = 0, alpha = 0.3, size = 0.7) +
  scale_colour_manual(values = grp_cols, guide = "none") + labs(x = NULL, y = lab_txt[[v]])
scat_one <- function(x, y = "qol") ggplot(qol, aes(.data[[x]], .data[[y]], colour = obesity)) +
  geom_point(alpha = 0.5, size = 0.9) +
  geom_smooth(method = "lm", formula = y ~ x, linewidth = 0.8, alpha = 0.15) +
  scale_colour_manual(values = grp_cols, name = NULL) + labs(x = lab_txt[[x]], y = lab_txt[[y]])
freq <- qol %>% count(obesity) %>% mutate(pct = 100 * n / sum(n))
bar <- ggplot(freq, aes(obesity, n, fill = obesity)) + geom_col(width = 0.55) +
  geom_text(aes(label = sprintf("%d (%.1f%%)", n, pct)), vjust = -0.4, size = 3.2, colour = ink) +
  scale_fill_manual(values = grp_cols, guide = "none") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) + labs(x = NULL, y = "Count")
fig_eda <- (hist_one("qol", 5) | hist_one("years_working", 2.5) | hist_one("phys_activity", 0.5)) /
  (box_one("qol") | box_one("years_working") | box_one("phys_activity")) /
  (scat_one("years_working") | scat_one("phys_activity") | bar) +
  plot_annotation(tag_levels = "A") + plot_layout(guides = "collect") & theme(legend.position = "bottom")
save_figure(fig_eda, "fig-eda", cap_eda, w = 12, h = 11)

# ---- 1b. fig-scatter: every pair of continuous variables ---------------------
# The brief asks for scatter plots *between continuous variables*; fig-eda shows
# only the two pairs with QoL, so this figure adds years working vs activity.
cap_scat <- paste(
  "Scatter plots of every pair of continuous variables (n = 400), coloured by obesity status, with a",
  "least-squares line and 95% CI per group. A: QoL vs years working; B: QoL vs physical activity;",
  "C: physical activity vs years working (the two continuous covariates).")
fig_scatter <- (scat_one("years_working") | scat_one("phys_activity") |
                  scat_one("years_working", "phys_activity")) +
  plot_annotation(tag_levels = "A") + plot_layout(guides = "collect") & theme(legend.position = "bottom")
save_figure(fig_scatter, "fig-scatter", cap_scat, w = 12, h = 4.4)

# ---- 2. fig-interaction -----------------------------------------------------
cap_int <- sprintf(paste(
  "Predicted QoL score against physical activity score by obesity status, from Model 2 (with the interaction),",
  "with years working held at its mean (%.1f years). Lines = predicted means; ribbons = 95%% confidence intervals;",
  "points = observed participants. Model 2 interaction b = %s (95%% CI %s, p = %s)."),
  mean(qol$years_working), f(cf(m2, "phys_activity:obesityobese")),
  ci(confint(m2)["phys_activity:obesityobese", 1], confint(m2)["phys_activity:obesityobese", 2]),
  fmt_p(pv(m2, "phys_activity:obesityobese")))
grid <- expand_grid(phys_activity = seq(0, 10, by = 0.1),
                    obesity = factor(levels(qol$obesity), levels = levels(qol$obesity)),
                    years_working = mean(qol$years_working))
pred <- bind_cols(grid, as_tibble(predict(m2, newdata = grid, interval = "confidence")))
end_labels <- pred %>% filter(phys_activity == 10)
fig_int <- ggplot(pred, aes(phys_activity, fit, colour = obesity, fill = obesity)) +
  geom_point(data = qol, aes(phys_activity, qol), alpha = 0.25, size = 0.9, inherit.aes = FALSE,
             colour = grp_cols[as.character(qol$obesity)]) +
  geom_ribbon(aes(ymin = lwr, ymax = upr), alpha = 0.18, colour = NA) +
  geom_line(linewidth = 1) +
  geom_text(data = end_labels, aes(label = obesity), hjust = -0.1, size = 3.6, show.legend = FALSE) +
  scale_colour_manual(values = grp_cols, name = "Obesity status") +
  scale_fill_manual(values = grp_cols, name = "Obesity status") +
  scale_x_continuous(breaks = 0:10, expand = expansion(mult = c(0.02, 0.12))) +
  labs(x = "Physical activity score (0-10)", y = "Predicted QoL score (0-100)")
save_figure(fig_int, "fig-interaction", cap_int, w = 8, h = 5.5)

# ---- 3. fig-diagnostics (one per model) -------------------------------------
diag_fig <- function(fit, m) {
  d <- tibble(id = qol$id, obesity = qol$obesity, years_working = qol$years_working,
              phys_activity = qol$phys_activity, fitted = fitted(fit), resid = resid(fit),
              std = rstandard(fit))
  smooth <- geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = ink,
                        linetype = "dashed", linewidth = 0.6)
  pts <- list(geom_hline(yintercept = 0, colour = ink2, linewidth = 0.4),
              geom_point(aes(colour = obesity), alpha = 0.5, size = 0.9),
              scale_colour_manual(values = grp_cols, name = NULL))
  a <- ggplot(d, aes(fitted, resid)) + pts + smooth + labs(x = "Fitted QoL", y = "Residual")
  b <- ggplot(d, aes(years_working, resid)) + pts + smooth + labs(x = "Years working", y = "Residual")
  c <- ggplot(d, aes(phys_activity, resid)) + pts + smooth + labs(x = "Physical activity score", y = "Residual")
  dd <- ggplot(d, aes(obesity, resid, colour = obesity)) +
    geom_hline(yintercept = 0, colour = ink2, linewidth = 0.4) +
    geom_boxplot(width = 0.5, outlier.colour = flag_col) +
    scale_colour_manual(values = grp_cols, guide = "none") + labs(x = NULL, y = "Residual")
  e <- ggplot(d, aes(resid)) +
    geom_histogram(aes(y = after_stat(density)), bins = 30, fill = grp_cols[[1]], colour = "white") +
    stat_function(fun = dnorm, args = list(mean = 0, sd = sigma(fit)), colour = ink, linewidth = 0.6) +
    labs(x = "Residual", y = "Density")
  ff <- ggplot(d, aes(sample = std)) + stat_qq(alpha = 0.5, size = 0.9, colour = grp_cols[[1]]) +
    stat_qq_line(colour = ink) + labs(x = "Theoretical quantiles", y = "Standardised residual")
  (a | b | c) / (dd | e | ff) + plot_annotation(tag_levels = "A") +
    plot_layout(guides = "collect") & theme(legend.position = "bottom")
}
for (m in c("Model 1", "Model 2")) {
  fit <- if (m == "Model 1") m1 else m2
  s <- tests_raw %>% filter(model == m)
  cap <- sprintf(paste(
    "Residual diagnostics for %s%s. A: residuals vs fitted values; B-C: residuals vs years working and physical activity",
    "(dashed line = LOESS smoother); D: residuals by obesity status; E: histogram of residuals with a normal curve",
    "(SD = %s); F: normal Q-Q plot of standardised residuals. Shapiro-Wilk p = %s; Breusch-Pagan p = %s."),
    m, if (m == "Model 1") " (final model)" else " (with interaction)", f(sigma(fit)),
    fmt_p(s$p.value[grepl("Shapiro", s$test)]), fmt_p(s$p.value[grepl("Breusch", s$test)]))
  save_figure(diag_fig(fit, m), paste0("fig-diagnostics-", ifelse(m == "Model 1", "m1", "m2")), cap, w = 12, h = 7.5)
}

# ---- 4. fig-influence (one per model) ---------------------------------------
infl_fig <- function(fit, m, key_terms) {
  lev_cut <- 2 * length(coef(fit)) / n
  d <- tibble(id = qol$id, cook = cooks.distance(fit), lev = hatvalues(fit)) %>%
    bind_cols(as_tibble(dfbetas(fit))[key_terms]) %>%
    left_join(select(planted, id, label), by = "id") %>%
    mutate(planted = !is.na(label), tag = ifelse(planted, paste0(id, " (", label, ")"), NA))
  idx <- function(y, cut, ylab, two_sided = FALSE, title = NULL) {
    dd <- d %>% mutate(val = .data[[y]])
    ggplot(dd, aes(id, val)) +
      geom_segment(aes(xend = id, yend = 0), colour = ink2, linewidth = 0.25) +
      geom_hline(yintercept = if (two_sided) c(-cut, cut) else cut, colour = flag_col, linetype = "dashed") +
      geom_point(data = filter(dd, planted), colour = flag_col, size = 1.8) +
      # ggrepel keeps nearby planted labels apart (ids 74 and 80 sit next to each
      # other on the x-axis). Labels are pushed away from zero; fixed seed = stable layout.
      ggrepel::geom_text_repel(data = filter(dd, planted), aes(label = tag), size = 2.7, colour = ink,
                               nudge_y = ifelse(filter(dd, planted)$val >= 0, 1, -1) * 0.08 * diff(range(dd$val)),
                               direction = "both", min.segment.length = 0, segment.colour = ink2,
                               segment.size = 0.25, box.padding = 0.3, seed = 20261221) +
      scale_y_continuous(expand = expansion(mult = 0.15)) +
      labs(x = "id", y = ylab, title = title)
  }
  panels <- list(idx("cook", 4 / n, "Cook's D", title = "Cook's distance"),
                 idx("lev", lev_cut, "Hat value", title = "Leverage"))
  panels <- c(panels, map(key_terms, ~ idx(.x, 2 / sqrt(n), "DFBETAS", TRUE,
                                           title = paste0("DFBETAS: ", term_lab[[.x]]))))
  wrap_plots(panels, ncol = 1) + plot_annotation(tag_levels = "A")
}
for (m in c("Model 1", "Model 2")) {
  fit <- if (m == "Model 1") m1 else m2
  key <- if (m == "Model 1") c("phys_activity", "obesityobese") else
    c("phys_activity", "obesityobese", "phys_activity:obesityobese")
  cap <- sprintf(paste(
    "Influence index plots for %s. A: Cook's distance (dashed line = 4/n = %s); B: leverage (dashed line = 2p/n = %s);",
    "%s: DFBETAS for %s (dashed lines = \u00b12/sqrt(n) = \u00b1%s). Red points = the 4 planted rows, labelled id (P1-P4)."),
    m, f(4 / n, 3), f(2 * length(coef(fit)) / n, 3),
    if (length(key) == 2) "C-D" else "C-E", paste(tolower(term_lab[key]), collapse = ", "), f(2 / sqrt(n), 2))
  save_figure(infl_fig(fit, m, key), paste0("fig-influence-", ifelse(m == "Model 1", "m1", "m2")), cap,
              w = 10, h = 2.4 * (2 + length(key)))
}

# =============================================================================
# Registry of labels and captions
# =============================================================================
reg_tbl <- bind_rows(registry)
write_csv(reg_tbl, "output/tables/06_registry.csv")

# =============================================================================
# docs/04_results.md: factual statements, numbers only (no interpretation)
# =============================================================================
desc <- read_csv("output/tables/03_descriptives_continuous.csv", show_col_types = FALSE)
gdif <- read_csv("output/tables/03_group_differences.csv", show_col_types = FALSE)
dv <- function(g, v, s) desc[[s]][desc$group == g & desc$variable == v]
gp <- function(v) fmt_p(gdif$welch_t_p[gdif$variable == v])
crude_t <- read_csv("output/tables/04_crude.csv", show_col_types = FALSE)
m1_t <- read_csv("output/tables/04_model1_coefs.csv", show_col_types = FALSE)
m2_t <- read_csv("output/tables/04_model2_coefs.csv", show_col_types = FALSE)
conf_t <- read_csv("output/tables/04_confounding.csv", show_col_types = FALSE)
row_b <- function(tb, term, col = "estimate") tb[[col]][tb$term == term]
bci <- function(tb, term) sprintf("%s (95%% CI %s; %s)", f(row_b(tb, term)),
                                  ci(row_b(tb, term, "conf.low"), row_b(tb, term, "conf.high")),
                                  ptxt(row_b(tb, term, "p.value")))
gpt <- function(v) ptxt(gdif$welch_t_p[gdif$variable == v])
cpt <- function(a, b) ptxt(cor_raw$pearson_p[cor_raw$var1 == a & cor_raw$var2 == b])
fs <- function(m) fit_raw[fit_raw$model == m, ]
cr <- function(a, b) cor_raw %>% filter(var1 == a, var2 == b)
sl <- split(slopes_raw, slopes_raw$obesity)
gp_at <- function(x) gaps_raw[gaps_raw$phys_activity == x, ]
s2 <- sens_raw %>% filter(model == "Model 2", term == "phys_activity:obesityobese")
s1y <- sens_raw %>% filter(model == "Model 1", term == "years_working")
nocover <- truth_tbl %>% filter(`CI covers true value` == "No")
pl <- flag_raw %>% filter(planted, model == "Model 2") %>% arrange(desc(cooks_d))
top_unplanted <- flag_raw %>% filter(!planted, model == "Model 2") %>% arrange(desc(cooks_d)) %>% slice(1)
# All 400 rows for Model 2 influence (the flagged CSV holds only flagged rows, which
# include every row with the largest values, but use the full model to be safe)
m2_inf <- tibble(id = qol$id, cooks_d = cooks.distance(m2), leverage = hatvalues(m2),
                 `dfbetas_phys_activity:obesityobese` = dfbetas(m2)[, "phys_activity:obesityobese"])
# Largest activity value up to which the obese CI band lies entirely below the not obese band
band <- pred %>% select(phys_activity, obesity, lwr, upr) %>%
  pivot_wider(names_from = obesity, values_from = c(lwr, upr)) %>%
  mutate(separate = `upr_obese` < `lwr_not obese`)
no_overlap_max <- if (all(band$separate)) 10 else
  if (!band$separate[1]) NA_real_ else band$phys_activity[which(!band$separate)[1] - 1]

md <- c(
"# Results — factual statements (draft for the report)",
"",
"*Generated by `R/06_results.R` from the saved outputs. Numbers only; interpretation comes in a later step.",
"Labels match the files in `output/tables/` and `output/figures/`; captions are in `output/tables/06_registry.csv`.*",
"",
"## Tables",
"",
"### @tbl-descriptive",
glue("Of the 400 participants, {sum(qol$obesity == 'obese')} ({f(100 * mean(qol$obesity == 'obese'), 1)}%) were obese. ",
     "Mean QoL was {f(dv('not obese','qol','mean'),1)} (SD {f(dv('not obese','qol','sd'),1)}) in the not obese group and ",
     "{f(dv('obese','qol','mean'),1)} (SD {f(dv('obese','qol','sd'),1)}) in the obese group ({gpt('qol')}). ",
     "The obese group had more years working (mean {f(dv('obese','years_working','mean'),1)} vs {f(dv('not obese','years_working','mean'),1)}; {gpt('years_working')}) ",
     "and a lower physical activity score (mean {f(dv('obese','phys_activity','mean'),1)} vs {f(dv('not obese','phys_activity','mean'),1)}; {gpt('phys_activity')})."),
"",
"### @tbl-correlation",
glue("QoL correlated with physical activity (r = {f(cr('qol','phys_activity')$pearson_r)}, {cpt('qol','phys_activity')}; moderate) ",
     "and with years working (r = {f(cr('qol','years_working')$pearson_r)}, {cpt('qol','years_working')}; weak). ",
     "Years working and physical activity correlated at r = {f(cr('years_working','phys_activity')$pearson_r)} ({cpt('years_working','phys_activity')}; weak)."),
"",
"### @tbl-assumptions",
glue("VIFs were {f(min(vif_m1$vif))} to {f(max(vif_m1$vif))} (Model 1) and Breusch-Pagan p was {fmt_p(bp[[1]]$p.value)} (Model 1) and {fmt_p(bp[[2]]$p.value)} (Model 2). ",
     "Shapiro-Wilk p was {fmt_p(sw[[1]]$p.value)} (Model 1) and {fmt_p(sw[[2]]$p.value)} (Model 2), with {length(tails[[1]])} studentised residuals beyond \u00b13 (ids {paste(tails[[1]], collapse = ', ')}). ",
     "Verdicts: linearity, independence, equal variance and multicollinearity met; normality {tolower(verdict_norm(1))}; influential points {tolower(verdict_infl('Model 1'))} in both models."),
"",
"### @tbl-regression",
glue("Crude b: years working {bci(crude_t, 'years_working')}, physical activity {bci(crude_t, 'phys_activity')}, obese {bci(crude_t, 'obesityobese')}. ",
     "Model 1 adjusted b: years working {bci(m1_t, 'years_working')}, physical activity {bci(m1_t, 'phys_activity')}, obese {bci(m1_t, 'obesityobese')}; ",
     "R\u00b2 = {f(fs('Model 1')$r2, 3)}, adjusted R\u00b2 = {f(fs('Model 1')$adj_r2, 3)}, F({fs('Model 1')$df_num}, {fs('Model 1')$df_den}) = {f(fs('Model 1')$f, 1)}, {ptxt(fs('Model 1')$f_p)}. ",
     "In Model 2 the interaction b was {bci(m2_t, 'phys_activity:obesityobese')}; R\u00b2 = {f(fs('Model 2')$r2, 3)}, adjusted R\u00b2 = {f(fs('Model 2')$adj_r2, 3)}, F({fs('Model 2')$df_num}, {fs('Model 2')$df_den}) = {f(fs('Model 2')$f, 1)}."),
"",
glue("From crude to adjusted (Model 1), b changed by {f(conf_t$pct_change[conf_t$term=='years_working'],1)}% (years working), ",
     "{f(conf_t$pct_change[conf_t$term=='phys_activity'],1)}% (physical activity) and {f(conf_t$pct_change[conf_t$term=='obesityobese'],1)}% (obese), relative to the adjusted b."),
"",
"### @tbl-modelcompare",
glue("Adding the interaction gave F(1, {anova_raw$res_df[2]}) = {f(anova_raw$f[2])}, p = {fmt_p(anova_raw$p.value[2])}. ",
     "R\u00b2 was {f(fs('Model 1')$r2,3)} vs {f(fs('Model 2')$r2,3)}, adjusted R\u00b2 {f(fs('Model 1')$adj_r2,3)} vs {f(fs('Model 2')$adj_r2,3)}, AIC {f(fs('Model 1')$aic,1)} vs {f(fs('Model 2')$aic,1)} and BIC {f(fs('Model 1')$bic,1)} vs {f(fs('Model 2')$bic,1)} (Model 1 vs Model 2). ",
     "Under the pre-set rule (keep the interaction only if p < 0.05), Model 1 is the final model."),
"",
"### @tbl-stratified",
glue("The physical activity slope was {f(sl[['not obese']]$estimate)} (95% CI {ci(sl[['not obese']]$conf.low, sl[['not obese']]$conf.high)}) in not obese and ",
     "{f(sl[['obese']]$estimate)} (95% CI {ci(sl[['obese']]$conf.low, sl[['obese']]$conf.high)}) in obese participants. ",
     "The obesity gap was {f(gp_at(2.5)$estimate,1)} (95% CI {ci(gp_at(2.5)$conf.low, gp_at(2.5)$conf.high,1)}) at activity 2.5, ",
     "{f(gp_at(5)$estimate,1)} ({ci(gp_at(5)$conf.low, gp_at(5)$conf.high,1)}) at 5 and {f(gp_at(7.5)$estimate,1)} ({ci(gp_at(7.5)$conf.low, gp_at(7.5)$conf.high,1)}) at 7.5."),
"",
"### @tbl-influence",
glue("{cnt[['Model 1']]$any_main} (Model 1) and {cnt[['Model 2']]$any_main} (Model 2) points breached at least one main cut-off; ",
     "{cnt[['Model 1']]$all_three_main} and {cnt[['Model 2']]$all_three_main} breached all three. ",
     "In Model 2 the largest Cook's distances were ids {paste(sprintf('%d (%s)', pl$id, f(pl$cooks_d, 3))[1:3], collapse = ', ')} (all planted), ",
     "and the largest unplanted was id {top_unplanted$id} ({f(top_unplanted$cooks_d, 3)})."),
"",
"### @tbl-sensitivity",
glue("Without the 4 planted rows, the Model 2 interaction b was {f(s2$b_reduced)} (95% CI {ci(s2$ci_low_reduced, s2$ci_high_reduced)}; p = {fmt_p(s2$p_reduced)}), ",
     "compared with {f(s2$b_full)} (p = {fmt_p(s2$p_full)}) in the full data. ",
     "Years working in Model 1 changed from {f(s1y$b_full, 3)} (p = {fmt_p(s1y$p_full)}) to {f(s1y$b_reduced, 3)} (p = {fmt_p(s1y$p_reduced)}). ",
     "Dropping every flagged point (caution only) left an interaction b of {f(caution_int$b)} (p = {fmt_p(caution_int$p)})."),
"",
"### @tbl-truth",
glue("{sum(truth_tbl$`CI covers true value` == 'Yes')} of {nrow(truth_tbl)} 95% CIs covered the true value. ",
     "Not covered: {paste(sprintf('%s (true %s, estimate %s)', nocover$Quantity, f(nocover$True), f(nocover$Estimate)), collapse = '; ')}. ",
     "The interaction estimate was {f(cf(m2, 'phys_activity:obesityobese'))} against a true value of 2.40."),
"",
"## Figures",
"",
"### @fig-eda",
glue("QoL ranged from {f(min(qol$qol),1)} to {f(max(qol$qol),1)} (median {f(median(qol$qol),1)}); years working from {f(min(qol$years_working),1)} to {f(max(qol$years_working),1)}; ",
     "physical activity from {f(min(qol$phys_activity),1)} to {f(max(qol$phys_activity),1)}. ",
     "The within-group least-squares slopes of QoL on physical activity were {f(coef(lm(qol ~ phys_activity, subset(qol, obesity == 'not obese')))[2])} (not obese) and ",
     "{f(coef(lm(qol ~ phys_activity, subset(qol, obesity == 'obese')))[2])} (obese)."),
"",
"### @fig-scatter",
glue("Physical activity and years working were weakly negatively correlated (r = {f(cor(qol$years_working, qol$phys_activity))}). ",
     "The within-group least-squares slopes of activity on years working were ",
     "{f(coef(lm(phys_activity ~ years_working, subset(qol, obesity == 'not obese')))[2], 3)} (not obese) and ",
     "{f(coef(lm(phys_activity ~ years_working, subset(qol, obesity == 'obese')))[2], 3)} (obese) points per year."),
"",
"### @fig-interaction",
glue("At the mean years working ({f(mean(qol$years_working),1)}), predicted QoL rose from {f(pred$fit[pred$obesity=='not obese' & pred$phys_activity==0],1)} to {f(pred$fit[pred$obesity=='not obese' & pred$phys_activity==10],1)} (not obese) ",
     "and from {f(pred$fit[pred$obesity=='obese' & pred$phys_activity==0],1)} to {f(pred$fit[pred$obesity=='obese' & pred$phys_activity==10],1)} (obese) between activity 0 and 10. ",
     "The two 95% CI bands do not overlap for activity scores from 0 to {f(no_overlap_max, 1)}; above that they overlap."),
"",
"### @fig-diagnostics-m1 and @fig-diagnostics-m2",
glue("Residuals ranged from {f(min(resid(m1)),1)} to {f(max(resid(m1)),1)} (Model 1); residual SD was {f(sigma(m1))} (Model 1) and {f(sigma(m2))} (Model 2). ",
     "The points with |studentised residual| > 3 were ids {paste(tails[[1]], collapse = ', ')}."),
"",
"### @fig-influence-m1 and @fig-influence-m2",
glue("The 4 planted rows (ids 74, 80, 331, 377) are marked in red. In Model 2, the largest Cook's distance was id {m2_inf$id[which.max(m2_inf$cooks_d)]} ({f(max(m2_inf$cooks_d),3)}) ",
     "and the largest leverage was id {m2_inf$id[which.max(m2_inf$leverage)]} ({f(max(m2_inf$leverage),3)}); ",
     "id 74's DFBETAS for the interaction was {f(m2_inf$`dfbetas_phys_activity:obesityobese`[m2_inf$id==74])}.")
)
writeLines(md, "docs/04_results.md")

# =============================================================================
# Console report
# =============================================================================
cat("\nGuard: all", nrow(guard), "key numbers match Step 4.\n")
cat("\nRegistry (output/tables/06_registry.csv):\n")
print(as.data.frame(select(reg_tbl, label, type, files)), right = FALSE)
cat("\nWrote docs/04_results.md\n")
