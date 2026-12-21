# =============================================================================
# 05_diagnostics.R  —  Analyse part 2: Assess (Part D of the brief)
#
# Model checking for Model 1 and Model 2, using the checks and cut-offs set
# in docs/03_assume.md: VIF, residual plots, Shapiro-Wilk, Breusch-Pagan,
# independence, Cook's distance, DFBETAS, leverage, and a sensitivity refit
# without the 4 documented planted rows (pre-set in IMPLEMENTATION.md).
# Raw outputs only; interpretation comes later.
#
# Run from the project root:   Rscript R/05_diagnostics.R
# Input : output/models.rds, data/processed/qol_clean.rds,
#         data/raw/planted_points.csv (used ONLY to label flags after they
#         have been found, and to define the pre-set sensitivity check)
# Output: output/tables/05_*.csv, output/figures/05_*.png,
#         output/models_sensitivity.rds
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(purrr)
  library(broom)
  library(ggplot2)
  library(patchwork)
  library(car)
  library(lmtest)
})

if (!file.exists("R/05_diagnostics.R")) {
  stop("Run this script from the project root, e.g.  Rscript R/05_diagnostics.R")
}
dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)

mods <- readRDS("output/models.rds")
qol <- readRDS("data/processed/qol_clean.rds")
planted <- read_csv("data/raw/planted_points.csv", show_col_types = FALSE) %>% select(id, label)
truth <- read_csv("data/raw/true_parameters.csv", show_col_types = FALSE)
true_b <- setNames(truth$value, truth$lm_term)[!is.na(truth$lm_term)]

models <- list("Model 1" = mods$m1, "Model 2" = mods$m2)
n <- nrow(qol)
alpha <- 0.05

# Cut-offs from docs/03_assume.md
cut_cook <- 4 / n
cut_dfbetas <- 2 / sqrt(n)
cut_lev <- function(fit) 2 * length(coef(fit)) / n
cut_rstud <- 3   # supporting measure only

# Plot styling (same as 03_explore.R)
grp_cols <- c("not obese" = "#257de0", "obese" = "#f47230")
ink <- "#191919"; ink2 <- "#666666"; flag_col <- "#ec4647"
theme_set(
  theme_minimal(base_size = 10) +
    theme(text = element_text(colour = ink), axis.text = element_text(colour = ink2),
          axis.title = element_text(colour = ink2),
          panel.grid.major = element_line(colour = "#e7e7e7", linewidth = 0.3),
          panel.grid.minor = element_blank(), legend.position = "top",
          plot.title = element_text(face = "bold", size = 10))
)
save_png <- function(p, file, w = 10, h = 7) {
  ggsave(file.path("output/figures", file), p, width = w, height = h, dpi = 150, bg = "white")
}
slug <- function(label) tolower(gsub(" ", "", label))   # "Model 1" -> "model1"

# Per-observation diagnostics for a fitted model
ids <- qol$id   # models were fitted on qol_clean.rds in this row order
obs_diag <- function(fit) {
  augment(fit) %>%
    select(qol, years_working, phys_activity, obesity, .fitted, .resid, .std.resid, .hat, .cooksd) %>%
    mutate(id = ids, .rstudent = rstudent(fit), .before = 1)
}
diag_list <- map(models, obs_diag)

# =============================================================================
# 1. Multicollinearity
# =============================================================================
# Model 1 (no interaction term): plain VIF. As an extra (promised in
# docs/03_assume.md), Model 2 is also checked with phys_activity mean-centred,
# which removes the structural collinearity created by the product term.
vif_m1 <- vif(mods$m1)
qol_c <- mutate(qol, phys_activity_c = phys_activity - mean(phys_activity))
m2_centred <- lm(qol ~ years_working + phys_activity_c + obesity + phys_activity_c:obesity, data = qol_c)
vif_m2c <- vif(m2_centred, type = "predictor")
vif_tbl <- bind_rows(
  tibble(model = "Model 1", term = names(vif_m1), vif = unname(vif_m1)),
  tibble(model = "Model 2 (phys_activity centred, GVIF per predictor)",
         term = rownames(vif_m2c), vif = vif_m2c[, "GVIF"])
) %>% mutate(flag_vif_gt_10 = vif > 10)
write_csv(vif_tbl, "output/tables/05_vif.csv")

# =============================================================================
# 2. Residual plots (linearity, equal variance)
# =============================================================================
for (m in names(models)) {
  d <- diag_list[[m]]
  base_pts <- list(geom_hline(yintercept = 0, colour = ink2, linewidth = 0.4),
                   geom_point(aes(colour = obesity), alpha = 0.5, size = 1),
                   scale_colour_manual(values = grp_cols, name = NULL))
  smooth <- geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = ink,
                        linetype = "dashed", linewidth = 0.6)
  p1 <- ggplot(d, aes(.fitted, .resid)) + base_pts + smooth +
    labs(x = "Fitted QoL", y = "Residual", title = "Residuals vs fitted")
  p2 <- ggplot(d, aes(.fitted, sqrt(abs(.std.resid)))) +
    geom_point(aes(colour = obesity), alpha = 0.5, size = 1) +
    scale_colour_manual(values = grp_cols, name = NULL) + smooth +
    labs(x = "Fitted QoL", y = "sqrt(|standardised residual|)", title = "Scale-location")
  p3 <- ggplot(d, aes(years_working, .resid)) + base_pts + smooth +
    labs(x = "Years working", y = "Residual", title = "Residuals vs years working")
  p4 <- ggplot(d, aes(phys_activity, .resid)) + base_pts + smooth +
    labs(x = "Physical activity score", y = "Residual", title = "Residuals vs physical activity")
  p <- (p1 + p2) / (p3 + p4) + plot_layout(guides = "collect") +
    plot_annotation(title = paste0(m, ": residual plots"),
                    subtitle = "Dashed line = LOESS smoother; points coloured by obesity status") &
    theme(legend.position = "top")
  save_png(p, paste0("05_residuals_", slug(m), ".png"))

  # Distribution of residuals: histogram with normal curve, box plot, Q-Q plot
  s <- sd(d$.resid)
  h <- ggplot(d, aes(.resid)) +
    geom_histogram(aes(y = after_stat(density)), bins = 30, fill = grp_cols[[1]], colour = "white") +
    stat_function(fun = dnorm, args = list(mean = 0, sd = s), colour = ink, linewidth = 0.6) +
    labs(x = "Residual", y = "Density", title = "Histogram (normal curve overlaid)")
  b <- ggplot(d, aes(x = "", y = .resid)) +
    geom_boxplot(width = 0.4, colour = grp_cols[[1]], outlier.colour = flag_col) +
    labs(x = NULL, y = "Residual", title = "Box plot")
  q <- ggplot(d, aes(sample = .std.resid)) +
    stat_qq(alpha = 0.5, size = 1, colour = grp_cols[[1]]) + stat_qq_line(colour = ink) +
    labs(x = "Theoretical quantiles", y = "Standardised residual", title = "Normal Q-Q plot")
  save_png(h + b + q + plot_layout(widths = c(2, 1, 2)) +
             plot_annotation(title = paste0(m, ": distribution of residuals")),
           paste0("05_residual_distribution_", slug(m), ".png"), h = 3.8)
}

# =============================================================================
# 3. Formal tests: Shapiro-Wilk, Breusch-Pagan, Durbin-Watson (supporting)
# =============================================================================
independence_note <- paste(
  "Independence is assumed from the design: each row is a different, independently sampled",
  "participant with one record each and no clustering, so residuals are not expected to be correlated."
)
tests <- imap_dfr(models, function(fit, m) {
  sw <- shapiro.test(residuals(fit)); bp <- bptest(fit); dw <- dwtest(fit)
  tibble(model = m,
         test = c("Shapiro-Wilk (residuals)", "Breusch-Pagan (studentised)",
                  "Durbin-Watson (supporting; row order = id, arbitrary)"),
         statistic = c(unname(sw$statistic), unname(bp$statistic), unname(dw$statistic)),
         df = c(NA, unname(bp$parameter), NA),
         p.value = c(sw$p.value, bp$p.value, dw$p.value))
})
write_csv(tests, "output/tables/05_assumption_tests.csv")

# =============================================================================
# 4. Influence: Cook's distance, DFBETAS (every coefficient), leverage
# =============================================================================
influence_tbl <- imap_dfr(models, function(fit, m) {
  dfb <- as_tibble(dfbetas(fit), .name_repair = "minimal")
  names(dfb) <- paste0("dfbetas_", names(coef(fit)))
  lev_cut <- cut_lev(fit)
  bind_cols(select(diag_list[[m]], id, obesity, phys_activity, years_working, qol,
                   cooks_d = .cooksd, leverage = .hat, rstudent = .rstudent), dfb) %>%
    mutate(model = m, .before = 1) %>%
    rowwise() %>%
    mutate(
      dfbetas_breached = {
        v <- c_across(starts_with("dfbetas_"))
        nm <- sub("^dfbetas_", "", names(dfb))[abs(v) > cut_dfbetas & !is.na(v)]
        paste(nm, collapse = ", ")
      }
    ) %>% ungroup() %>%
    mutate(
      breach_cook = cooks_d > cut_cook,
      breach_leverage = leverage > lev_cut,
      breach_dfbetas = dfbetas_breached != "",
      breach_rstudent = abs(rstudent) > cut_rstud,
      leverage_cutoff = lev_cut,
      breaches = pmap_chr(list(breach_cook, breach_leverage, dfbetas_breached, breach_rstudent),
                          function(c, l, d, r) paste(c(if (c) "Cook", if (l) "Leverage",
                                                       if (d != "") paste0("DFBETAS(", d, ")"),
                                                       if (r) "|rstudent|>3"), collapse = "; ")),
      n_main_criteria = breach_cook + breach_leverage + breach_dfbetas
    )
}) %>%
  left_join(planted, by = "id") %>%
  mutate(planted = !is.na(label), planted_label = coalesce(label, "")) %>% select(-label)

flagged <- influence_tbl %>%
  filter(breach_cook | breach_leverage | breach_dfbetas | breach_rstudent) %>%
  arrange(model, desc(n_main_criteria), desc(cooks_d))
write_csv(flagged, "output/tables/05_influence_flagged.csv")

# Counts per criterion, and how each planted row was flagged
flag_counts <- influence_tbl %>% group_by(model) %>%
  summarise(cook = sum(breach_cook), leverage = sum(breach_leverage),
            dfbetas_any = sum(breach_dfbetas), rstudent_gt_3 = sum(breach_rstudent),
            any_main = sum(breach_cook | breach_leverage | breach_dfbetas),
            all_three_main = sum(breach_cook & breach_leverage & breach_dfbetas), .groups = "drop") %>%
  mutate(cut_cook = cut_cook, cut_dfbetas = cut_dfbetas,
         cut_leverage = map_dbl(models[model], cut_lev))
write_csv(flag_counts, "output/tables/05_influence_counts.csv")
planted_status <- influence_tbl %>% filter(planted) %>%
  select(model, planted_label, id, cooks_d, leverage, rstudent, breaches) %>% arrange(model, planted_label)
write_csv(planted_status, "output/tables/05_planted_rows_flags.csv")

# Influence figures
for (m in names(models)) {
  d <- filter(influence_tbl, model == m)
  lab <- d %>% filter(planted | rank(-cooks_d) <= 5)
  pc <- ggplot(d, aes(id, cooks_d)) +
    geom_segment(aes(xend = id, yend = 0), colour = ink2, linewidth = 0.3) +
    geom_hline(yintercept = cut_cook, colour = flag_col, linetype = "dashed") +
    geom_point(data = filter(d, planted), colour = flag_col, size = 2) +
    geom_text(data = lab, aes(label = id), vjust = -0.6, size = 2.8, colour = ink) +
    labs(x = "id", y = "Cook's distance",
         title = sprintf("Cook's distance (dashed = 4/n = %.3f; red = planted rows)", cut_cook))
  pl <- ggplot(d, aes(leverage, rstudent)) +
    geom_hline(yintercept = c(-cut_rstud, cut_rstud), colour = ink2, linetype = "dotted") +
    geom_vline(xintercept = cut_lev(models[[m]]), colour = flag_col, linetype = "dashed") +
    geom_point(aes(size = cooks_d, colour = planted), alpha = 0.6) +
    scale_colour_manual(values = c(`FALSE` = grp_cols[[1]], `TRUE` = flag_col), name = "planted") +
    scale_size_area(max_size = 6, name = "Cook's D") +
    scale_y_continuous(expand = expansion(mult = 0.12)) +
    geom_text(data = lab, aes(label = id), vjust = -0.9, size = 2.8, colour = ink) +
    labs(x = "Leverage (hat value)", y = "Studentised residual",
         title = sprintf("Influence plot (dashed = 2p/n = %.3f; dotted = |3|)", cut_lev(models[[m]])))
  save_png(pc / pl + plot_annotation(title = paste0(m, ": influence")),
           paste0("05_influence_", slug(m), ".png"), h = 8)

  # Keep only this model's coefficients (the combined table also holds
  # Model 2's interaction column, which is empty for Model 1).
  dl <- d %>% select(id, planted, starts_with("dfbetas_"), -dfbetas_breached) %>%
    select(where(~ !all(is.na(.x)))) %>%
    pivot_longer(starts_with("dfbetas_"), names_to = "coefficient", values_to = "dfbetas",
                 names_prefix = "dfbetas_")
  pd <- ggplot(dl, aes(id, dfbetas)) +
    geom_hline(yintercept = c(-cut_dfbetas, cut_dfbetas), colour = flag_col, linetype = "dashed") +
    geom_point(aes(colour = planted), size = 0.9, alpha = 0.7) +
    geom_text(data = filter(dl, abs(dfbetas) > 0.25 | (planted & abs(dfbetas) > cut_dfbetas)),
              aes(label = id), size = 2.5, vjust = -0.7, colour = ink) +
    scale_colour_manual(values = c(`FALSE` = grp_cols[[1]], `TRUE` = flag_col), name = "planted") +
    facet_wrap(~ coefficient, ncol = 2) +
    labs(x = "id", y = "DFBETAS",
         title = sprintf("%s: DFBETAS per coefficient (dashed = 2/sqrt(n) = %.2f)", m, cut_dfbetas))
  save_png(pd, paste0("05_dfbetas_", slug(m), ".png"), h = 7)
}

# =============================================================================
# 5. Sensitivity analysis
# =============================================================================
# (a) Pre-set: refit without the 4 documented planted rows.
planted_ids <- planted$id
fits_reduced <- map(models, ~ update(.x, data = filter(qol, !id %in% planted_ids)))

coef_ci <- function(fit) tidy(fit, conf.int = TRUE) %>%
  select(term, b = estimate, ci_low = conf.low, ci_high = conf.high, p = p.value)
sens <- imap_dfr(models, function(fit, m) {
  full <- coef_ci(fit); red <- coef_ci(fits_reduced[[m]])
  full %>% rename_with(~ paste0(.x, "_full"), -term) %>%
    left_join(rename_with(red, ~ paste0(.x, "_reduced"), -term), by = "term") %>%
    mutate(model = m, .before = 1,
           change = b_reduced - b_full,
           true = ifelse(m == "Model 2" | term == "years_working", true_b[term], NA_real_),
           n_full = nobs(fit), n_reduced = nobs(fits_reduced[[m]]))
})
write_csv(sens, "output/tables/05_sensitivity_planted_removed.csv")

# (b) CAUTION ONLY: drop every point that breaches any main cut-off
#     (Cook, leverage or any DFBETAS) for that model, then refit.
fits_all_flagged <- imap(models, function(fit, m) {
  drop_ids <- influence_tbl %>% filter(model == m, breach_cook | breach_leverage | breach_dfbetas) %>% pull(id)
  update(fit, data = filter(qol, !id %in% drop_ids))
})
caution <- imap_dfr(models, function(fit, m) {
  coef_ci(fits_all_flagged[[m]]) %>% mutate(model = m, .before = 1,
                                            n_dropped = n - nobs(fits_all_flagged[[m]]),
                                            n_used = nobs(fits_all_flagged[[m]]))
})
write_csv(caution, "output/tables/05_caution_all_flagged_removed.csv")

saveRDS(list(reduced_no_planted = fits_reduced, all_flagged_removed = fits_all_flagged,
             m2_centred = m2_centred, planted_ids = planted_ids, created = Sys.time()),
        "output/models_sensitivity.rds")

# =============================================================================
# 6. Console report
# =============================================================================
op <- options(width = 170, digits = 4)
show <- function(title, df) { cat("\n====", title, "====\n"); print(as.data.frame(df), row.names = FALSE) }
show("1. VIF", vif_tbl)
show("3. Assumption tests", tests)
cat("\nIndependence: ", independence_note, "\n", sep = "")
show("4. Influence: number flagged per criterion", flag_counts)
show("Planted rows: which cut-offs they breach", planted_status)
show("Flagged on >= 2 main criteria", flagged %>% filter(n_main_criteria >= 2) %>%
       select(model, id, obesity, phys_activity, years_working, qol, cooks_d, leverage, rstudent,
              breaches, planted_label))
show("5a. Sensitivity: without the 4 planted rows", sens %>%
       select(model, term, b_full, ci_low_full, ci_high_full, p_full,
              b_reduced, ci_low_reduced, ci_high_reduced, p_reduced, change, true))
show("5b. CAUTION ONLY: every flagged point removed", caution)
options(op)
cat("\nFigures: ", paste(list.files("output/figures", pattern = "^05_"), collapse = ", "), "\n")
cat("Tables:  ", paste(list.files("output/tables", pattern = "^05_"), collapse = ", "), "\n")
