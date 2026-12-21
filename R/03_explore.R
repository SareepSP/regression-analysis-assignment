# =============================================================================
# 03_explore.R  —  Analyse part 1: Explore (Part B of the brief)
#
# Descriptive statistics, plots, correlations, a sample-size check and a list
# of flags (anything unusual). This script only LOOKS at the data: nothing is
# removed or changed. Outputs are raw (CSV + PNG); polished tables come later.
#
# Run from the project root:   Rscript R/03_explore.R
# Input : data/processed/qol_clean.rds   (made by R/02_read.R)
# Output: output/tables/03_*.csv, output/figures/03_*.png
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(ggplot2)
  library(patchwork)
})

if (!file.exists("R/03_explore.R")) {
  stop("Run this script from the project root, e.g.  Rscript R/03_explore.R")
}
dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)

qol <- readRDS("data/processed/qol_clean.rds")
n <- nrow(qol)
cont_vars <- c("qol", "years_working", "phys_activity")
var_labels <- c(qol = "QoL score (0-100)",
                years_working = "Years working",
                phys_activity = "Physical activity score (0-10)")

# Plot styling: one fixed colour per obesity group (validated categorical
# slots 1 and 2), recessive grey axes and grid. Raw figures only.
grp_cols <- c("not obese" = "#257de0", "obese" = "#f47230")
single_col <- "#257de0"
theme_set(
  theme_minimal(base_size = 11) +
    theme(text = element_text(colour = "#191919"),
          axis.text = element_text(colour = "#666666"),
          axis.title = element_text(colour = "#666666"),
          panel.grid.major = element_line(colour = "#e7e7e7", linewidth = 0.3),
          panel.grid.minor = element_blank(),
          legend.position = "top",
          plot.title = element_text(face = "bold", size = 11))
)
save_png <- function(p, file, w = 9, h = 3.6) {
  ggsave(file.path("output/figures", file), p, width = w, height = h, dpi = 150, bg = "white")
}

# Sample skewness (adjusted Fisher-Pearson, as in SPSS/Excel) and excess kurtosis.
skewness <- function(x) {
  m <- length(x); z <- x - mean(x)
  g1 <- (sum(z^3) / m) / (sum(z^2) / m)^1.5
  g1 * sqrt(m * (m - 1)) / (m - 2)
}
kurtosis_excess <- function(x) {
  z <- x - mean(x); m <- length(x)
  (sum(z^4) / m) / (sum(z^2) / m)^2 - 3
}

# =============================================================================
# 1. Summary statistics
# =============================================================================
describe <- function(df) {
  df %>%
    pivot_longer(all_of(cont_vars), names_to = "variable") %>%
    group_by(variable, .add = TRUE) %>%
    summarise(
      n = n(), mean = mean(value), sd = sd(value),
      median = median(value), q1 = quantile(value, 0.25), q3 = quantile(value, 0.75),
      iqr = IQR(value), min = min(value), max = max(value),
      skewness = skewness(value), excess_kurtosis = kurtosis_excess(value),
      shapiro_p = shapiro.test(value)$p.value,
      .groups = "drop"
    )
}
desc_overall <- describe(qol) %>% mutate(group = "overall", .before = 1)
desc_by_group <- qol %>% group_by(obesity) %>% describe() %>%
  rename(group = obesity) %>% mutate(group = as.character(group))
desc_cont <- bind_rows(desc_overall, desc_by_group) %>%
  mutate(variable = factor(variable, levels = cont_vars)) %>%
  arrange(variable, group) %>%
  mutate(across(where(is.double), ~ signif(.x, 4)))
write_csv(desc_cont, "output/tables/03_descriptives_continuous.csv")

# Group differences in the covariates hint at confounding, so test them
# descriptively (Welch t-test and Wilcoxon).
group_tests <- lapply(cont_vars, function(v) {
  f <- reformulate("obesity", v)
  tibble(variable = v,
         mean_not_obese = mean(qol[[v]][qol$obesity == "not obese"]),
         mean_obese = mean(qol[[v]][qol$obesity == "obese"]),
         welch_t_p = t.test(f, data = qol)$p.value,
         wilcoxon_p = wilcox.test(f, data = qol, exact = FALSE)$p.value)
}) %>% bind_rows() %>% mutate(diff_obese_minus_not = mean_obese - mean_not_obese,
                              across(where(is.double), ~ signif(.x, 4)))
write_csv(group_tests, "output/tables/03_group_differences.csv")

# Categorical variable: obesity.
freq_obesity <- qol %>% count(obesity) %>% mutate(percent = round(100 * n / sum(n), 1))
write_csv(freq_obesity, "output/tables/03_frequency_obesity.csv")

# =============================================================================
# 2. Plots
# =============================================================================
# 2a. Histograms. Bin width follows each variable's scale; a dashed line marks
#     the mean and a solid line the median, so skew is visible at a glance.
hist_one <- function(v, bw) {
  ggplot(qol, aes(.data[[v]])) +
    geom_histogram(binwidth = bw, boundary = 0, fill = single_col,
                   colour = "white", linewidth = 0.4) +
    geom_vline(xintercept = mean(qol[[v]]), linetype = "dashed", colour = "#191919", linewidth = 0.4) +
    geom_vline(xintercept = median(qol[[v]]), colour = "#191919", linewidth = 0.4) +
    labs(x = var_labels[[v]], y = "Count")
}
p_hist <- hist_one("qol", 5) + hist_one("years_working", 2.5) + hist_one("phys_activity", 0.5) +
  plot_annotation(title = "Distributions of continuous variables (n = 400)",
                  subtitle = "Solid line = median, dashed line = mean")
save_png(p_hist, "03_histograms.png")

# 2b. Box plots by obesity group, with the points overlaid (jittered).
box_one <- function(v) {
  ggplot(qol, aes(obesity, .data[[v]], colour = obesity)) +
    geom_boxplot(outlier.shape = NA, width = 0.5, linewidth = 0.4) +
    geom_jitter(width = 0.15, height = 0, alpha = 0.35, size = 0.9) +
    scale_colour_manual(values = grp_cols, guide = "none") +
    labs(x = NULL, y = var_labels[[v]])
}
p_box <- box_one("qol") + box_one("years_working") + box_one("phys_activity") +
  plot_annotation(title = "Continuous variables by obesity status",
                  subtitle = "Box = IQR with median; whiskers = 1.5 x IQR; points = individuals")
save_png(p_box, "03_boxplots_by_obesity.png")

# 2c. Scatter plots: qol against each continuous predictor, one straight
#     fitted line per obesity group. Different slopes are a first look at the
#     interaction. A third panel shows the two predictors against each other
#     (collinearity check).
scatter_one <- function(x, y = "qol") {
  ggplot(qol, aes(.data[[x]], .data[[y]], colour = obesity)) +
    geom_point(alpha = 0.55, size = 1.2) +
    geom_smooth(method = "lm", formula = y ~ x, se = TRUE, linewidth = 0.8, alpha = 0.15) +
    scale_colour_manual(values = grp_cols, name = NULL) +
    labs(x = var_labels[[x]], y = var_labels[[y]])
}
p_scatter <- (scatter_one("years_working") + scatter_one("phys_activity") +
                scatter_one("years_working", "phys_activity")) +
  plot_layout(guides = "collect") +
  plot_annotation(title = "Scatter plots of continuous variables, by obesity status",
                  subtitle = "Lines = least-squares fit within each group, with 95% CI") &
  theme(legend.position = "top")
save_png(p_scatter, "03_scatterplots.png", w = 11, h = 4)

# 2d. Curvature check: a LOESS smoother (overall) against the straight line.
loess_one <- function(x, y = "qol") {
  ggplot(qol, aes(.data[[x]], .data[[y]])) +
    geom_point(alpha = 0.35, size = 1, colour = "#666666") +
    geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = single_col, linewidth = 0.8) +
    geom_smooth(method = "loess", formula = y ~ x, se = TRUE, colour = "#191919",
                linetype = "dashed", linewidth = 0.6, alpha = 0.15) +
    labs(x = var_labels[[x]], y = var_labels[[y]])
}
p_loess <- loess_one("years_working") + loess_one("phys_activity") +
  loess_one("years_working", "phys_activity") +
  plot_annotation(title = "Linearity check: straight line (blue) vs LOESS smoother (dashed)")
save_png(p_loess, "03_linearity_loess.png", w = 11, h = 3.8)

# 2e. Bar plot of obesity, labelled with n and %.
p_bar <- ggplot(freq_obesity, aes(obesity, n, fill = obesity)) +
  geom_col(width = 0.55) +
  geom_text(aes(label = paste0(n, " (", percent, "%)")), vjust = -0.4, colour = "#191919", size = 3.5) +
  scale_fill_manual(values = grp_cols, guide = "none") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(x = NULL, y = "Count", title = "Obesity status (n = 400)")
save_png(p_bar, "03_barplot_obesity.png", w = 4.5, h = 3.6)

# =============================================================================
# 3. Correlation matrix
# =============================================================================
# The coefficient is chosen by rule:
#   * Pearson if every variable is roughly symmetric (|skewness| < 1) AND no
#     pair shows real curvature (quadratic term p >= 0.05 and LOESS close to
#     the straight line).
#   * Otherwise Spearman (rank-based, robust to skew, monotone non-linearity
#     and outliers).
# Both are computed either way; the other one is kept as a sensitivity check.
pairs <- combn(cont_vars, 2, simplify = FALSE)
# Pairs as (y, x): qol is the outcome; for the predictor pair, activity is
# regressed on years.
curv_pairs <- list(c("qol", "years_working"), c("qol", "phys_activity"),
                   c("phys_activity", "years_working"))
curvature <- lapply(curv_pairs, function(p) {
  y <- p[1]; x <- p[2]
  fit_l <- lm(reformulate(x, y), data = qol)
  fit_q <- lm(reformulate(c(x, sprintf("I(%s^2)", x)), y), data = qol)
  tibble(y = y, x = x,
         quadratic_coef = coef(fit_q)[3],
         quadratic_p = anova(fit_l, fit_q)$`Pr(>F)`[2],
         r2_linear = summary(fit_l)$r.squared,
         r2_quadratic = summary(fit_q)$r.squared)
}) %>% bind_rows() %>% mutate(across(where(is.double), ~ signif(.x, 4)))
write_csv(curvature, "output/tables/03_curvature_checks.csv")

max_abs_skew <- max(abs(desc_overall$skewness))
any_curvature <- any(curvature$quadratic_p < 0.05)
cor_method <- if (max_abs_skew < 1 && !any_curvature) "pearson" else "spearman"
cor_reason <- if (cor_method == "pearson") {
  sprintf("Pearson: all |skewness| < 1 (max %.2f) and no significant curvature (min quadratic p = %.3f).",
          max_abs_skew, min(curvature$quadratic_p))
} else {
  sprintf("Spearman: max |skewness| = %.2f and/or curvature detected (min quadratic p = %.3f).",
          max_abs_skew, min(curvature$quadratic_p))
}

strength <- function(r) cut(abs(r), c(-Inf, 0.3, 0.5, Inf),
                            labels = c("weak", "moderate", "strong"), right = FALSE)
cor_pairs <- lapply(pairs, function(p) {
  pe <- cor.test(qol[[p[1]]], qol[[p[2]]], method = "pearson")
  sp <- cor.test(qol[[p[1]]], qol[[p[2]]], method = "spearman", exact = FALSE)
  tibble(var1 = p[1], var2 = p[2],
         pearson_r = unname(pe$estimate), pearson_p = pe$p.value,
         pearson_ci_low = pe$conf.int[1], pearson_ci_high = pe$conf.int[2],
         spearman_rho = unname(sp$estimate), spearman_p = sp$p.value)
}) %>% bind_rows() %>%
  mutate(primary_method = cor_method,
         primary_r = if (cor_method == "pearson") pearson_r else spearman_rho,
         strength = as.character(strength(primary_r)),
         direction = ifelse(primary_r > 0, "positive", "negative"),
         across(where(is.double), ~ signif(.x, 4)))
write_csv(cor_pairs, "output/tables/03_correlations.csv")

cor_mat <- round(cor(qol[cont_vars], method = cor_method), 3)
write.csv(cor_mat, "output/tables/03_correlation_matrix.csv")
cor_mat_by_group <- qol %>% group_by(obesity) %>%
  group_map(~ round(cor(.x[cont_vars], method = cor_method), 3)) %>%
  setNames(levels(qol$obesity))

# Heatmap of the primary matrix. Diverging scale: blue = positive,
# orange = negative, grey midpoint at 0.
cor_long <- as.data.frame(as.table(cor_mat)) %>%
  setNames(c("var1", "var2", "r")) %>%
  mutate(var1 = factor(var1, levels = cont_vars), var2 = factor(var2, levels = rev(cont_vars)))
p_cor <- ggplot(cor_long, aes(var1, var2, fill = r)) +
  geom_tile(colour = "white", linewidth = 2) +
  geom_text(aes(label = sprintf("%.2f", r)), colour = "#191919", size = 4) +
  scale_fill_gradient2(low = "#f47230", mid = "#f0f0f0", high = "#257de0",
                       midpoint = 0, limits = c(-1, 1), name = "r") +
  labs(x = NULL, y = NULL, title = paste0("Correlation matrix (", cor_method, ")")) +
  theme(panel.grid = element_blank())
save_png(p_cor, "03_correlation_heatmap.png", w = 5.5, h = 4.2)

# =============================================================================
# 4. Enough cases per predictor?
# =============================================================================
# Rules of thumb: at least 10-20 observations per estimated slope (a common
# guideline is 15 per predictor), and Green's (1991) N >= 50 + 8k for testing
# the overall model. The interaction is estimated from the smaller group, so
# its size is reported too.
n_obese <- sum(qol$obesity == "obese")
sample_size <- tibble(
  model = c("Model 1: years + activity + obesity",
            "Model 2: Model 1 + activity x obesity"),
  k_slopes = c(3, 4),
  n = n,
  n_per_slope = n / k_slopes,
  rule_15_per_slope_needed = 15 * k_slopes,
  green_50_plus_8k_needed = 50 + 8 * k_slopes,
  smallest_group_n = n_obese
) %>% mutate(adequate = n >= pmax(rule_15_per_slope_needed, green_50_plus_8k_needed),
             n_per_slope = round(n_per_slope, 1))
write_csv(sample_size, "output/tables/03_sample_size_check.csv")

# =============================================================================
# 5. Flags: anything unusual (reported only; NOTHING is removed or changed)
# =============================================================================
flags <- list()
add_flag <- function(type, variable, detail, ids = NA_character_) {
  flags[[length(flags) + 1]] <<- tibble(type = type, variable = variable,
                                        detail = detail, ids = ids)
}

# 5a. Univariate outliers: Tukey fences (1.5 x IQR) overall, and |z| > 3.
for (v in cont_vars) {
  x <- qol[[v]]; q <- quantile(x, c(0.25, 0.75)); f <- 1.5 * diff(q)
  out <- qol %>% filter(x < q[1] - f | x > q[2] + f)
  if (nrow(out) > 0) add_flag("outlier (1.5 x IQR, overall)", v,
    sprintf("%d value(s) outside [%.1f, %.1f]: %s", nrow(out), q[1] - f, q[2] + f,
            paste(out[[v]], collapse = ", ")), paste(out$id, collapse = ", "))
  z <- (x - mean(x)) / sd(x)
  ext <- qol %>% filter(abs(z) > 3)
  if (nrow(ext) > 0) add_flag("extreme value (|z| > 3)", v,
    sprintf("%d value(s): %s", nrow(ext), paste(ext[[v]], collapse = ", ")), paste(ext$id, collapse = ", "))
}

# 5b. Outliers within obesity groups (what the box plots show).
for (v in cont_vars) for (g in levels(qol$obesity)) {
  sub <- filter(qol, obesity == g); x <- sub[[v]]
  q <- quantile(x, c(0.25, 0.75)); f <- 1.5 * diff(q)
  out <- sub %>% filter(x < q[1] - f | x > q[2] + f)
  if (nrow(out) > 0) add_flag(paste0("outlier within group (", g, ")"), v,
    sprintf("%d value(s) outside [%.1f, %.1f]: %s", nrow(out), q[1] - f, q[2] + f,
            paste(out[[v]], collapse = ", ")), paste(out$id, collapse = ", "))
}

# 5c. Skewness (|g1| >= 0.5 moderate, >= 1 marked).
for (i in seq_len(nrow(desc_overall))) {
  s <- desc_overall$skewness[i]
  if (abs(s) >= 0.5) add_flag(ifelse(abs(s) >= 1, "marked skew", "moderate skew"),
                              desc_overall$variable[i],
                              sprintf("skewness = %.2f (mean %.1f vs median %.1f)", s,
                                      desc_overall$mean[i], desc_overall$median[i]))
}

# 5d. Group imbalance and sparse regions relevant to the interaction.
add_flag("group imbalance", "obesity",
         sprintf("obese %d (%.1f%%) vs not obese %d; ratio %.1f : 1", n_obese, 100 * n_obese / n,
                 n - n_obese, (n - n_obese) / n_obese))
obese_hi <- sum(qol$obesity == "obese" & qol$phys_activity >= 8)
obese_lo <- sum(qol$obesity == "obese" & qol$phys_activity <= 1)
add_flag("sparse covariate region", "phys_activity x obesity",
         sprintf("obese with activity >= 8: %d; obese with activity <= 1: %d. Obese-group slope ends rest on few points; Model 2's obesity coefficient (at activity 0) is an extrapolation.",
                 obese_hi, obese_lo))

# 5e. Covariate differences between groups (possible confounding).
for (i in seq_len(nrow(group_tests))) {
  r <- group_tests[i, ]
  if (r$welch_t_p < 0.05 && r$variable != "qol") add_flag("covariate differs by obesity", r$variable,
    sprintf("mean %.2f (obese) vs %.2f (not obese), Welch p = %.3g. Crude obesity effect partly reflects this.",
            r$mean_obese, r$mean_not_obese, r$welch_t_p))
}

# 5f. Curvature.
for (i in seq_len(nrow(curvature))) {
  r <- curvature[i, ]
  if (r$quadratic_p < 0.05) add_flag("curvature", paste(r$y, "~", r$x),
    sprintf("quadratic term p = %.3g (R2 %.3f -> %.3f)", r$quadratic_p, r$r2_linear, r$r2_quadratic))
}

# 5g. Floor/ceiling on the outcome.
n_floor <- sum(qol$qol == 0); n_ceiling <- sum(qol$qol == 100)
if (n_floor + n_ceiling > 0) add_flag("floor/ceiling", "qol",
  sprintf("%d at 0, %d at 100", n_floor, n_ceiling))

# 5h. Visible group difference in the activity slope (preview of the interaction).
slopes <- qol %>% group_by(obesity) %>%
  summarise(slope = coef(lm(qol ~ phys_activity))[2], .groups = "drop")
add_flag("possible interaction (descriptive)", "qol ~ phys_activity by obesity",
         sprintf("crude activity slope: %.2f (not obese) vs %.2f (obese)",
                 slopes$slope[1], slopes$slope[2]))

flags_tbl <- bind_rows(flags)
write_csv(flags_tbl, "output/tables/03_flags.csv")

# =============================================================================
# 6. Console report
# =============================================================================
op <- options(width = 160)
cat("\n==== 1. Descriptives (continuous) ====\n")
print(as.data.frame(select(desc_cont, group, variable, n, mean, sd, median, q1, q3, iqr, min, max,
                           skewness, excess_kurtosis, shapiro_p)))
cat("\n==== Obesity frequency ====\n"); print(as.data.frame(freq_obesity))
cat("\n==== Group differences ====\n"); print(as.data.frame(group_tests))
cat("\n==== 3. Correlations ====\n", cor_reason, "\n")
print(cor_mat)
print(as.data.frame(select(cor_pairs, var1, var2, pearson_r, pearson_p, spearman_rho, spearman_p, strength, direction)))
cat("\nWithin-group correlation matrices:\n"); print(cor_mat_by_group)
cat("\nCurvature checks:\n"); print(as.data.frame(curvature))
cat("\n==== 4. Sample size ====\n"); print(as.data.frame(sample_size))
cat("\n==== 5. Flags ====\n")
for (i in seq_len(nrow(flags_tbl))) {
  f <- flags_tbl[i, ]
  cat(sprintf("[%d] %s | %s | %s%s\n", i, f$type, f$variable, f$detail,
              ifelse(is.na(f$ids), "", paste0(" | ids: ", f$ids))))
}
options(op)
cat("\nFigures: ", paste(list.files("output/figures", pattern = "^03_"), collapse = ", "), "\n")
cat("Tables:  ", paste(list.files("output/tables", pattern = "^03_"), collapse = ", "), "\n")
