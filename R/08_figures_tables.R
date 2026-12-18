# =============================================================================
# 08_figures_tables.R
# JISEO / World Bank IEG — рисунки й таблиці для статті (англійською).
#
# Вхід (основна специфікація, ціль O2): metrics_estimates_v1_*, metrics_test_v1_*,
#   reliability_v1_*, splits_summary_*, portfolio_results_O2_v1_*,
#   stats_comparisons_O2_v1_*; за наявності — robustness_summary_*.
# Вихід: figures/Fig1..Fig5 (.png 300 dpi + .pdf векторний), tables/Table1..Table4 (.csv)
#
# Кольори: нейтральний сірий — випадковий вибір / довідкові лінії; синій — RF;
# помаранчевий — історичне правило; бірюзовий — LR (слоти 1–3 перевіреної палітри,
# які розрізняються при порушеннях кольорового зору). Кожну серію додатково
# розрізняє форма маркера/тип лінії — рисунки читаються і в градаціях сірого.
# =============================================================================

need <- c("dplyr", "readr", "tidyr", "ggplot2")
miss <- need[!vapply(need, requireNamespace, logical(1), quietly = TRUE)]
if (length(miss)) install.packages(miss)
suppressPackageStartupMessages({ library(dplyr); library(readr); library(tidyr); library(ggplot2) })

base_dir <- Sys.getenv("JISEO_DIR", getwd())
setwd(base_dir)
dir.create("figures", showWarnings = FALSE); dir.create("tables", showWarnings = FALSE)
set.seed(20261125)

latest <- function(p) { f <- list.files(pattern = p); if (!length(f)) return(NA_character_)
  f[order(file.mtime(f), decreasing = TRUE)][1] }
rd <- function(p) { f <- latest(p); if (is.na(f)) stop("Немає файлу: ", p); cat("•", f, "\n")
  read_csv(f, show_col_types = FALSE) }

est  <- rd("^metrics_estimates_v1_.*\\.csv$")
mtst <- rd("^metrics_test_v1_.*\\.csv$")
rel  <- rd("^reliability_v1_.*\\.csv$")
spl  <- rd("^splits_summary_\\d.*\\.csv$")
port <- rd("^portfolio_results_O2_v1_.*\\.csv$")
cmp  <- rd("^stats_comparisons_O2_v1_.*\\.csv$")
f_rob <- latest("^robustness_summary_.*\\.csv$")

col <- c(neutral = "#8a8a8a", rf = "#257de0", base = "#f47230", lr = "#00b894", text = "#191919")
theme_paper <- theme_minimal(base_size = 10, base_family = "sans") +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major = element_line(colour = "#e6e6e6", linewidth = 0.3),
        axis.text = element_text(colour = "#444444"), axis.title = element_text(colour = col["text"]),
        strip.text = element_text(face = "bold", colour = col["text"]),
        legend.position = "bottom", legend.title = element_blank(),
        plot.title = element_blank())
save_fig <- function(p, name, w = 16, h = 9) {
  ggsave(file.path("figures", paste0(name, ".png")), p, width = w, height = h, units = "cm", dpi = 300, bg = "white")
  ggsave(file.path("figures", paste0(name, ".pdf")), p, width = w, height = h, units = "cm", bg = "white")
}
model_lab <- c(prior = "Prior (constant)", cellrate = "Historical rule", lr = "Logistic regression",
               rf = "Random forest", gbm = "Gradient boosting")

# ---- Fig. 1. Base rates: training, calibration window, test cohort ---------------
f1 <- spl |> select(origin, Training = success_train, `Calibration window` = success_cal,
                    `Test cohort` = success_test) |>
  pivot_longer(-origin, names_to = "set", values_to = "rate") |>
  mutate(set = factor(set, c("Training", "Calibration window", "Test cohort")))
p1 <- ggplot(f1, aes(origin, rate, colour = set, shape = set, linetype = set)) +
  geom_line(linewidth = 0.6) + geom_point(size = 2.2) +
  scale_colour_manual(values = c(col[["neutral"]], col[["base"]], col[["rf"]])) +
  scale_linetype_manual(values = c("dotted", "dashed", "solid")) +
  scale_x_continuous(breaks = spl$origin) +
  scale_y_continuous(labels = scales::label_percent(accuracy = 1)) +
  labs(x = "Decision year T (approval cohort)", y = "Share of satisfactory projects") + theme_paper
save_fig(p1, "Fig1_base_rates")

# ---- Fig. 2. Three estimates of AUC ----------------------------------------------
f2 <- est |> filter(model != "prior", estimate != "3_future_cohorts_pooled") |>
  mutate(estimate = factor(estimate,
           c("1_random_5fold_cv", "2_temporal_validation_in_train", "3b_future_cohorts_mean_over_T"),
           c("Random 5-fold CV", "Temporal validation\nwithin training", "Future cohorts\n(mean over T)")),
         model = factor(model_lab[model], rev(model_lab[c("cellrate", "lr", "rf", "gbm")])))
p2 <- ggplot(f2, aes(auc, model, shape = estimate, colour = estimate)) +
  geom_vline(xintercept = 0.5, colour = col[["neutral"]], linewidth = 0.4, linetype = "dashed") +
  geom_line(aes(group = model), colour = "#cfcfcf", linewidth = 0.8) +
  geom_point(size = 2.8) +
  scale_colour_manual(values = c(col[["neutral"]], col[["base"]], col[["rf"]])) +
  scale_shape_manual(values = c(1, 17, 16)) +
  labs(x = "ROC AUC", y = NULL) + theme_paper
save_fig(p2, "Fig2_auc_estimates", h = 7)

# ---- Fig. 3. Reliability: RF raw vs Platt, historical rule -------------------------
f3 <- rel |> filter((model == "rf" & calibrator %in% c("raw", "platt")) | (model == "cellrate" & calibrator == "raw")) |>
  mutate(series = case_when(model == "cellrate" ~ "Historical rule",
                            calibrator == "raw" ~ "Random forest, raw",
                            TRUE ~ "Random forest, Platt-calibrated"),
         series = factor(series, c("Random forest, raw", "Random forest, Platt-calibrated", "Historical rule")))
p3 <- ggplot(f3, aes(mean_q, obs_rate, colour = series, shape = series)) +
  geom_abline(slope = 1, intercept = 0, colour = col[["neutral"]], linetype = "dashed", linewidth = 0.4) +
  geom_errorbar(aes(ymin = obs_rate - 1.96 * se, ymax = obs_rate + 1.96 * se), width = 0, linewidth = 0.4, alpha = 0.7) +
  geom_line(linewidth = 0.6) + geom_point(size = 2.2) +
  scale_colour_manual(values = c(col[["rf"]], col[["lr"]], col[["base"]])) +
  scale_shape_manual(values = c(16, 17, 15)) +
  coord_equal(xlim = c(0.5, 0.95), ylim = c(0.5, 0.95)) +
  guides(colour = guide_legend(nrow = 3), shape = guide_legend(nrow = 3)) +
  scale_x_continuous(labels = scales::label_percent(accuracy = 1)) +
  scale_y_continuous(labels = scales::label_percent(accuracy = 1)) +
  labs(x = "Predicted probability (decile mean)", y = "Observed share satisfactory") + theme_paper
save_fig(p3, "Fig3_reliability", w = 12, h = 13.5)

# ---- Fig. 4. MSR by budget, ladder rules (mean over cohorts, cohort-bootstrap CI) ---
pol_lab <- c(random = "Random", base_kp = "Historical rule", kp_raw = "Random forest", kp_cal_lr = "Logistic regression")
boot_ci <- function(x, B = 5000) quantile(replicate(B, mean(sample(x, replace = TRUE))), c(0.025, 0.975), names = FALSE)
f4 <- port |> filter(policy %in% names(pol_lab)) |>
  group_by(rho, policy) |>
  summarise(m = mean(MSR), lo = boot_ci(MSR)[1], hi = boot_ci(MSR)[2], .groups = "drop") |>
  mutate(policy = factor(pol_lab[policy], pol_lab))
p4 <- ggplot(f4, aes(rho, m, colour = policy, shape = policy, linetype = policy)) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.012, linewidth = 0.4, linetype = "solid",
                position = position_dodge(0.03)) +
  geom_line(linewidth = 0.6, position = position_dodge(0.03)) +
  geom_point(size = 2.4, position = position_dodge(0.03)) +
  scale_colour_manual(values = c(col[["neutral"]], col[["base"]], col[["rf"]], col[["lr"]])) +
  scale_linetype_manual(values = c("dotted", "dashed", "solid", "longdash")) +
  scale_shape_manual(values = c(16, 17, 15, 18)) +
  scale_x_continuous(breaks = c(0.1, 0.2, 0.3, 0.5), labels = scales::label_percent()) +
  scale_y_continuous(labels = scales::label_percent(accuracy = 1)) +
  labs(x = "Budget as share of cohort commitment (\u03c1)",
       y = "Share of selected commitment\nin satisfactory projects (MSR)") + theme_paper
save_fig(p4, "Fig4_msr_by_budget")

# ---- Fig. 5. Paired differences (forest plot) --------------------------------------
cmp_lab <- c("kp_raw - random" = "Random forest vs random",
             "base_kp - random" = "Historical rule vs random",
             "kp_raw - base_kp" = "Random forest vs historical rule",
             "kp_cal_lr - base_kp" = "Logistic regression vs historical rule",
             "kp_cal - kp_raw" = "Calibration (Platt) vs raw",
             "rkp_cal_k1.0 - kp_cal" = "Robust (\u03ba = 1) vs calibrated")
f5 <- cmp |> filter(metric == "MSR") |> mutate(key = paste(A, "-", B)) |>
  filter(key %in% names(cmp_lab)) |>
  mutate(label = factor(cmp_lab[key], rev(cmp_lab)), rho = paste0("\u03c1 = ", rho),
         holm = ifelse(p_holm < 0.05, "Holm-adjusted p < 0.05", "Holm-adjusted p \u2265 0.05"))
p5 <- ggplot(f5, aes(100 * mean_diff, label, shape = holm)) +
  geom_vline(xintercept = 0, colour = col[["neutral"]], linewidth = 0.4) +
  geom_errorbarh(aes(xmin = 100 * ci_cohort_lo, xmax = 100 * ci_cohort_hi), height = 0, colour = col[["rf"]], linewidth = 0.5) +
  geom_point(size = 2.4, colour = col[["rf"]], fill = "white") +
  scale_shape_manual(values = c("Holm-adjusted p < 0.05" = 16, "Holm-adjusted p \u2265 0.05" = 21)) +
  facet_wrap(~rho, nrow = 1) +
  labs(x = "Difference in MSR, percentage points (95% cohort-bootstrap CI)", y = NULL) + theme_paper
save_fig(p5, "Fig5_paired_differences", w = 18, h = 9)

# ---- Таблиці ------------------------------------------------------------------------
t1 <- est |> filter(estimate != "3_future_cohorts_pooled") |>
  mutate(model = model_lab[model],
         estimate = recode(estimate, "1_random_5fold_cv" = "Random 5-fold CV",
                           "2_temporal_validation_in_train" = "Temporal validation within training",
                           "3b_future_cohorts_mean_over_T" = "Future cohorts (mean over T)")) |>
  select(Model = model, Estimate = estimate, AUC = auc, Brier = brier, `Log-loss` = logloss) |>
  mutate(across(where(is.numeric), \(v) sprintf("%.3f", v)))
write_csv(t1, "tables/Table1_predictive_estimates.csv")

t2 <- mtst |> filter(model %in% c("cellrate", "lr", "rf", "gbm")) |>
  select(origin, model, auc) |> mutate(model = model_lab[model], auc = sprintf("%.3f", auc)) |>
  pivot_wider(names_from = model, values_from = auc) |> rename(`Cohort T` = origin)
write_csv(t2, "tables/Table2_auc_by_cohort.csv")

pol_all <- c(random = "Random", cheapest = "Cheapest first", base_kp = "Historical rule",
             kp_raw = "Random forest (raw)", kp_cal = "Random forest (Platt)",
             rkp_cal_k1.0 = "Random forest, robust \u03ba = 1", kp_cal_lr = "Logistic regression (Platt)",
             kp_cal_gbm = "Gradient boosting (Platt)", oracle = "Oracle")
t3 <- port |> filter(policy %in% names(pol_all)) |>
  group_by(rho, policy) |>
  summarise(MSR = mean(MSR), worst = min(MSR), gap = mean(gap_share), n = mean(n_selected), .groups = "drop") |>
  mutate(cell = ifelse(is.na(gap), sprintf("%.3f (%.3f)", MSR, worst),
                       sprintf("%.3f (%.3f); gap %+.1f pp", MSR, worst, 100 * gap)),
         policy = factor(pol_all[policy], pol_all)) |>
  select(rho, policy, cell) |> arrange(policy) |>
  pivot_wider(names_from = rho, values_from = cell, names_prefix = "\u03c1 = ") |> rename(Rule = policy)
write_csv(t3, "tables/Table3_msr_ladder.csv")

t4 <- cmp |> filter(metric == "MSR") |>
  transmute(rho, Comparison = paste(A, "vs", B), `Mean diff, pp` = sprintf("%+.1f", 100 * mean_diff),
            `95% CI (cohorts)` = sprintf("[%.1f; %.1f]", 100 * ci_cohort_lo, 100 * ci_cohort_hi),
            `95% CI (projects)` = ifelse(is.na(ci_proj_lo), "\u2014", sprintf("[%.1f; %.1f]", 100 * ci_proj_lo, 100 * ci_proj_hi)),
            `Better in` = paste0(wins, "/", n_cohorts), `Wilcoxon p` = signif(wilcoxon_p, 2), `Holm p` = signif(p_holm, 2))
write_csv(t4, "tables/Table4_paired_tests.csv")

if (!is.na(f_rob)) {
  rob <- read_csv(f_rob, show_col_types = FALSE) |> filter(metric == "MSR") |>
    transmute(Variant = variant, rho, Comparison = paste(A, "vs", B),
              `Mean diff, pp` = sprintf("%+.1f", 100 * mean_diff),
              `95% CI` = sprintf("[%.1f; %.1f]", 100 * ci_cohort_lo, 100 * ci_cohort_hi),
              `Better in` = paste0(wins, "/", n_cohorts), `Holm p` = signif(p_holm, 2))
  write_csv(rob, "tables/Table5_robustness.csv")
}
cat("\nГотово: figures/ (5 рисунків, PNG + PDF), tables/ (", length(list.files("tables")), " таблиць)\n", sep = "")
