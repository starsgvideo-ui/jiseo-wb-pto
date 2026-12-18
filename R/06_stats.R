# =============================================================================
# 06_stats.R
# JISEO / World Bank IEG — статистична перевірка сходинок драбини (ціль O2).
#
# Вхід:  portfolio_results_<ціль>_<тег>.csv, portfolio_selected_<ціль>_<тег>.csv (05)
#        calibrated_<тег>.csv (04), model_dataset_<дата>.csv (вартість)
# Вихід: stats_comparisons_<ціль>_<тег>.csv — порівняння правил: середня різниця,
#                                             95% ДІ (два способи), Wilcoxon, Holm
#        stats_stability_<ціль>_<тег>.csv   — стабільність між когортами (RQ3)
#        stats_overlap_<ціль>_<тег>.csv     — Jaccard складу портфелів
#        log_06_stats_<ціль>_<тег>.txt
#
# Одиниця аналізу — когорта (origin T, 11 штук). Для кожної пари правил (A, B) і ρ:
#   d_T = metric_A(T) − metric_B(T)
#   • середня різниця і 95% ДІ: bootstrap когорт (перевибірка 11 когорт, 10 000 разів)
#   • 95% ДІ «шуму результатів»: bootstrap проєктів усередині кожної когорти при
#     ФІКСОВАНИХ портфелях (мультиноміальні ваги), різниця середнього MSR за когортами
#   • Wilcoxon signed-rank (двосторонній) по 11 різницях
#   • поправка Holm на всі порівняння основної метрики (сім'я = пари × ρ)
# Основна метрика — MSR; для калібрування додатково gap_share (обіцяно − отримано).
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(readr); library(tidyr) })

base_dir <- Sys.getenv("JISEO_DIR", getwd())
setwd(base_dir)
feature_set <- Sys.getenv("JISEO_FEATURES", "v1")
objective   <- Sys.getenv("JISEO_OBJECTIVE", "O2")
seed <- 20261125; B_boot <- 10000; B_proj <- 2000

latest <- function(p) { f <- list.files(pattern = p); if (!length(f)) return(NA_character_)
  f[order(file.mtime(f), decreasing = TRUE)][1] }
f_res <- latest(sprintf("^portfolio_results_%s_%s_.*\\.csv$", objective, feature_set))
if (is.na(f_res)) stop("Немає portfolio_results_", objective, "_", feature_set, "_*.csv — запустіть 05_portfolio.R")
tag   <- sub("^portfolio_results_(.*)\\.csv$", "\\1", f_res)
f_sel <- sprintf("portfolio_selected_%s.csv", tag)
f_cal <- sprintf("calibrated_%s.csv", sub(paste0("^", objective, "_"), "", tag))
f_ds  <- latest("^model_dataset_.*\\.csv$")
cat("Вхід:", f_res, "|", f_sel, "|", f_cal, "\n")

res <- read_csv(f_res, show_col_types = FALSE)
sel <- read_csv(f_sel, show_col_types = FALSE)
y_c <- read_csv(f_cal, show_col_types = FALSE) |> distinct(origin, id_project, target_y) |>
  left_join(read_csv(f_ds, show_col_types = FALSE, na = "") |> select(id_project, cost_usd),
            by = "id_project")

# ---- Пари для порівняння ---------------------------------------------------------
pairs <- tribble(
  ~A,             ~B,         ~question,
  "base_kp",      "random",   "цінність історичного правила (без ML)",
  "kp_raw",       "random",   "цінність ML-прогнозу проти випадкового",
  "kp_raw",       "base_kp",  "додаткова цінність ML понад історичне правило",
  "kp_cal",       "kp_raw",   "вплив калібрування (Platt) на портфель",
  "rkp_cal_k1.0", "kp_cal",   "вплив робастності (κ = 1)",
  "kp_cal_lr",    "base_kp",  "LR понад історичне правило (стійкість)",
  "kp_cal_gbm",   "base_kp",  "GBM понад історичне правило (стійкість)",
  "cheapest",     "random",   "довідка: спочатку найдешевші"
)

# ---- Bootstrap проєктів при фіксованих портфелях ------------------------------------
# Для когорти T і портфеля z: MSR_b = Σ w y c z / Σ w c z, w ~ Multinomial(n, 1/n).
# Random має лише середні метрики — для нього цей ДІ не рахується.
set.seed(seed)
cohorts <- split(y_c, y_c$origin)
W <- lapply(cohorts, \(x) matrix(rmultinom(B_proj, nrow(x), rep(1 / nrow(x), nrow(x))), nrow = nrow(x)))
msr_boot <- function(T, rho, policy) {
  x <- cohorts[[as.character(T)]]
  ids <- sel$id_project[sel$origin == T & sel$rho == rho & sel$policy == policy]
  z <- as.numeric(x$id_project %in% ids)
  w <- W[[as.character(T)]]
  colSums(w * (x$target_y * x$cost_usd * z)) / pmax(colSums(w * (x$cost_usd * z)), 1e-9)
}

set.seed(seed)
cmp <- list()
for (rho in sort(unique(res$rho))) for (k in seq_len(nrow(pairs))) {
  A <- pairs$A[k]; B <- pairs$B[k]
  for (metric in c("MSR", "gap_share")) {
    if (metric == "gap_share" && !(A %in% c("kp_cal", "kp_raw") && B %in% c("kp_cal", "kp_raw"))) next
    wa <- res |> filter(rho == !!rho, policy == A) |> select(origin, a = all_of(metric))
    wb <- res |> filter(rho == !!rho, policy == B) |> select(origin, b = all_of(metric))
    d  <- inner_join(wa, wb, by = "origin") |> mutate(d = a - b) |> arrange(origin)
    if (nrow(d) < 2) next
    bm <- replicate(B_boot, mean(sample(d$d, replace = TRUE)))
    # якщо всі різниці нульові (однакові портфелі) — тест не визначений, p = 1
    wt <- if (all(abs(d$d) < 1e-12)) list(p.value = 1) else
      suppressWarnings(wilcox.test(d$d, mu = 0, exact = NULL))
    ci_proj <- c(NA_real_, NA_real_)
    if (metric == "MSR" && A != "random" && B != "random") {
      dp <- rowMeans(sapply(d$origin, \(T) msr_boot(T, rho, A) - msr_boot(T, rho, B)))
      ci_proj <- quantile(dp, c(0.025, 0.975), names = FALSE)
    }
    cmp[[length(cmp) + 1]] <- tibble(
      rho = rho, metric = metric, A = A, B = B, question = pairs$question[k],
      n_cohorts = nrow(d), mean_diff = mean(d$d), median_diff = median(d$d),
      ci_cohort_lo = quantile(bm, 0.025, names = FALSE), ci_cohort_hi = quantile(bm, 0.975, names = FALSE),
      ci_proj_lo = ci_proj[1], ci_proj_hi = ci_proj[2],
      wins = sum(d$d > 0), losses = sum(d$d < 0), ties = sum(d$d == 0),
      wilcoxon_p = wt$p.value)
  }
}
cmp <- bind_rows(cmp)
# Holm у межах кожної метрики (сім'я — усі пари × ρ)
cmp <- cmp |> group_by(metric) |> mutate(p_holm = p.adjust(wilcoxon_p, method = "holm")) |> ungroup() |>
  mutate(signif_holm_05 = p_holm < 0.05)
write_csv(cmp, sprintf("stats_comparisons_%s.csv", tag))

# ---- Стабільність між когортами (RQ3) ---------------------------------------------
stab <- res |> filter(!is.na(rung) | policy %in% c("kp_cal_lr", "kp_cal_gbm", "sort_raw")) |>
  group_by(rho, policy) |>
  summarise(rung = first(rung), MSR_mean = mean(MSR), MSR_sd = sd(MSR), MSR_min = min(MSR),
            MSR_p10 = quantile(MSR, 0.1, names = FALSE), NRegret_m_mean = mean(NRegret_m),
            NRegret_m_sd = sd(NRegret_m), NRegret_m_max = max(NRegret_m), .groups = "drop") |>
  arrange(rho, rung, policy)
write_csv(stab, sprintf("stats_stability_%s.csv", tag))

# ---- Перетин складу портфелів (Jaccard) -------------------------------------------
jacc <- function(a, b) { u <- length(union(a, b)); if (u == 0) NA_real_ else length(intersect(a, b)) / u }
ov_pairs <- list(c("kp_raw", "kp_cal"), c("kp_cal", "rkp_cal_k1.0"), c("kp_raw", "base_kp"),
                 c("kp_raw", "kp_cal_lr"), c("kp_raw", "sort_raw"))
ov <- bind_rows(lapply(ov_pairs, \(p) sel |> distinct(origin, rho) |> rowwise() |>
  mutate(A = p[1], B = p[2],
         jaccard = jacc(sel$id_project[sel$origin == origin & sel$rho == rho & sel$policy == p[1]],
                        sel$id_project[sel$origin == origin & sel$rho == rho & sel$policy == p[2]])) |>
  ungroup())) |>
  group_by(rho, A, B) |> summarise(jaccard_mean = mean(jaccard), jaccard_min = min(jaccard), .groups = "drop")
write_csv(ov, sprintf("stats_overlap_%s.csv", tag))

# ---- Друк --------------------------------------------------------------------------
fmt <- cmp |> filter(metric == "MSR") |>
  transmute(rho, comparison = paste(A, "-", B),
            diff_pp = round(100 * mean_diff, 1),
            ci_cohort = sprintf("[%.1f; %.1f]", 100 * ci_cohort_lo, 100 * ci_cohort_hi),
            ci_proj = ifelse(is.na(ci_proj_lo), "—", sprintf("[%.1f; %.1f]", 100 * ci_proj_lo, 100 * ci_proj_hi)),
            wins = paste0(wins, "/", n_cohorts), p = signif(wilcoxon_p, 2), p_holm = signif(p_holm, 2))
cat("\n==== MSR: різниця, п. п. (A − B), 95% ДІ, Wilcoxon, Holm ====\n")
print(fmt, n = 100, width = 200)
cat("\n==== gap_share: калібрування (kp_cal − kp_raw), п. п. ====\n")
print(cmp |> filter(metric == "gap_share") |>
        transmute(rho, diff_pp = round(100 * mean_diff, 1),
                  ci = sprintf("[%.1f; %.1f]", 100 * ci_cohort_lo, 100 * ci_cohort_hi),
                  p = signif(wilcoxon_p, 2), p_holm = signif(p_holm, 2)), width = 200)
cat("\n==== Jaccard складу портфелів (середнє за когортами) ====\n")
print(ov |> mutate(across(where(is.double) & !rho, \(v) round(v, 3))), n = 40)

writeLines(c(paste("input:", f_res), paste("B_boot:", B_boot, "| B_proj:", B_proj, "| seed:", seed),
             capture.output(print(fmt, n = 100, width = 200)),
             capture.output(print(stab, n = 100, width = 200)),
             capture.output(sessionInfo())),
           sprintf("log_06_stats_%s.txt", tag))
cat("\nГотово: stats_comparisons_", tag, ".csv\n", sep = "")
