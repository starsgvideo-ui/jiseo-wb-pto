# =============================================================================
# 07_robustness.R
# JISEO / World Bank IEG — перевірки стійкості (ціль O2).
#
# Для кожного варіанта створює окрему папку robustness/<варіант>/, копіює туди
# analysis_dataset і country_indicators та проганяє 02 → 03 → 04 → 05 → 06
# з власними параметрами. Основні результати в робочій папці НЕ змінюються.
# Bootstrap RF (δ) у варіантах вимкнено заради часу: робастне правило рахується
# лише в основній специфікації.
#
# Вихід: robustness_summary_<дата>.csv — ключові порівняння для кожного варіанта
#        robustness_msr_<дата>.csv     — MSR правил драбини для кожного варіанта
# Час: ~10–15 хв на варіант (залежить від комп'ютера).
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(readr); library(tidyr) })

base_dir <- Sys.getenv("JISEO_DIR", getwd())
setwd(base_dir)
run_date <- format(Sys.Date(), "%Y-%m-%d")
rscript  <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")

variants <- tribble(
  ~name,          ~TARGET,  ~HCAL, ~FROM,  ~FEATURES, ~what,  # + необов'язковий SEED нижче
  "base",         "ms",     "3",   "2005", "v1",      "основна специфікація (без bootstrap)",
  "strict",       "strict", "3",   "2005", "v1",      "успіх = Satisfactory і вище",
  "hcal2",        "ms",     "2",   "2005", "v1",      "вікно калібрування 2 роки",
  "hcal5",        "ms",     "5",   "2005", "v1",      "вікно калібрування 5 років",
  "wdi",          "ms",     "3",   "2005", "wdi",     "+ макроознаки WDI",
  "from2001",     "ms",     "3",   "2001", "v1",      "когорти 2001–2015 (15 замість 11)",
  "seed2",        "ms",     "3",   "2005", "v1",      "інший seed моделей (20270101)",
  "seed3",        "ms",     "3",   "2005", "v1",      "інший seed моделей (20280202)"
) |> mutate(SEED = case_when(name == "seed2" ~ "20270101", name == "seed3" ~ "20280202",
                             TRUE ~ "20261125"))
only <- Sys.getenv("JISEO_VARIANTS", "")           # напр. "strict,hcal2" — лише ці варіанти
if (nzchar(only)) variants <- filter(variants, name %in% strsplit(only, ",")[[1]])

latest <- function(p, dir = ".") { f <- list.files(dir, pattern = p, full.names = TRUE)
  if (!length(f)) return(NA_character_); f[order(file.mtime(f), decreasing = TRUE)][1] }
f_ad  <- latest("^analysis_dataset_.*\\.csv$")
f_ind <- latest("^country_indicators_.*\\.csv$")
scripts <- c("02_splits.R", "03_models.R", "04_calibration.R", "05_portfolio.R", "06_stats.R")
stopifnot(all(file.exists(scripts)), !is.na(f_ad))

summary_only <- Sys.getenv("JISEO_SUMMARY_ONLY", "0") == "1"   # лише зведення наявних результатів
for (k in seq_len(nrow(variants))) {
  if (summary_only) break
  v <- variants[k, ]
  vdir <- normalizePath(file.path(base_dir, "robustness", v$name), mustWork = FALSE)
  dir.create(vdir, recursive = TRUE, showWarnings = FALSE)
  file.copy(f_ad, vdir, overwrite = TRUE)
  if (!is.na(f_ind)) file.copy(f_ind, vdir, overwrite = TRUE)
  env <- c(JISEO_DIR = vdir, JISEO_TARGET = v$TARGET, JISEO_HCAL = v$HCAL,
           JISEO_ORIGIN_FROM = v$FROM, JISEO_ORIGIN_TO = "2015",
           JISEO_FEATURES = v$FEATURES, JISEO_BOOT = "0", JISEO_OBJECTIVE = "O2",
           JISEO_SEED = v$SEED)
  cat(sprintf("\n=== %s (%s) — %s ===\n", v$name, v$what, format(Sys.time(), "%H:%M")))
  for (s in scripts) {
    cat("  ", s, "... ")
    do.call(Sys.setenv, as.list(env))               # дочірній процес успадковує змінні
    out <- suppressWarnings(system2(rscript, shQuote(normalizePath(s)), stdout = TRUE, stderr = TRUE))
    writeLines(out, file.path(vdir, paste0("console_", sub("\\.R$", "", s), ".txt")))
    st <- attr(out, "status")
    if (!is.null(st) && st != 0) { cat("ПОМИЛКА — див.", file.path(vdir, paste0("console_", sub("\\.R$", "", s), ".txt")), "\n"); break }
    cat("ok\n")
  }
}

Sys.unsetenv(c("JISEO_TARGET", "JISEO_HCAL", "JISEO_ORIGIN_FROM", "JISEO_ORIGIN_TO",
               "JISEO_FEATURES", "JISEO_BOOT", "JISEO_OBJECTIVE", "JISEO_SEED"))
Sys.setenv(JISEO_DIR = base_dir)
setwd(base_dir)

# ---- Зведення ---------------------------------------------------------------------
key <- tribble(~A, ~B,
  "kp_raw",  "random",
  "kp_raw",  "base_kp",
  "base_kp", "random",
  "kp_cal",  "kp_raw")
summ <- list(); msr <- list()
for (k in seq_len(nrow(variants))) {
  v <- variants[k, ]; vdir <- file.path(base_dir, "robustness", v$name)
  f_s <- latest("^stats_comparisons_O2_.*\\.csv$", vdir)
  f_p <- latest("^portfolio_summary_O2_.*\\.csv$", vdir)
  f_m <- latest("^metrics_estimates_.*\\.csv$", vdir)
  if (is.na(f_s) || is.na(f_p)) { cat("Немає результатів для", v$name, "\n"); next }
  st <- read_csv(f_s, show_col_types = FALSE)
  summ[[v$name]] <- st |> semi_join(key, by = c("A", "B")) |>
    mutate(variant = v$name, what = v$what) |>
    select(variant, what, metric, rho, A, B, mean_diff, ci_cohort_lo, ci_cohort_hi,
           wins, n_cohorts, wilcoxon_p, p_holm)
  auc <- if (!is.na(f_m)) read_csv(f_m, show_col_types = FALSE) |>
    filter(estimate == "3b_future_cohorts_mean_over_T") |> select(model, auc) else NULL
  msr[[v$name]] <- read_csv(f_p, show_col_types = FALSE) |>
    filter(policy %in% c("random", "base_kp", "kp_raw", "kp_cal", "kp_cal_lr", "kp_cal_gbm")) |>
    select(rho, policy, MSR) |> mutate(variant = v$name,
      rf_auc_future = if (!is.null(auc)) auc$auc[auc$model == "rf"] else NA_real_)
}
summ <- bind_rows(summ); msr <- bind_rows(msr)
write_csv(summ, sprintf("robustness_summary_%s.csv", run_date))
write_csv(msr,  sprintf("robustness_msr_%s.csv", run_date))

cat("\n==== MSR: різниці, п. п. (основна метрика) ====\n")
print(summ |> filter(metric == "MSR", rho %in% c(0.1, 0.3)) |>
        transmute(variant, rho, comparison = paste(A, "-", B), diff = round(100 * mean_diff, 1),
                  ci = sprintf("[%.1f; %.1f]", 100 * ci_cohort_lo, 100 * ci_cohort_hi),
                  wins = paste0(wins, "/", n_cohorts), p_holm = signif(p_holm, 2)), n = 100, width = 200)
cat("\nГотово: robustness_summary_", run_date, ".csv\n", sep = "")
