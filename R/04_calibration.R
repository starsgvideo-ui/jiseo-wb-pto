# =============================================================================
# 04_calibration.R
# JISEO / World Bank IEG — Етап 2а: калібрування ймовірностей і невизначеність.
#
# Вхід:  predictions_<набір>_<дата>.csv    (з 03_models.R; ролі cal і test)
#        bootstrap_rf_<набір>_<дата>.csv   (з 03_models.R; для δ_i, необов'язково)
# Вихід: calibrated_<тег>.csv          — тест-когорти: p_raw, q_platt, q_iso (+ δ для rf)
#        calibration_metrics_<тег>.csv — Brier, log-loss, ECE, середня q − частка успіху
#                                        за origin × модель × калібратор
#        calibration_summary_<тег>.csv — середні за origin
#        reliability_<тег>.csv         — дані для кривих надійності (10 рівнонаповнених бінів)
#        log_04_calibration_<тег>.txt
#
# Калібратори (розділ 3.3, рівняння (5)) навчаються ЛИШЕ на ролі cal(T):
#   platt — логістична регресія y ~ logit(p̂)
#   iso   — ізотонічна регресія (монотонна ступінчаста функція)
# δ_i (рівняння (6)) — половина 90%-ного розмаху bootstrap-ймовірностей RF після
# калібрування кожної bootstrap-копії власним калібратором на cal(T).
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(readr); library(tidyr) })

base_dir <- Sys.getenv("JISEO_DIR", getwd())
setwd(base_dir)
feature_set <- Sys.getenv("JISEO_FEATURES", "v1")

latest <- function(p) { f <- list.files(pattern = p); if (!length(f)) return(NA_character_)
  f[order(file.mtime(f), decreasing = TRUE)][1] }
f_pred <- latest(sprintf("^predictions_%s_.*\\.csv$", feature_set))
if (is.na(f_pred)) stop("Не знайдено predictions_", feature_set, "_*.csv — спершу запустіть 03_models.R")
tag    <- sub("^predictions_(.*)\\.csv$", "\\1", f_pred)
f_boot <- sprintf("bootstrap_rf_%s.csv", tag)
cat("Прогнози:", f_pred, "\nBootstrap:", if (file.exists(f_boot)) f_boot else "немає", "\n")

pred <- read_csv(f_pred, show_col_types = FALSE)

# ---- Калібратори ---------------------------------------------------------------
clip  <- function(p, e = 1e-6) pmin(pmax(p, e), 1 - e)
fit_platt <- function(p, y) {
  if (sd(p) < 1e-12) return(list(const = mean(y)))
  m <- suppressWarnings(glm(y ~ qlogis(clip(p)), family = binomial()))
  list(a = coef(m)[1], b = coef(m)[2])
}
apply_platt <- function(cf, p) {
  if (!is.null(cf$const)) return(rep(cf$const, length(p)))
  plogis(cf$a + cf$b * qlogis(clip(p)))
}
fit_iso <- function(p, y) {
  if (sd(p) < 1e-12) return(list(const = mean(y)))
  ir <- isoreg(p, y)
  xs <- if (ir$isOrd) ir$x else ir$x[ir$ord]
  list(x = xs, y = ir$yf)
}
apply_iso <- function(cf, p) {
  if (!is.null(cf$const)) return(rep(cf$const, length(p)))
  # ступінчаста функція; за межами діапазону cal — крайні значення
  ux <- !duplicated(cf$x, fromLast = TRUE)
  approx(cf$x[ux], cf$y[ux], xout = p, method = "constant", rule = 2, f = 0, ties = "ordered")$y
}

# ---- Метрики -------------------------------------------------------------------
auc <- function(y, p) {
  if (length(unique(y)) < 2) return(NA_real_)
  r <- rank(p); n1 <- sum(y == 1); n0 <- sum(y == 0)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}
ece <- function(y, p, M = 10) {
  b <- cut(rank(p, ties.method = "first"), breaks = M, labels = FALSE)
  sum(tapply(seq_along(y), b, \(i) length(i) * abs(mean(y[i]) - mean(p[i])))) / length(y)
}
metr <- function(y, p) tibble(n = length(y), base_rate = mean(y), mean_q = mean(p),
                              gap_in_large = mean(p) - mean(y), auc = auc(y, p),
                              brier = mean((p - y)^2),
                              logloss = -mean(y * log(clip(p)) + (1 - y) * log(1 - clip(p))),
                              ece = ece(y, p))

# ---- 1. Калібрування точкових прогнозів ------------------------------------------
cal_out <- pred |>
  group_by(origin, model) |>
  group_modify(\(x, k) {
    cx <- filter(x, role == "cal"); tx <- filter(x, role == "test")
    cp <- fit_platt(cx$p_raw, cx$target_y); ci <- fit_iso(cx$p_raw, cx$target_y)
    tibble(id_project = tx$id_project, target_y = tx$target_y, p_raw = tx$p_raw,
           q_platt = apply_platt(cp, tx$p_raw), q_iso = apply_iso(ci, tx$p_raw))
  }) |> ungroup()

# ---- 2. Bootstrap δ_i для RF -------------------------------------------------------
if (file.exists(f_boot)) {
  boot <- read_csv(f_boot, show_col_types = FALSE) |>
    left_join(pred |> distinct(origin, id_project, role, target_y),
              by = c("origin", "id_project", "role"))
  bq <- boot |>
    group_by(origin, b) |>
    group_modify(\(x, k) {
      cx <- filter(x, role == "cal"); tx <- filter(x, role == "test")
      tibble(id_project = tx$id_project, p_b = tx$p_raw,
             q_platt_b = apply_platt(fit_platt(cx$p_raw, cx$target_y), tx$p_raw),
             q_iso_b   = apply_iso(fit_iso(cx$p_raw, cx$target_y), tx$p_raw))
    }) |> ungroup()
  half90 <- function(v) (quantile(v, 0.95, names = FALSE) - quantile(v, 0.05, names = FALSE)) / 2
  delta <- bq |> group_by(origin, id_project) |>
    summarise(n_boot = n(), delta_raw = half90(p_b), delta_platt = half90(q_platt_b),
              delta_iso = half90(q_iso_b), .groups = "drop") |>
    mutate(model = "rf")
  cal_out <- cal_out |> left_join(delta, by = c("origin", "model", "id_project"))
  cat("δ_i (RF, Platt): медіана", round(median(delta$delta_platt), 4),
      "| P90", round(quantile(delta$delta_platt, 0.9), 4), "\n")
}
write_csv(cal_out, sprintf("calibrated_%s.csv", tag))

# ---- 3. Метрики до і після калібрування --------------------------------------------
long <- cal_out |>
  select(origin, model, id_project, target_y, raw = p_raw, platt = q_platt, iso = q_iso) |>
  pivot_longer(c(raw, platt, iso), names_to = "calibrator", values_to = "q")

cm <- long |> group_by(origin, model, calibrator) |>
  group_modify(\(x, k) metr(x$target_y, x$q)) |> ungroup()
write_csv(cm, sprintf("calibration_metrics_%s.csv", tag))

summ <- cm |> mutate(abs_gap = abs(gap_in_large)) |>
  group_by(model, calibrator) |>
  summarise(across(c(gap_in_large, abs_gap, auc, brier, logloss, ece), \(v) mean(v, na.rm = TRUE)),
            .groups = "drop") |>
  mutate(calibrator = factor(calibrator, c("raw", "platt", "iso"))) |>
  arrange(model, calibrator) |>
  mutate(across(where(is.numeric), \(v) round(v, 4)))
write_csv(summ, sprintf("calibration_summary_%s.csv", tag))

# ---- 4. Дані для кривих надійності (усі когорти разом) -----------------------------
rel <- long |> group_by(model, calibrator) |>
  mutate(bin = cut(rank(q, ties.method = "first"), breaks = 10, labels = FALSE)) |>
  group_by(model, calibrator, bin) |>
  summarise(n = n(), mean_q = mean(q), obs_rate = mean(target_y),
            se = sqrt(obs_rate * (1 - obs_rate) / n), .groups = "drop")
write_csv(rel, sprintf("reliability_%s.csv", tag))

cat("\n==== Калібрування: середнє за 11 когортами ====\n")
cat("gap_in_large = середня q − фактична частка успіхів (>0 — модель обіцяє забагато)\n")
print(summ, n = 40, width = 200)

writeLines(c(paste("input:", f_pred), paste("bootstrap:", file.exists(f_boot)),
             capture.output(print(summ, n = 40, width = 200)),
             capture.output(sessionInfo())),
           sprintf("log_04_calibration_%s.txt", tag))
cat("\nГотово: calibrated_", tag, ".csv\n", sep = "")
