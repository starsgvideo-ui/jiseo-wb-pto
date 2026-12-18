# =============================================================================
# 03_models.R
# JISEO / World Bank IEG — Етап 1 (RQ1): прогноз успіху на майбутніх когортах.
#
# Вхід:  model_dataset_<дата>.csv, splits_<дата>.csv   (з 02_splits.R)
# Вихід: predictions_<дата>.csv     — сирі ймовірності p̂ для ролей cal і test
#                                      (origin, id_project, role, model, p_raw)
#        metrics_test_<дата>.csv    — AUC, Brier, log-loss, ECE на тест-когорті
#                                      для кожного origin і моделі
#        metrics_estimates_<дата>.csv — три оцінки якості кожної моделі:
#                                      random 5-fold CV / темпоральна валідація
#                                      всередині train / справжні майбутні когорти
#        tuning_<дата>.csv          — обрані гіперпараметри за кожним origin
#        log_03_models_<дата>.txt
#
# Моделі (усі навчаються на train(T); калібрування — у 04_calibration.R):
#   prior    — частка успіхів у train (константа)
#   cellrate — згладжена частка успіхів у комірці регіон × practice group за I_T
#   lr       — логістична регресія (аналог Geli et al., 2014)
#   rf       — random forest (ranger)
#   gbm      — gradient boosting (gbm)
# Гіперпараметри RF/GBM обираються за log-loss на внутрішній темпоральній
# валідації: останні 3 роки оцінювань усередині train(T).
# =============================================================================

need <- c("dplyr", "readr", "tidyr", "ranger", "gbm")
miss <- need[!vapply(need, requireNamespace, logical(1), quietly = TRUE)]
if (length(miss)) install.packages(miss)
suppressPackageStartupMessages({
  library(dplyr); library(readr); library(tidyr); library(ranger); library(gbm)
})

# ---- Налаштування ------------------------------------------------------------
base_dir <- Sys.getenv("JISEO_DIR", getwd())
setwd(base_dir)
run_date <- format(Sys.Date(), "%Y-%m-%d")
# Набір ознак: "v1" (основна специфікація, без макро), "wdi" (+ WDI), "all" (+ WDI + WGI)
feature_set <- Sys.getenv("JISEO_FEATURES", "v1")
stopifnot(feature_set %in% c("v1", "wdi", "all"))
tag      <- paste0(feature_set, "_", run_date)              # суфікс усіх вихідних файлів
n_boot   <- as.integer(Sys.getenv("JISEO_BOOT", "30"))      # bootstrap-повтори RF для δ_i (0 = без)
boot_trees <- 300
seed     <- as.integer(Sys.getenv("JISEO_SEED", "20261125"))   # змінюється лише в перевірках стійкості
set.seed(seed)
h_inner  <- 3      # роки внутрішньої валідації в train
min_lvl  <- 30     # рідкісні категорії (< 30 у train) -> "other"
m_smooth <- 10     # згладжування для cellrate
grid_rf  <- c(10, 50, 100)            # min.node.size
grid_gbm <- c(2, 4)                   # interaction.depth
gbm_ntrees_max <- 1500; gbm_shrink <- 0.02

latest <- function(p) { f <- list.files(pattern = p); f[order(file.mtime(f), decreasing = TRUE)][1] }
d      <- read_csv(latest("^model_dataset_.*\\.csv$"), show_col_types = FALSE, guess_max = 20000)
splits <- read_csv(latest("^splits_\\d.*\\.csv$"),     show_col_types = FALSE)

cat_vars <- c("feat_region", "feat_agreement_type", "feat_instrument", "feat_practice_group",
              "feat_global_practice", "feat_country_lending_group")
num_vars <- c("feat_log_cost", "feat_cofin_share", "feat_cofin_missing", "feat_approval_month_fy",
              "feat_sector1_pct", "feat_n_sectors", "feat_blend_ibrd_ida",
              "hist_country_rate", "hist_country_log_n", "hist_region_rate", "hist_gp_rate",
              "hist_sector1_rate", "hist_instrument_rate", "hist_global_rate",
              switch(feature_set,
                     v1  = character(0),
                     wdi = grep("^macro_(gdp|inflation|population|ext_debt|wdi)", names(d), value = TRUE),
                     all = grep("^macro_", names(d), value = TRUE)))
cat("Набір ознак:", feature_set, "| Ознак:", length(cat_vars), "категоріальних +", length(num_vars), "числових\n")

# ---- Підготовка ознак: параметри беруться ЛИШЕ з навчальної вибірки ----------
fit_prep <- function(tr) {
  list(
    # рівні з >= min_lvl спостережень; "other" — лише якщо в train є рідкісні рівні
    levels = lapply(setNames(cat_vars, cat_vars), \(v) {
      tab <- table(tr[[v]]); keep <- names(tab)[tab >= min_lvl]
      if (any(tab < min_lvl)) c(keep, "other") else keep }),
    # куди відносити нові (невідомі в train) значення
    fallback = lapply(setNames(cat_vars, cat_vars), \(v) {
      tab <- table(tr[[v]]); if (any(tab < min_lvl)) "other" else names(which.max(tab)) }),
    # медіана з train; якщо в train ознака ще зовсім відсутня (напр. WGI до 1996) — 0
    medians = vapply(num_vars, \(v) { m <- median(tr[[v]], na.rm = TRUE); if (is.na(m)) 0 else m }, numeric(1))
  )
}
apply_prep <- function(df, pp) {
  out <- df[, c("id_project", "target_y")]
  for (v in cat_vars) {
    x <- ifelse(df[[v]] %in% pp$levels[[v]], df[[v]], pp$fallback[[v]])
    out[[v]] <- factor(x, levels = pp$levels[[v]])
  }
  for (v in num_vars) out[[v]] <- ifelse(is.na(df[[v]]), pp$medians[[v]], df[[v]])
  out
}

# ---- Метрики -----------------------------------------------------------------
clip <- function(p) pmin(pmax(p, 1e-6), 1 - 1e-6)
auc  <- function(y, p) {
  if (length(unique(y)) < 2) return(NA_real_)
  r <- rank(p); n1 <- sum(y == 1); n0 <- sum(y == 0)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}
brier   <- function(y, p) mean((p - y)^2)
logloss <- function(y, p) { p <- clip(p); -mean(y * log(p) + (1 - y) * log(1 - p)) }
ece     <- function(y, p, M = 10) {          # рівнонаповнені біни, рівняння (15)
  b <- cut(rank(p, ties.method = "first"), breaks = M, labels = FALSE)
  sum(tapply(seq_along(y), b, \(i) length(i) * abs(mean(y[i]) - mean(p[i])))) / length(y)
}
metr <- function(y, p) tibble(n = length(y), base_rate = mean(y), mean_p = mean(p),
                              auc = auc(y, p), brier = brier(y, p),
                              logloss = logloss(y, p), ece = ece(y, p))

# ---- Навчання моделей --------------------------------------------------------
# Формула для конкретної навчальної вибірки: категоріальні ознаки з одним рівнем
# (напр. Global Practice = "pre-GP" у ранніх когортах) виключаються
fml_for <- function(tr) {
  cv <- cat_vars[vapply(cat_vars, \(v) nlevels(droplevels(tr[[v]])) > 1, logical(1))]
  as.formula(paste("target_y ~", paste(c(cv, num_vars), collapse = " + ")))
}

fit_lr <- function(tr) suppressWarnings(glm(fml_for(tr), data = tr, family = binomial()))
pred_lr <- function(m, nd) as.numeric(suppressWarnings(predict(m, nd, type = "response")))

fit_rf <- function(tr, mns) ranger(fml_for(tr), data = mutate(tr, target_y = factor(target_y)),
                                   num.trees = 500, min.node.size = mns,
                                   probability = TRUE, seed = seed, num.threads = 2)
pred_rf <- function(m, nd) predict(m, nd)$predictions[, "1"]

fit_gbm <- function(tr, depth, nt) gbm(fml_for(tr), data = as.data.frame(tr), distribution = "bernoulli",
                                       n.trees = nt, interaction.depth = depth,
                                       shrinkage = gbm_shrink, bag.fraction = 0.8,
                                       n.minobsinnode = 20, verbose = FALSE)
pred_gbm <- function(m, nd, nt) predict(m, as.data.frame(nd), n.trees = nt, type = "response")

cellrate_fit <- function(info) {
  g <- mean(info$target_y)
  info |> group_by(feat_region, feat_practice_group) |>
    summarise(n = n(), s = sum(target_y), .groups = "drop") |>
    mutate(p = (s + m_smooth * g) / (n + m_smooth)) |>
    select(feat_region, feat_practice_group, p) |>
    list(tab = _, g = g)
}
cellrate_pred <- function(cf, nd) {
  nd |> select(feat_region, feat_practice_group) |>
    left_join(cf$tab, by = c("feat_region", "feat_practice_group")) |>
    mutate(p = coalesce(p, cf$g)) |> pull(p)
}

# ---- Цикл за origin ----------------------------------------------------------
origins <- sort(unique(splits$origin))
preds <- list(); tuning <- list(); inner_est <- list(); boot <- list()

for (T in origins) {
  t0 <- Sys.time()
  ids <- splits |> filter(origin == T)
  tr_raw  <- d |> semi_join(filter(ids, role == "train"), by = "id_project")
  cal_raw <- d |> semi_join(filter(ids, role == "cal"),   by = "id_project")
  te_raw  <- d |> semi_join(filter(ids, role == "test"),  by = "id_project")

  # --- внутрішня темпоральна валідація для гіперпараметрів
  cut_e <- max(tr_raw$time_evaluation_fy) - h_inner
  itr_raw <- filter(tr_raw, time_evaluation_fy <= cut_e)
  iva_raw <- filter(tr_raw, time_evaluation_fy >  cut_e)
  ipp <- fit_prep(itr_raw); itr <- apply_prep(itr_raw, ipp); iva <- apply_prep(iva_raw, ipp)

  rf_scores <- sapply(grid_rf, \(mns) logloss(iva$target_y, pred_rf(fit_rf(itr, mns), iva)))
  best_mns  <- grid_rf[which.min(rf_scores)]

  gbm_res <- lapply(grid_gbm, \(dep) {
    m <- fit_gbm(itr, dep, gbm_ntrees_max)
    steps <- seq(100, gbm_ntrees_max, by = 100)
    ll <- sapply(steps, \(nt) logloss(iva$target_y, pred_gbm(m, iva, nt)))
    tibble(depth = dep, ntrees = steps[which.min(ll)], ll = min(ll))
  }) |> bind_rows()
  best_gbm <- gbm_res[which.min(gbm_res$ll), ]

  # оцінки якості на внутрішній валідації (обрані конфігурації)
  lr_i <- fit_lr(itr)
  inner_est[[as.character(T)]] <- bind_rows(
    metr(iva$target_y, rep(mean(itr$target_y), nrow(iva))) |> mutate(model = "prior"),
    metr(iva$target_y, cellrate_pred(cellrate_fit(itr_raw), iva_raw)) |> mutate(model = "cellrate"),
    metr(iva$target_y, pred_lr(lr_i, iva)) |> mutate(model = "lr"),
    metr(iva$target_y, pred_rf(fit_rf(itr, best_mns), iva)) |> mutate(model = "rf"),
    metr(iva$target_y, pred_gbm(fit_gbm(itr, best_gbm$depth, best_gbm$ntrees), iva, best_gbm$ntrees)) |>
      mutate(model = "gbm")
  ) |> mutate(origin = T)

  # --- фінальні моделі на всьому train(T)
  pp <- fit_prep(tr_raw)
  tr <- apply_prep(tr_raw, pp); cal <- apply_prep(cal_raw, pp); te <- apply_prep(te_raw, pp)
  m_lr  <- fit_lr(tr)
  m_rf  <- fit_rf(tr, best_mns)
  m_gbm <- fit_gbm(tr, best_gbm$depth, best_gbm$ntrees)
  cf    <- cellrate_fit(bind_rows(tr_raw, cal_raw))     # cellrate: уся інформація I_T

  for (role in c("cal", "test")) {
    nd  <- if (role == "cal") cal else te
    ndr <- if (role == "cal") cal_raw else te_raw
    base <- tibble(origin = T, role = role, id_project = nd$id_project, target_y = nd$target_y)
    preds[[paste(T, role)]] <- bind_rows(
      mutate(base, model = "prior",    p_raw = mean(tr$target_y)),
      mutate(base, model = "cellrate", p_raw = cellrate_pred(cf, ndr)),
      mutate(base, model = "lr",       p_raw = pred_lr(m_lr, nd)),
      mutate(base, model = "rf",       p_raw = pred_rf(m_rf, nd)),
      mutate(base, model = "gbm",      p_raw = pred_gbm(m_gbm, nd, best_gbm$ntrees))
    )
  }
  # --- bootstrap RF для невизначеності прогнозу δ_i (рівняння (6))
  if (n_boot > 0) {
    set.seed(seed + T)
    bl <- lapply(seq_len(n_boot), \(b) {
      idx <- sample.int(nrow(tr), nrow(tr), replace = TRUE)
      mb <- ranger(fml_for(tr), data = mutate(tr[idx, ], target_y = factor(target_y)),
                   num.trees = boot_trees, min.node.size = best_mns,
                   probability = TRUE, seed = seed + T * 1000 + b, num.threads = 2)
      bind_rows(
        tibble(origin = T, role = "cal",  id_project = cal$id_project, b = b, p_raw = pred_rf(mb, cal)),
        tibble(origin = T, role = "test", id_project = te$id_project,  b = b, p_raw = pred_rf(mb, te)))
    })
    boot[[as.character(T)]] <- bind_rows(bl)
  }
  tuning[[as.character(T)]] <- tibble(origin = T, rf_min_node = best_mns,
                                      gbm_depth = best_gbm$depth, gbm_ntrees = best_gbm$ntrees,
                                      n_train = nrow(tr), n_cal = nrow(cal), n_test = nrow(te))
  cat(sprintf("T = %d: train %d, cal %d, test %d | rf mns %d | gbm d%d n%d | %.0f c\n",
              T, nrow(tr), nrow(cal), nrow(te), best_mns, best_gbm$depth, best_gbm$ntrees,
              as.numeric(difftime(Sys.time(), t0, units = "secs"))))
}

pred_df <- bind_rows(preds) |> select(origin, role, id_project, model, target_y, p_raw)
write_csv(pred_df, sprintf("predictions_%s.csv", tag))
if (n_boot > 0) write_csv(bind_rows(boot), sprintf("bootstrap_rf_%s.csv", tag))
write_csv(bind_rows(tuning), sprintf("tuning_%s.csv", tag))

# ---- Метрики на майбутніх когортах -------------------------------------------
test_pred <- filter(pred_df, role == "test")
m_by_T <- test_pred |> group_by(origin, model) |>
  group_modify(\(x, k) metr(x$target_y, x$p_raw)) |> ungroup()
write_csv(m_by_T, sprintf("metrics_test_%s.csv", tag))

pooled_future <- test_pred |> group_by(model) |>
  group_modify(\(x, k) metr(x$target_y, x$p_raw)) |> ungroup() |>
  mutate(estimate = "3_future_cohorts_pooled")
mean_by_T <- m_by_T |> group_by(model) |>
  summarise(across(c(auc, brier, logloss, ece), \(x) mean(x, na.rm = TRUE))) |>
  mutate(estimate = "3b_future_cohorts_mean_over_T")
inner_mean <- bind_rows(inner_est) |> group_by(model) |>
  summarise(across(c(auc, brier, logloss, ece), \(x) mean(x, na.rm = TRUE))) |>
  mutate(estimate = "2_temporal_validation_in_train")

# ---- Наївна оцінка: випадкова 5-fold CV (ігнорує час) -----------------------
pool_raw <- d |> filter(time_approval_fy <= max(origins))
set.seed(seed)
fold <- sample(rep(1:5, length.out = nrow(pool_raw)))
rcv <- bind_rows(lapply(1:5, \(k) {
  trr <- pool_raw[fold != k, ]; ter <- pool_raw[fold == k, ]
  pp <- fit_prep(trr); a <- apply_prep(trr, pp); b <- apply_prep(ter, pp)
  bind_rows(
    tibble(model = "prior",    y = b$target_y, p = mean(a$target_y)),
    tibble(model = "cellrate", y = b$target_y, p = cellrate_pred(cellrate_fit(trr), ter)),
    tibble(model = "lr",       y = b$target_y, p = pred_lr(fit_lr(a), b)),
    tibble(model = "rf",       y = b$target_y, p = pred_rf(fit_rf(a, 50), b)),
    tibble(model = "gbm",      y = b$target_y, p = pred_gbm(fit_gbm(a, 2, 800), b, 800))
  )
}))
random_cv <- rcv |> group_by(model) |> group_modify(\(x, k) metr(x$y, x$p)) |> ungroup() |>
  mutate(estimate = "1_random_5fold_cv")

estimates <- bind_rows(random_cv, inner_mean, mean_by_T, pooled_future) |>
  select(estimate, model, auc, brier, logloss, ece) |>
  mutate(across(where(is.numeric), \(x) round(x, 4))) |>
  arrange(model, estimate)
write_csv(estimates, sprintf("metrics_estimates_%s.csv", tag))

cat("\n==== RQ1: три оцінки якості ====\n"); print(estimates, n = 40)
cat("\n==== AUC на когорті T ====\n")
print(m_by_T |> select(origin, model, auc) |> mutate(auc = round(auc, 3)) |>
        pivot_wider(names_from = model, values_from = auc), n = 20)

writeLines(c(paste("run_date:", run_date), paste("seed:", seed),
             paste("feature_set:", feature_set), paste("n_boot:", n_boot),
             paste("grid_rf:", paste(grid_rf, collapse = ",")),
             paste("grid_gbm depth:", paste(grid_gbm, collapse = ","), "| shrinkage:", gbm_shrink),
             capture.output(print(estimates, n = 40)),
             capture.output(sessionInfo())),
           sprintf("log_03_models_%s.txt", tag))
cat("\nГотово: predictions_", tag, ".csv\n", sep = "")
