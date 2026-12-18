# =============================================================================
# 05_portfolio.R
# JISEO / World Bank IEG — Етап 2б–3: відбір портфеля («драбина» правил).
#
# Вхід:  calibrated_<тег>.csv        (з 04_calibration.R)
#        model_dataset_<дата>.csv    (вартість c_i)
# Вихід: portfolio_results_<ціль>_<тег>.csv  — origin × ρ × правило: метрики портфеля
#        portfolio_selected_<ціль>_<тег>.csv — склад портфелів (для Jaccard, перевірок)
#        portfolio_summary_<ціль>_<тег>.csv  — середні за 11 когортами
#        log_05_portfolio_<ціль>_<тег>.txt
#
# Цілі (розділ 3.4 моделі; рішення від 26.11.2026 — основна O2):
#   O2 (основна): max Σ q_i c_i z_i  — очікуваний обсяг коштів у задовільних проєктах
#   O1 (довідкова): max Σ q_i z_i    — очікувана кількість задовільних проєктів
#   обидві за умови Σ c_i z_i ≤ B_T(ρ) = ρ Σ c_i.
# Робастна версія: песимістичні оцінки q_i − κ·δ_i (нижня межа довіри; κ = 1 ≈
# Bertsimas–Sim з Γ = n_T). Рюкзак розв'язується ТОЧНО динамічним програмуванням
# за вартостей, округлених угору до 0.1 млн дол. (портфель завжди допустимий).
#
# Метрики:
#   O2: MSR = Σ y c z / Σ c z (частка витрачених коштів у задовільних проєктах),
#       Vm  = Σ y c z (млн дол. у задовільних проєктах),
#       NRegret_m = (Vm_oracle − Vm) / (Vm_oracle − E Vm_random),
#       gap_share = Σ q c z / Σ c z − MSR (обіцяна мінус фактична частка)
#   O1: V = Σ y z, SR = V / Σ z, NRegret, gap = Σ q z − V
#
# Драбина правил (основна модель — RF; калібратор — Platt):
#   0 random     — випадковий порядок, жадібне заповнення (середнє за R перестановок)
#   1 cheapest   — від найдешевших (довідка; сильний суперник для O1)
#   2 base_kp    — рюкзак з q = частка успіхів комірки регіон × practice group
#   3 kp_raw     — рюкзак з некаліброваною p̂ (RF)
#   4 kp_cal     — рюкзак з каліброваною q (RF, Platt)
#   5 rkp_cal_k* — рюкзак з q − κ·δ (RF, Platt, δ з bootstrap), κ ∈ сітці
#   + sort_raw / sort_cal — ранжування за ймовірністю (Твердження 1 і 2)
#   + kp_iso, kp_raw_/kp_cal_ для LR і GBM — перевірка стійкості
#   ↑ oracle     — найкращий портфель за фактичним y (стеля)
# =============================================================================

need <- c("dplyr", "readr", "tidyr")
miss <- need[!vapply(need, requireNamespace, logical(1), quietly = TRUE)]
if (length(miss)) install.packages(miss)
suppressPackageStartupMessages({ library(dplyr); library(readr); library(tidyr) })

base_dir <- Sys.getenv("JISEO_DIR", getwd())
setwd(base_dir)
feature_set <- Sys.getenv("JISEO_FEATURES", "v1")
objective   <- Sys.getenv("JISEO_OBJECTIVE", "O2")
stopifnot(objective %in% c("O1", "O2"))
seed       <- 20261125
rho_grid   <- c(0.1, 0.2, 0.3, 0.5)       # частка бюджету когорти (проєктне рішення)
kappa_grid <- c(0.5, 1, 2)                # q − κ·δ (κ = 0 збігається з kp_cal)
cost_unit  <- 0.1                         # млн дол.; крок дискретизації для ДП
R_random   <- 200
primary    <- "rf"; primary_cal <- "platt"

latest <- function(p) { f <- list.files(pattern = p); if (!length(f)) return(NA_character_)
  f[order(file.mtime(f), decreasing = TRUE)][1] }
f_cal <- latest(sprintf("^calibrated_%s_.*\\.csv$", feature_set))
if (is.na(f_cal)) stop("Не знайдено calibrated_", feature_set, "_*.csv — запустіть 04_calibration.R")
tag  <- paste0(objective, "_", sub("^calibrated_(.*)\\.csv$", "\\1", f_cal))
f_ds <- latest("^model_dataset_.*\\.csv$")
cat("Ціль:", objective, "| вхід:", f_cal, "|", f_ds, "\n")

calib <- read_csv(f_cal, show_col_types = FALSE)
cost  <- read_csv(f_ds, show_col_types = FALSE, na = "") |> select(id_project, cost_usd)

# широка таблиця: один рядок = проєкт тест-когорти
wide <- calib |>
  select(origin, model, id_project, target_y, p_raw, q_platt, q_iso,
         any_of(c("delta_raw", "delta_platt", "delta_iso"))) |>
  pivot_wider(names_from = model,
              values_from = c(p_raw, q_platt, q_iso, any_of(c("delta_raw", "delta_platt", "delta_iso")))) |>
  left_join(cost, by = "id_project") |>
  mutate(cost_m = cost_usd / 1e6)                       # млн дол.
stopifnot(!any(is.na(wide$cost_m)))

# ---- Розв'язувачі -------------------------------------------------------------------
greedy_fill <- function(order_idx, c, B) {
  z <- integer(length(c)); used <- 0
  for (i in order_idx) if (used + c[i] <= B + 1e-9) { z[i] <- 1L; used <- used + c[i] }
  z
}
# Точний 0–1 рюкзак динамічним програмуванням (вартості цілими кроками cost_unit)
knapsack <- function(v, c, B, unit = cost_unit) {
  n <- length(v); ci <- ceiling(c / unit - 1e-9); cap <- floor(B / unit + 1e-9)
  items <- which(v > 0 & ci <= cap)
  if (!length(items)) return(integer(n))
  f <- numeric(cap + 1); keep <- matrix(as.raw(0), length(items), cap + 1)
  for (k in seq_along(items)) {
    i <- items[k]; w <- ci[i]; idx <- (w + 1):(cap + 1)
    cand <- f[idx - w] + v[i]
    better <- cand > f[idx] + 1e-12
    keep[k, idx[better]] <- as.raw(1)
    f[idx[better]] <- cand[better]
  }
  z <- integer(n); r <- cap + 1
  for (k in rev(seq_along(items))) if (keep[k, r] == as.raw(1)) { z[items[k]] <- 1L; r <- r - ci[items[k]] }
  z
}
# Цінність проєкту за обраною ціллю
val <- function(q, c) if (objective == "O2") q * c else q
# Оракули (точний оптимум за фактичним y):
#   O1 — найдешевші серед успішних; O2 — рюкзак з цінністю y·c (лише успішні проєкти)
oracle_select <- function(y, c, B) {
  if (objective == "O1") { z <- greedy_fill(order(-y, c), c, B); z[y == 0] <- 0L; z }
  else knapsack(y * c, c, B)
}

evaluate <- function(z, y, c, q = NULL) {
  s <- sum(z); sc <- sum(c * z)
  tibble(n_selected = s, budget_used = sc,
         V = sum(y * z), SR = if (s) sum(y * z) / s else NA_real_,
         Vm = sum(y * c * z), MSR = if (s) sum(y * c * z) / sc else NA_real_,
         promised = if (is.null(q)) NA_real_ else sum(q * z),
         gap = if (is.null(q)) NA_real_ else sum(q * z) - sum(y * z),
         promised_share = if (is.null(q) || !s) NA_real_ else sum(q * c * z) / sc,
         gap_share = if (is.null(q) || !s) NA_real_ else sum(q * c * z) / sc - sum(y * c * z) / sc)
}

# ---- Цикл ---------------------------------------------------------------------------
set.seed(seed)
res <- list(); sel <- list()

for (T in sort(unique(wide$origin))) {
  w <- filter(wide, origin == T)
  y <- w$target_y; c <- w$cost_m; n <- nrow(w)
  q_raw  <- w[[paste0("p_raw_", primary)]]
  q_cal  <- w[[paste0("q_", primary_cal, "_", primary)]]
  q_iso  <- w[[paste0("q_iso_", primary)]]
  dlt    <- w[[paste0("delta_", primary_cal, "_", primary)]]
  q_base <- w$p_raw_cellrate
  for (rho in rho_grid) {
    B <- rho * sum(c)
    pol <- list(); rows <- list()
    # 0 random
    rnd <- replicate(R_random, { z <- greedy_fill(sample.int(n), c, B)
      c(sum(z), sum(c * z), sum(y * z), sum(y * z) / max(sum(z), 1),
        sum(y * c * z), sum(y * c * z) / max(sum(c * z), 1e-9)) })
    rows$random <- tibble(origin = T, rho = rho, policy = "random", rung = 0,
      n_selected = mean(rnd[1, ]), budget_used = mean(rnd[2, ]), V = mean(rnd[3, ]),
      SR = mean(rnd[4, ]), Vm = mean(rnd[5, ]), MSR = mean(rnd[6, ]),
      promised = NA_real_, gap = NA_real_, promised_share = NA_real_, gap_share = NA_real_)
    # драбина та контролі
    pol$cheapest <- list(z = greedy_fill(order(c), c, B), q = NULL, rung = 1)
    pol$base_kp  <- list(z = knapsack(val(q_base, c), c, B), q = q_base, rung = 2)
    pol$kp_raw   <- list(z = knapsack(val(q_raw, c), c, B),  q = q_raw,  rung = 3)
    pol$kp_cal   <- list(z = knapsack(val(q_cal, c), c, B),  q = q_cal,  rung = 4)
    if (!is.null(dlt) && !all(is.na(dlt))) for (k in kappa_grid)
      pol[[sprintf("rkp_cal_k%.1f", k)]] <- list(z = knapsack(val(q_cal - k * dlt, c), c, B),
                                                 q = q_cal, rung = 5)
    pol$sort_raw <- list(z = greedy_fill(order(-q_raw), c, B), q = q_raw, rung = NA)
    pol$sort_cal <- list(z = greedy_fill(order(-q_cal, -q_raw), c, B), q = q_cal, rung = NA)
    pol$kp_iso   <- list(z = knapsack(val(q_iso, c), c, B), q = q_iso, rung = NA)
    for (m in setdiff(c("lr", "gbm"), primary)) {
      pr <- w[[paste0("p_raw_", m)]]; pc <- w[[paste0("q_", primary_cal, "_", m)]]
      pol[[paste0("kp_raw_", m)]] <- list(z = knapsack(val(pr, c), c, B), q = pr, rung = NA)
      pol[[paste0("kp_cal_", m)]] <- list(z = knapsack(val(pc, c), c, B), q = pc, rung = NA)
    }
    pol$oracle <- list(z = oracle_select(y, c, B), q = NULL, rung = 6)
    for (nm in names(pol)) {
      p <- pol[[nm]]
      rows[[nm]] <- bind_cols(tibble(origin = T, rho = rho, policy = nm, rung = p$rung),
                              evaluate(p$z, y, c, p$q))
      sel[[length(sel) + 1]] <- tibble(origin = T, rho = rho, policy = nm,
                                       id_project = w$id_project[p$z == 1])
    }
    res[[length(res) + 1]] <- bind_rows(rows) |>
      mutate(V_oracle = sum(y * pol$oracle$z), EV_random = mean(rnd[3, ]),
             Vm_oracle = sum(y * c * pol$oracle$z), EVm_random = mean(rnd[5, ]))
  }
  cat(sprintf("T = %d: n = %d (%s)\n", T, n, format(Sys.time(), "%H:%M:%S")))
}

out <- bind_rows(res) |>
  mutate(NRegret   = (V_oracle - V) / (V_oracle - EV_random),
         NRegret_m = (Vm_oracle - Vm) / (Vm_oracle - EVm_random))
write_csv(out, sprintf("portfolio_results_%s.csv", tag))
write_csv(bind_rows(sel), sprintf("portfolio_selected_%s.csv", tag))

# Контроль Твердження 1: sort_raw і sort_cal мають обирати однакові портфелі
s_chk <- bind_rows(sel) |> filter(policy %in% c("sort_raw", "sort_cal")) |>
  group_by(origin, rho, id_project) |> summarise(k = n(), .groups = "drop")
cat("\nТвердження 1 (sort_raw = sort_cal):", if (all(s_chk$k == 2)) "виконується" else
    paste("РОЗБІЖНОСТІ:", sum(s_chk$k == 1), "проєктів"), "\n")

summary_tbl <- out |>
  group_by(rho, policy) |>
  summarise(rung = first(rung), n_sel = mean(n_selected), budget_used = mean(budget_used),
            MSR = mean(MSR), Vm = mean(Vm), NRegret_m = mean(NRegret_m), gap_share = mean(gap_share),
            SR = mean(SR), V = mean(V), NRegret = mean(NRegret), gap = mean(gap), .groups = "drop") |>
  arrange(rho, rung, policy) |>
  mutate(across(where(is.double) & !c(rho, rung), \(v) round(v, 4)))
write_csv(summary_tbl, sprintf("portfolio_summary_%s.csv", tag))

cat("\n==== Портфель (", objective, "): середнє за 11 когортами, ρ = 0.3 ====\n", sep = "")
print(filter(summary_tbl, rho == 0.3) |>
        select(policy, rung, n_sel, MSR, Vm, NRegret_m, gap_share, SR), n = 40, width = 200)

writeLines(c(paste("objective:", objective), paste("input:", f_cal),
             paste("rho_grid:", paste(rho_grid, collapse = ",")),
             paste("kappa_grid:", paste(kappa_grid, collapse = ",")), paste("cost_unit_musd:", cost_unit),
             paste("primary:", primary, primary_cal), paste("seed:", seed),
             capture.output(print(summary_tbl, n = 200, width = 250)),
             capture.output(sessionInfo())),
           sprintf("log_05_portfolio_%s.txt", tag))
cat("\nГотово: portfolio_results_", tag, ".csv\n", sep = "")
