# =============================================================================
# 02_splits.R
# JISEO / World Bank IEG — темпоральний протокол та історичні ознаки.
#
# Вхід:  analysis_dataset_<дата>.csv   (з 01_build_dataset.R)
# Вихід: model_dataset_<дата>.csv      — набір + історичні ознаки hist_*
#        splits_<дата>.csv             — (origin T, id_project, role ∈ train/cal/test)
#        splits_summary_<дата>.csv     — розміри та частки успіху за кожним T
#        log_02_splits_<дата>.txt
#
# Протокол (розділ 3.2 моделі, рівняння (1)–(3)):
#   I_T    = { j : e_j <= T-1 }                     — відоме на момент рішення T
#   train  = { j in I_T : e_j <= T-1-h }
#   cal    = { j in I_T : T-h <= e_j <= T-1 }        — останні h років оцінювань
#   test   = C_T = { i : a_i = T }                   — когорта затвердження року T
#
# Історичні ознаки hist_* для проєкту j рахуються ЛИШЕ з проєктів k,
# оцінених до року затвердження j (e_k <= a_j - 1). Тоді ознака не залежить
# від T і не містить витоку ні для train/cal, ні для test.
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(readr); library(tidyr) })

# ---- Налаштування (проєктні параметри, не результати) ------------------------
base_dir  <- Sys.getenv("JISEO_DIR", getwd())
setwd(base_dir)
run_date  <- format(Sys.Date(), "%Y-%m-%d")
# Параметри можна змінити змінними середовища (їх задає 07_robustness.R):
#   JISEO_ORIGIN_FROM / JISEO_ORIGIN_TO — перша/остання когорта; JISEO_HCAL — вікно калібрування;
#   JISEO_TARGET = "ms" (≥ Moderately Satisfactory, основна) або "strict" (≥ Satisfactory)
origins   <- as.integer(Sys.getenv("JISEO_ORIGIN_FROM", "2005")):as.integer(Sys.getenv("JISEO_ORIGIN_TO", "2015"))
h_cal     <- as.integer(Sys.getenv("JISEO_HCAL", "3"))
target    <- Sys.getenv("JISEO_TARGET", "ms")
stopifnot(target %in% c("ms", "strict"))
m_smooth  <- 10          # сила згладжування частки успіхів до загальної частки

f_in <- list.files(pattern = "^analysis_dataset_.*\\.csv$")
f_in <- f_in[order(file.mtime(f_in), decreasing = TRUE)][1]
cat("Вхід:", f_in, "\n")
# na = "" — щоб ISO2 Намібії "NA" не зчитувався як пропуск (01 пише пропуски порожніми)
d <- read_csv(f_in, show_col_types = FALSE, guess_max = 20000, na = "")
if (target == "strict") d$target_y <- d$target_y_strict   # усе далі (включно з hist_*) — за суворим порогом
cat("Ціль:", target, "| origins:", min(origins), "–", max(origins), "| h_cal:", h_cal, "\n")

# ---- 1. Історичні ознаки (без витоку) ----------------------------------------
years <- seq(min(d$time_approval_fy, d$time_evaluation_fy) - 1L,
             max(d$time_approval_fy, d$time_evaluation_fy))

# Кумулятивні (n, успіхи) групи g для оцінювань до року t включно
cum_by <- function(group_col) {
  d |>
    count(g = .data[[group_col]], e = time_evaluation_fy, wt = NULL, name = "n") |>
    left_join(d |> group_by(g = .data[[group_col]], e = time_evaluation_fy) |>
                summarise(s = sum(target_y), .groups = "drop"), by = c("g", "e")) |>
    complete(g, e = years, fill = list(n = 0, s = 0)) |>
    arrange(g, e) |>
    group_by(g) |>
    mutate(cum_n = cumsum(n), cum_s = cumsum(s)) |>
    ungroup() |>
    select(g, e, cum_n, cum_s)
}

# Загальна частка успіхів, відома на рік t (оцінювання до t включно)
glob <- d |> count(e = time_evaluation_fy, name = "n") |>
  left_join(d |> group_by(e = time_evaluation_fy) |> summarise(s = sum(target_y)), by = "e") |>
  complete(e = years, fill = list(n = 0, s = 0)) |> arrange(e) |>
  mutate(glob_n = cumsum(n),
         # до першого оцінювання (лише проєкти 1950–60-х) — нейтральне значення 0.5
         glob_rate = if_else(glob_n > 0, cumsum(s) / pmax(glob_n, 1), 0.5)) |>
  select(e, glob_n, glob_rate)

d <- d |> mutate(info_year = time_approval_fy - 1L) |>
  left_join(glob, by = c("info_year" = "e")) |>
  rename(hist_global_rate = glob_rate, hist_global_n = glob_n)

add_hist <- function(df, group_col, stem) {
  cb <- cum_by(group_col)
  df |>
    left_join(cb, by = setNames(c("g", "e"), c(group_col, "info_year"))) |>
    mutate(cum_n = coalesce(cum_n, 0), cum_s = coalesce(cum_s, 0),
           "hist_{stem}_n"    := cum_n,
           "hist_{stem}_rate" := (cum_s + m_smooth * hist_global_rate) / (cum_n + m_smooth)) |>
    select(-cum_n, -cum_s)
}

d <- d |>
  add_hist("feat_country",         "country") |>
  add_hist("feat_region",          "region") |>
  add_hist("feat_global_practice", "gp") |>
  add_hist("feat_sector1",         "sector1") |>
  add_hist("feat_instrument",      "instrument") |>
  mutate(hist_country_log_n = log1p(hist_country_n)) |>
  select(-info_year)

# ---- 1б. Макро- та інституційні ознаки країни (якщо є country_indicators) ----
# Значення за календарний рік a_i - lag_macro (останнє доступне в межах ще
# carry_max років раніше). Лаг 2 роки: на момент затвердження у FY a_i
# (липень a_i-1 – червень a_i) повні дані за a_i-2 вже опубліковано.
lag_macro <- 2; carry_max <- 2
f_ind <- list.files(pattern = "^country_indicators_.*\\.csv$")
if (length(f_ind) && "id_iso2" %in% names(d)) {
  f_ind <- f_ind[order(file.mtime(f_ind), decreasing = TRUE)][1]
  cat("Показники країн:", f_ind, "\n")
  ind <- read_csv(f_ind, show_col_types = FALSE, na = "",
                  col_types = cols(iso2 = col_character(), value = col_double())) |>
    filter(!is.na(iso2), !is.na(value)) |>            # території без ISO2 у WGI (Anguilla тощо)
    select(iso2, year, indicator, value)
  n_dup <- ind |> count(iso2, year, indicator) |> filter(n > 1) |> nrow()
  if (n_dup > 0) stop("Дублікати iso2 × рік × показник у country_indicators: ", n_dup)
  ind <- ind |>
    pivot_wider(names_from = indicator, values_from = value)
  ind_vars <- setdiff(names(ind), c("iso2", "year"))
  look <- d |> select(id_project, iso2 = id_iso2, t = time_approval_fy) |>
    mutate(t = t - lag_macro)
  macro <- look |> select(id_project)
  for (v in ind_vars) {
    val <- rep(NA_real_, nrow(look))
    for (k in 0:carry_max) {                     # найсвіжіше значення в [t-carry_max, t]
      cand <- look |> mutate(year = t - k) |>
        left_join(select(ind, iso2, year, all_of(v)), by = c("iso2", "year")) |> pull(all_of(v))
      val <- coalesce(val, cand)
    }
    macro[[paste0("macro_", v)]] <- val
  }
  # середнє зростання за 3 роки [t-2, t]
  if ("gdp_growth" %in% ind_vars) {
    g3 <- sapply(0:2, \(k) look |> mutate(year = t - k) |>
                   left_join(select(ind, iso2, year, gdp_growth), by = c("iso2", "year")) |>
                   pull(gdp_growth))
    macro$macro_gdp_growth_3y <- rowMeans(g3, na.rm = TRUE)
    macro$macro_gdp_growth_3y[is.nan(macro$macro_gdp_growth_3y)] <- NA
  }
  # перетворення шкал
  if ("macro_inflation"  %in% names(macro)) macro$macro_inflation  <- sign(macro$macro_inflation) * log1p(abs(macro$macro_inflation))
  if ("macro_gdp_pc"     %in% names(macro)) macro$macro_gdp_pc     <- log(macro$macro_gdp_pc)
  if ("macro_population" %in% names(macro)) macro$macro_population <- log(macro$macro_population)
  macro$macro_wdi_missing <- if ("macro_gdp_growth" %in% names(macro)) as.integer(is.na(macro$macro_gdp_growth)) else 1L
  wgi_cols <- grep("^macro_wgi_", names(macro), value = TRUE)
  macro$macro_wgi_missing <- if (length(wgi_cols)) as.integer(rowSums(!is.na(macro[wgi_cols])) == 0) else 1L
  d <- d |> left_join(macro, by = "id_project")
  cat("Додано макроознак:", sum(grepl("^macro_", names(d))), "\n")
  print(d |> filter(time_approval_fy %in% origins) |>
          summarise(across(starts_with("macro_"), \(x) round(mean(!is.na(x)), 3))) |>
          pivot_longer(everything(), names_to = "feature", values_to = "coverage_2005_2015"), n = 30)
} else {
  cat("country_indicators_*.csv не знайдено або немає id_iso2 — макроознаки пропущено\n")
}

# Самоперевірка відсутності витоку: жодна історична ознака не може «бачити»
# проєкт, оцінений у рік затвердження або пізніше.
stopifnot(all(d$hist_global_n == sapply(d$time_approval_fy, \(a) sum(d$time_evaluation_fy <= a - 1))))

# ---- 2. Розбиття за origin T -------------------------------------------------
splits <- bind_rows(lapply(origins, \(T) {
  bind_rows(
    d |> filter(time_evaluation_fy <= T - 1 - h_cal) |> transmute(origin = T, id_project, role = "train"),
    d |> filter(time_evaluation_fy >= T - h_cal, time_evaluation_fy <= T - 1) |>
      transmute(origin = T, id_project, role = "cal"),
    d |> filter(time_approval_fy == T) |> transmute(origin = T, id_project, role = "test")
  )
}))

# Перевірки: test-когорта не перетинається з train/cal; e_i > T для test
chk <- splits |> left_join(d |> select(id_project, time_approval_fy, time_evaluation_fy), by = "id_project")
stopifnot(all(chk$time_evaluation_fy[chk$role != "test"] <= chk$origin[chk$role != "test"] - 1))
stopifnot(all(chk$time_evaluation_fy[chk$role == "test"] > chk$origin[chk$role == "test"]))
stopifnot(nrow(semi_join(filter(splits, role == "test"), filter(splits, role != "test"),
                         by = c("origin", "id_project"))) == 0)

summary_tbl <- chk |>
  left_join(d |> select(id_project, target_y, cost_usd), by = "id_project") |>
  group_by(origin, role) |>
  summarise(n = n(), success = round(mean(target_y), 3),
            total_cost_busd = round(sum(cost_usd) / 1e9, 2), .groups = "drop") |>
  pivot_wider(names_from = role, values_from = c(n, success, total_cost_busd)) |>
  select(origin, n_train, n_cal, n_test, success_train, success_cal, success_test,
         total_cost_busd_test)

# ---- 3. Збереження -----------------------------------------------------------
write_csv(d,           sprintf("model_dataset_%s.csv", run_date))
write_csv(splits,      sprintf("splits_%s.csv", run_date))
write_csv(summary_tbl, sprintf("splits_summary_%s.csv", run_date))

cat("\nПараметри: origins", min(origins), "–", max(origins),
    "| h_cal =", h_cal, "| m_smooth =", m_smooth, "\n\n")
print(summary_tbl, n = 30, width = 200)
cat("\nІсторичні ознаки (медіани за когортами-кандидатами):\n")
print(d |> filter(time_approval_fy %in% origins) |>
        summarise(across(starts_with("hist_"), \(x) round(median(x), 3))) |>
        pivot_longer(everything()), n = 30)

writeLines(c(paste("run_date:", run_date), paste("input:", f_in), paste("target:", target),
             paste("origins:", paste(range(origins), collapse = "-")),
             paste("h_cal:", h_cal), paste("m_smooth:", m_smooth),
             capture.output(print(summary_tbl, n = 30, width = 200)),
             capture.output(sessionInfo())),
           sprintf("log_02_splits_%s.txt", run_date))
cat("\nГотово: model_dataset_", run_date, ".csv, splits_", run_date, ".csv\n", sep = "")
