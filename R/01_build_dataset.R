# =============================================================================
# 01_build_dataset.R
# JISEO / World Bank IEG — побудова аналітичного набору даних.
#
# Вхід (у робочій папці):
#   IEG_ratings_<дата>.csv                       — рейтинги IEG (Finances One DS00053)
#   wb_projects_<дата>.csv                       — з 00_fetch_wb_projects.R
#   ibrd_statement_of_loans_and_guarantees_latest_available_snapshot_*.csv   (DS00047)
#   ida_statement_of_credits_grants_and_guarantees_latest_available_snapshot_*.csv (DS00001)
#
# Вихід:
#   analysis_dataset_<дата>.csv   — один рядок = один проєкт IBRD/IDA з рейтингом
#   exclusions_log_<дата>.csv     — скільки рядків відкинуто на кожному кроці
#   cost_validation_<дата>.csv    — перевірка правила вартості (API vs Statements)
#   log_01_build_<дата>.txt       — журнал і sessionInfo
#
# Префікси стовпців:
#   id_*     — ідентифікатори і довідкові поля (не ознаки)
#   time_*   — роки для темпорального протоколу (a_i, e_i)
#   feat_*   — ознаки, ВІДОМІ НА МОМЕНТ ЗАТВЕРДЖЕННЯ (дозволені для моделей)
#   cost_*   — вартість проєкту c_i та її джерело
#   target_* — ціль
#   meta_*   — постфактум-поля: НЕ ознаки, лише для аудиту/перевірок стійкості
#
# Ознаки, що потребують історії (досвід країни, частка успіхів у секторі тощо),
# тут НЕ рахуються: їх треба обчислювати всередині кожного вікна навчання
# (03_splits / 04_models), інакше буде витік з майбутнього.
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr); library(readr); library(tidyr); library(stringr)
})

# ---- Налаштування ------------------------------------------------------------
base_dir <- Sys.getenv("JISEO_DIR", getwd())
setwd(base_dir)
run_date <- format(Sys.Date(), "%Y-%m-%d")

latest <- function(pattern) {
  f <- list.files(pattern = pattern)
  if (length(f) == 0) stop("Не знайдено файл за шаблоном: ", pattern)
  f[order(file.mtime(f), decreasing = TRUE)][1]
}
f_ieg  <- latest("^IEG_ratings_.*\\.csv$")
f_api  <- latest("^wb_projects_.*\\.csv$")
f_ibrd <- latest("^ibrd_statement_of_loans.*\\.csv$")
f_ida  <- latest("^ida_statement_of_credits.*\\.csv$")
cat("Вхідні файли:\n", f_ieg, "\n", f_api, "\n", f_ibrd, "\n", f_ida, "\n")

success_levels <- c("Highly Satisfactory", "Satisfactory", "Moderately Satisfactory")
rating_scale <- c("Highly Unsatisfactory" = 1, "Unsatisfactory" = 2,
                  "Moderately Unsatisfactory" = 3, "Moderately Satisfactory" = 4,
                  "Satisfactory" = 5, "Highly Satisfactory" = 6)

log_steps <- tibble(step = character(), n_rows = integer())
note <- function(df, step) {
  log_steps <<- bind_rows(log_steps, tibble(step = step, n_rows = nrow(df)))
  cat(sprintf("%-60s %6d\n", step, nrow(df)))
  df
}

# ---- 1. IEG ------------------------------------------------------------------
ieg_raw <- read_csv(f_ieg, show_col_types = FALSE, guess_max = 20000)

ieg <- ieg_raw |>
  transmute(
    id_project      = `Project ID`,
    id_project_name = `Project Name`,
    id_as_of_date   = `As of Date`,
    feat_region     = `WB Region`,
    feat_country    = `Country / Economy`,
    feat_country_lending_group = `Country / Economy Lending Group`, # визначення перевірити
    feat_practice_group   = `Practice Group`,
    feat_global_practice  = `Global Practice`,
    feat_agreement_type   = `Agreement Type`,
    feat_instrument       = `Lending Instrument Type`,
    time_approval_fy      = as.integer(`Approval FY`),
    time_evaluation_fy    = as.integer(`Evaluation FY`),
    target_outcome_label  = Outcome,
    meta_final_closing_fy = `Final Closing FY`,
    meta_evaluation_type  = `Evaluation Type`,
    meta_fcs_status_closing   = `Country / Economy FCS Status`,
    meta_fcs_lending_group    = `Country / Economy FCS Lending Group`,
    meta_quality_at_entry     = `Quality at Entry`,
    meta_quality_supervision  = `Quality of Supervision`,
    meta_bank_performance     = `Bank Performance`,
    meta_me_quality           = `M&E Quality`
  ) |>
  note("1. IEG: усі рядки") |>
  distinct() |>
  note("2. після видалення повних дублікатів") |>
  distinct(id_project, .keep_all = TRUE) |>
  note("3. один рядок на Project ID") |>
  filter(target_outcome_label %in% names(rating_scale)) |>
  note("4. без Outcome = Not Rated") |>
  filter(feat_agreement_type %in% c("IBRD", "IDA")) |>
  note("5. лише IBRD / IDA")

# ---- 2. Projects API ---------------------------------------------------------
api_raw <- read_csv(f_api, show_col_types = FALSE, guess_max = 30000, na = "")
if (!"wb_countrycode" %in% names(api_raw)) {
  warning("У wb_projects немає wb_countrycode — перезапустіть 00_fetch_wb_projects.R (бере кеш)")
  api_raw$wb_countrycode <- NA_character_
}
api <- api_raw |>
  transmute(
    id_project = project_id,
    api_iso2 = as.character(wb_countrycode),
    api_totalamt = totalamt,
    api_lendprojectcost = lendprojectcost,
    api_boardapprovaldate = as.Date(substr(boardapprovaldate, 1, 10)),
    api_sector1 = sector1_name, api_sector1_pct = sector1_pct,
    api_sector2 = sector2_name, api_sector3 = sector3_name,
    api_curr_total_commitment = curr_total_commitment   # постфактум, лише аудит
  ) |>
  distinct(id_project, .keep_all = TRUE)

# ---- 3. IBRD / IDA Statements ------------------------------------------------
read_statement <- function(f, loan_col, src) {
  read_csv(f, show_col_types = FALSE, guess_max = 20000, na = "",
           col_types = cols(.default = col_character())) |>
    transmute(
      loan_no    = .data[[loan_col]],
      id_project = `Project ID`,
      src        = src,
      loan_fy    = as.integer(`Board approval - Fiscal year`),
      loan_date  = as.Date(`Board Approval Date`, format = "%m/%d/%Y"),
      loan_iso2  = `Country / Economy Code`,
      opa        = as.numeric(`Original Principal Amount (US$)`)
    )
}
loans <- bind_rows(read_statement(f_ibrd, "Loan Number", "IBRD"),
                   read_statement(f_ida,  "Credit Number", "IDA")) |>
  filter(!is.na(id_project)) |>
  distinct(loan_no, .keep_all = TRUE)
cat("Позик/кредитів у Statements:", nrow(loans), "\n")

stmt <- ieg |>
  select(id_project, time_approval_fy) |>
  inner_join(loans, by = "id_project") |>
  group_by(id_project) |>
  summarise(
    stmt_opa_same_fy = sum(opa[loan_fy == time_approval_fy], na.rm = TRUE),
    stmt_n_loans_same_fy = sum(loan_fy == time_approval_fy, na.rm = TRUE),
    stmt_opa_all     = sum(opa, na.rm = TRUE),
    stmt_n_loans_all = n(),
    stmt_first_date  = suppressWarnings(min(loan_date[loan_fy == time_approval_fy], na.rm = TRUE)),
    stmt_has_ibrd    = any(src == "IBRD" & loan_fy == time_approval_fy),
    stmt_has_ida     = any(src == "IDA"  & loan_fy == time_approval_fy),
    stmt_iso2        = { tb <- table(loan_iso2); if (length(tb)) names(tb)[which.max(tb)] else NA_character_ },
    .groups = "drop"
  ) |>
  mutate(stmt_first_date = if_else(is.infinite(stmt_first_date), as.Date(NA), stmt_first_date))

# ---- 4. Злиття і правило вартості --------------------------------------------
d <- ieg |>
  left_join(api,  by = "id_project") |>
  left_join(stmt, by = "id_project") |>
  mutate(
    cost_usd = case_when(
      !is.na(api_totalamt) & api_totalamt > 0          ~ api_totalamt,
      !is.na(stmt_opa_same_fy) & stmt_opa_same_fy > 0  ~ stmt_opa_same_fy,
      TRUE ~ NA_real_),
    cost_source = case_when(
      !is.na(api_totalamt) & api_totalamt > 0          ~ "api_totalamt",
      !is.na(stmt_opa_same_fy) & stmt_opa_same_fy > 0  ~ "statement_same_fy",
      TRUE ~ "none")
  )

# Перевірка правила там, де є обидва джерела
validation <- d |>
  filter(api_totalamt > 0, stmt_opa_same_fy > 0) |>
  mutate(ratio_same_fy = stmt_opa_same_fy / api_totalamt,
         ratio_all     = stmt_opa_all / api_totalamt)
val_summary <- tibble(
  n_both              = nrow(validation),
  share_same_fy_1pct  = mean(abs(validation$ratio_same_fy - 1) < 0.01),
  median_same_fy      = median(validation$ratio_same_fy),
  share_all_1pct      = mean(abs(validation$ratio_all - 1) < 0.01),
  share_all_gt_1pct   = mean(validation$ratio_all > 1.01)
)
write_csv(val_summary, sprintf("cost_validation_%s.csv", run_date))
cat("\nПеревірка правила вартості:\n"); print(val_summary)

d <- d |>
  filter(cost_source != "none") |>
  note("6. з відомою вартістю c_i")

# ---- 5. Ознаки на момент затвердження ----------------------------------------
d <- d |>
  mutate(
    target_outcome_score = unname(rating_scale[target_outcome_label]),
    target_y   = as.integer(target_outcome_label %in% success_levels),        # основна ціль (≥ MS)
    target_y_strict = as.integer(target_outcome_score >= 5),                  # перевірка стійкості (≥ S)
    feat_region = if_else(feat_region %in% c("Africa", "Other"),
                          paste0(feat_region, " (legacy code)"), feat_region),
    feat_global_practice = coalesce(feat_global_practice, "pre-GP"),
    feat_practice_group  = coalesce(feat_practice_group,  "pre-GP"),
    feat_country_lending_group = coalesce(feat_country_lending_group, "unknown"),
    feat_log_cost  = log(cost_usd),
    # частка співфінансування (повна вартість проти внеску СБ), якщо коректна
    feat_cofin_share = if_else(!is.na(api_lendprojectcost) & api_lendprojectcost >= cost_usd &
                                 api_lendprojectcost > 0,
                               1 - cost_usd / api_lendprojectcost, NA_real_),
    feat_cofin_missing = as.integer(is.na(feat_cofin_share)),
    feat_blend_ibrd_ida = as.integer(coalesce(stmt_has_ibrd & stmt_has_ida, FALSE)),
    id_approval_date = coalesce(api_boardapprovaldate, stmt_first_date),
    # ISO2 країни: спершу з Projects API (рівень проєкту), інакше зі Statements;
    # регіональні коди (3E, 3W, 6R, ...) — не країни -> NA
    id_iso2 = coalesce(api_iso2, stmt_iso2),
    id_iso2 = if_else(grepl("^[A-Z]{2}$", id_iso2), id_iso2, NA_character_),
    feat_approval_month_fy = if_else(is.na(id_approval_date), NA_integer_,
                                     as.integer((as.integer(format(id_approval_date, "%m")) - 7) %% 12 + 1)),
    feat_sector1 = coalesce(api_sector1, "unknown"),
    feat_sector1_pct = api_sector1_pct,
    feat_n_sectors = (!is.na(api_sector1) & api_sector1 != "") +
                     (!is.na(api_sector2) & api_sector2 != "") +
                     (!is.na(api_sector3) & api_sector3 != ""),
    time_lag = time_evaluation_fy - time_approval_fy
  )

# ---- 6. Порядок стовпців і збереження ----------------------------------------
out <- d |>
  select(starts_with("id_"), starts_with("time_"), starts_with("cost_"),
         starts_with("target_"), starts_with("feat_"), starts_with("meta_"),
         api_curr_total_commitment, stmt_n_loans_same_fy, stmt_n_loans_all) |>
  rename(meta_api_curr_total_commitment = api_curr_total_commitment,
         meta_stmt_n_loans_same_fy = stmt_n_loans_same_fy,
         meta_stmt_n_loans_all = stmt_n_loans_all) |>
  arrange(time_approval_fy, id_project)

# na = "": порожня клітинка = пропуск; так ISO2 Намібії "NA" не плутається з пропуском
write_csv(out, sprintf("analysis_dataset_%s.csv", run_date), na = "")
write_csv(log_steps, sprintf("exclusions_log_%s.csv", run_date))

# ---- 7. Короткий звіт --------------------------------------------------------
cat("\n==== Підсумок ====\n")
cat("Проєктів у наборі:", nrow(out), "\n")
cat("Частка успішних (≥ MS):", round(mean(out$target_y), 3), "\n")
cat("Джерело вартості:\n"); print(table(out$cost_source))
win <- out |> filter(between(time_approval_fy, 2005, 2015))
cat("\nКогорти-кандидати 2005–2015:", nrow(win), "\n")
print(win |> group_by(time_approval_fy) |>
        summarise(n = n(), success = round(mean(target_y), 3),
                  median_cost_musd = round(median(cost_usd) / 1e6, 1),
                  from_statements = sum(cost_source == "statement_same_fy")),
      n = 20)
cat("\nПропуски в ознаках (частка):\n")
print(round(colMeans(is.na(select(out, starts_with("feat_")))), 3))

writeLines(c(paste("run_date:", run_date),
             paste("inputs:", f_ieg, f_api, f_ibrd, f_ida, sep = " | "),
             capture.output(print(log_steps)),
             capture.output(print(val_summary)),
             capture.output(sessionInfo())),
           sprintf("log_01_build_%s.txt", run_date))
cat("\nГотово: analysis_dataset_", run_date, ".csv\n", sep = "")
