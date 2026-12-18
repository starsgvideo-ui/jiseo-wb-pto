# =============================================================================
# 00_fetch_wb_projects.R
# JISEO / World Bank IEG — крок 0б: обсяг фінансування та дати з World Bank
# Projects API для всіх проєктів, приєднання до даних IEG.
#
# Що робить:
#   1. Посторінково завантажує ВСІ проєкти СБ з Projects API (~46 запитів по 500)
#      і кешує сирі JSON у data_raw/wb_projects_api/ (повторний запуск бере кеш).
#   2. Зводить потрібні поля в таблицю wb_projects_<дата>.csv.
#   3. Складає інвентар полів API (fields_inventory_<дата>.csv) — щоб знайти поле
#      ПОЧАТКОВОЇ (запланованої) дати закриття.
#   4. Приєднує обсяги до IEG за Project ID і друкує частку збігів, зокрема для
#      когорт 2005–2015; зберігає ieg_with_costs_<дата>.csv.
#
# Запуск: відкрити в RStudio і виконати весь файл (Source). Час — кілька хвилин.
# Потрібні пакети: httr2, jsonlite, dplyr, purrr, readr, tibble
# =============================================================================

suppressPackageStartupMessages({
  library(httr2); library(jsonlite); library(dplyr)
  library(purrr); library(readr); library(tibble)
})

# ---- Налаштування ------------------------------------------------------------
base_dir  <- Sys.getenv("JISEO_DIR", getwd())
setwd(base_dir)
run_date  <- format(Sys.Date(), "%Y-%m-%d")
cache_dir <- file.path("data_raw", "wb_projects_api")
dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)

api_url   <- "https://search.worldbank.org/api/v2/projects"
page_size <- 500
cohort_from <- 2005; cohort_to <- 2015   # вікно когорт-кандидатів

# ---- 1. Завантаження сторінок з кешем ----------------------------------------
fetch_page <- function(os) {
  f <- file.path(cache_dir, sprintf("page_%06d.json", os))
  if (file.exists(f) && file.size(f) > 100) return(read_json(f, simplifyVector = FALSE))
  resp <- request(api_url) |>
    req_url_query(format = "json", rows = page_size, os = os) |>
    req_user_agent("JISEO-IEG research (academic, non-commercial)") |>
    req_retry(max_tries = 5, backoff = ~ 5) |>
    req_timeout(120) |>
    req_perform()
  txt <- resp_body_string(resp)
  writeLines(txt, f, useBytes = TRUE)
  Sys.sleep(1)                                   # ввічлива пауза між запитами
  fromJSON(txt, simplifyVector = FALSE)
}

first <- fetch_page(0)
total <- as.integer(first$total)
cat("Усього проєктів в API:", total, "\n")
offsets <- seq(0, total - 1, by = page_size)
pages <- c(list(first), map(offsets[-1], \(o) { cat("os =", o, "\n"); fetch_page(o) }))

projects <- flatten(map(pages, "projects"))      # список проєктів (ключ = ID)
cat("Отримано записів:", length(projects), "\n")

# ---- 2. Розбір полів ---------------------------------------------------------
scalar <- function(p, k) {
  v <- p[[k]]
  if (is.null(v) || length(v) == 0) return(NA_character_)
  if (is.list(v)) {
    if (is.character(v[[1]])) return(v[[1]])                 # масив рядків, напр. countrycode ["MX"]
    if (!is.null(v$Name)) return(as.character(v$Name))
    if (!is.null(v[["cdata!"]])) return(as.character(v[["cdata!"]]))
    return(NA_character_)
  }
  as.character(v[[1]])
}
pct <- function(p, k) {
  v <- p[[k]]
  if (is.list(v) && !is.null(v$Percent)) as.numeric(v$Percent) else NA_real_
}
num <- function(x) suppressWarnings(as.numeric(gsub(",", "", x)))

wb <- map_dfr(projects, \(p) tibble(
  project_id            = scalar(p, "id"),
  wb_project_name       = scalar(p, "project_name"),
  wb_country            = scalar(p, "countryshortname"),
  wb_countrycode        = scalar(p, "countrycode"),        # ISO2 країни проєкту (для макроознак)
  wb_region_api         = scalar(p, "regionname"),
  wb_lendinginstr       = scalar(p, "lendinginstr"),
  wb_status             = scalar(p, "status"),
  boardapprovaldate     = scalar(p, "boardapprovaldate"),
  approvalfy_api        = scalar(p, "approvalfy"),
  closingdate_api       = scalar(p, "closingdate"),        # схоже, фактична/переглянута
  totalamt              = num(scalar(p, "totalamt")),      # на момент затвердження -> c_i
  ibrdcommamt           = num(scalar(p, "ibrdcommamt")),
  idacommamt            = num(scalar(p, "idacommamt")),
  grantamt              = num(scalar(p, "grantamt")),
  lendprojectcost       = num(scalar(p, "lendprojectcost")),
  curr_total_commitment = num(scalar(p, "curr_total_commitment")), # ПОСТФАКТУМ — лише для аудиту
  sector1_name = scalar(p, "sector1"), sector1_pct = pct(p, "sector1"),
  sector2_name = scalar(p, "sector2"), sector2_pct = pct(p, "sector2"),
  sector3_name = scalar(p, "sector3"), sector3_pct = pct(p, "sector3")
)) |> distinct(project_id, .keep_all = TRUE)

write_csv(wb, sprintf("wb_projects_%s.csv", run_date), na = "")   # "NA" = Намібія, не пропуск

# ---- 3. Інвентар полів API ---------------------------------------------------
inv <- tibble(field = unlist(map(projects, names))) |>
  count(field, name = "n_present") |>
  mutate(share = round(n_present / length(projects), 3)) |>
  arrange(desc(n_present))
write_csv(inv, sprintf("fields_inventory_%s.csv", run_date))
cat("\nПоля, схожі на дати закриття/тривалість:\n")
print(filter(inv, grepl("clos|date|durat|end", field, ignore.case = TRUE)), n = 50)

# ---- 4. Приєднання до IEG ----------------------------------------------------
ieg_file <- list.files(pattern = "^IEG_ratings_.*\\.csv$")[1]
cat("\nФайл IEG:", ieg_file, "\n")
ieg <- read_csv(ieg_file, show_col_types = FALSE) |> distinct()

joined <- ieg |> left_join(wb, by = c("Project ID" = "project_id"))
write_csv(joined, sprintf("ieg_with_costs_%s.csv", run_date))

has_cost <- !is.na(joined$totalamt) & joined$totalamt > 0
win <- joined$`Approval FY` >= cohort_from & joined$`Approval FY` <= cohort_to
cat("\n==== Результат приєднання ====\n")
cat("Рядків IEG:", nrow(joined), "\n")
cat("Знайдено в API:", sum(!is.na(joined$wb_project_name)), "\n")
cat("Є totalamt > 0 (усі роки):", sum(has_cost), sprintf("(%.1f%%)\n", 100 * mean(has_cost)))
cat(sprintf("Є totalamt > 0 (когорти %d–%d): %d з %d (%.1f%%)\n",
            cohort_from, cohort_to, sum(has_cost & win), sum(win), 100 * mean(has_cost[win])))
cat("Розбіжність року затвердження IEG vs API:",
    sum(as.integer(joined$approvalfy_api) != joined$`Approval FY`, na.rm = TRUE), "\n")
print(joined |> filter(win) |> group_by(`Approval FY`) |>
        summarise(n = n(), with_cost = sum(totalamt > 0, na.rm = TRUE)), n = 20)

# ---- Журнал відтворюваності --------------------------------------------------
writeLines(c(paste("run_date:", run_date), paste("api_total:", total),
             capture.output(sessionInfo())),
           sprintf("log_00_fetch_%s.txt", run_date))
cat("\nГотово. Надішліть мені вивід консолі або просто скажіть 'готово'.\n")
