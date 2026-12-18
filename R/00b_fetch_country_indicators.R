# =============================================================================
# 00b_fetch_country_indicators.R
# JISEO / World Bank IEG — показники країн для ознак «на момент затвердження».
#
# Джерело: World Bank Indicators API v2 (https://api.worldbank.org/v2), CC BY 4.0.
#   WDI (source 2): зростання ВВП, інфляція, ВВП на душу (const. USD), населення,
#                   зовнішній борг (% ВНД)
#   WGI (source 3, редакція 2025): шість оцінок врядування *.EST
# Вихід: country_indicators_<дата>.csv — iso2 × рік × показник (довгий формат)
#        log_00b_indicators_<дата>.txt
#
# Застереження для статті: WDI і WGI публікуються в переглянутому вигляді
# (WGI-2025 перераховано для всієї історії), тож значення за ранні роки
# не точно ті, що бачив Банк у момент затвердження. Це визнається в обмеженнях;
# лаг у 2 роки (див. 02_splits.R) зменшує, але не усуває проблему.
# =============================================================================

need <- c("httr2", "jsonlite", "dplyr", "readr", "purrr")
miss <- need[!vapply(need, requireNamespace, logical(1), quietly = TRUE)]
if (length(miss)) install.packages(miss)
suppressPackageStartupMessages({
  library(httr2); library(jsonlite); library(dplyr); library(readr); library(purrr)
})

base_dir <- Sys.getenv("JISEO_DIR", getwd())
setwd(base_dir)
run_date <- format(Sys.Date(), "%Y-%m-%d")
years    <- "1965:2025"

indicators <- c(
  gdp_growth   = "NY.GDP.MKTP.KD.ZG",
  inflation    = "FP.CPI.TOTL.ZG",
  gdp_pc       = "NY.GDP.PCAP.KD",
  population   = "SP.POP.TOTL",
  ext_debt_gni = "DT.DOD.DECT.GN.ZS",
  wgi_cc = "GOV_WGI_CC.EST", wgi_ge = "GOV_WGI_GE.EST", wgi_pv = "GOV_WGI_PV.EST",
  wgi_rl = "GOV_WGI_RL.EST", wgi_rq = "GOV_WGI_RQ.EST", wgi_va = "GOV_WGI_VA.EST"
)

fetch_indicator <- function(code) {
  page <- 1; out <- list()
  repeat {
    resp <- request(sprintf("https://api.worldbank.org/v2/country/all/indicator/%s", code)) |>
      req_url_query(format = "json", date = years, per_page = 20000, page = page) |>
      req_user_agent("JISEO-IEG research (academic, non-commercial)") |>
      req_retry(max_tries = 5, backoff = ~ 5) |>
      req_timeout(180) |>
      req_perform()
    js <- fromJSON(resp_body_string(resp), flatten = TRUE)
    if (length(js) < 2 || is.null(js[[2]]) || length(js[[2]]) == 0)
      stop("Порожня відповідь для ", code, ": ", toJSON(js[[1]], auto_unbox = TRUE))
    out[[page]] <- as_tibble(js[[2]])
    if (page >= as.integer(js[[1]]$pages)) break
    page <- page + 1; Sys.sleep(1)
  }
  bind_rows(out)
}

res <- imap(indicators, \(code, short) {
  cat("Завантажую", short, "(", code, ") ... ")
  x <- tryCatch(fetch_indicator(code), error = \(e) { cat("ПОМИЛКА:", conditionMessage(e), "\n"); NULL })
  if (is.null(x)) return(NULL)
  x <- x |>
    transmute(iso2 = country.id, iso3 = countryiso3code, country_name = country.value,
              year = as.integer(date), indicator = short, code = code, value = as.numeric(value)) |>
    filter(!is.na(value))
  cat(nrow(x), "значень\n")
  x
})

ind <- bind_rows(res)
write_csv(ind, sprintf("country_indicators_%s.csv", run_date))

cov <- ind |> group_by(indicator) |>
  summarise(n = n(), countries = n_distinct(iso2), first_year = min(year), last_year = max(year))
print(cov, n = 20)
writeLines(c(paste("run_date:", run_date), paste("years:", years),
             capture.output(print(cov, n = 20)), capture.output(sessionInfo())),
           sprintf("log_00b_indicators_%s.txt", run_date))
cat("\nГотово: country_indicators_", run_date, ".csv\n", sep = "")
