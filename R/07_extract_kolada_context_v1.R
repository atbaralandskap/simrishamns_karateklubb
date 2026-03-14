suppressPackageStartupMessages({
  library(readxl)
  library(readr)
  library(dplyr)
  library(stringr)
  library(tidyr)
})

dir.create(file.path("data", "features"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path("docs", "run_logs"), recursive = TRUE, showWarnings = FALSE)

kolada_path <- file.path("data", "raw", "google_drive", "Kolada rapport.xlsx")
if (!file.exists(kolada_path)) {
  stop("Missing input: data/raw/google_drive/Kolada rapport.xlsx")
}

read_kolada_sheet <- function(sheet_name) {
  x <- readxl::read_excel(kolada_path, sheet = sheet_name)
  if (ncol(x) < 9) {
    stop(sprintf("Sheet %s has fewer than 9 columns.", sheet_name))
  }

  names(x)[1:9] <- c(
    "nyckeltalsid", "nyckeltal", "nyckeltalsbeskrivning", "omrade",
    "value_2020", "value_2021", "value_2022", "value_2023", "value_2024"
  )

  x %>%
    mutate(
      source_sheet = sheet_name,
      across(starts_with("value_"), ~ suppressWarnings(readr::parse_number(as.character(.x), locale = locale(decimal_mark = ".", grouping_mark = " ")))),
      nyckeltalsid = as.character(nyckeltalsid),
      nyckeltal = as.character(nyckeltal),
      nyckeltalsbeskrivning = as.character(nyckeltalsbeskrivning),
      omrade = as.character(omrade)
    ) %>%
    filter(!is.na(nyckeltalsid), !is.na(nyckeltal))
}

kolada_raw <- bind_rows(
  read_kolada_sheet("Resurser"),
  read_kolada_sheet("Utbud fritid"),
  read_kolada_sheet("Analysunderlag")
)

selected_ids <- c(
  "N09102", # Kostnad fritidsverksamhet, kr/inv
  "N09103", # Kostnad för fritidsverksamhet, andel av total driftskostnad, (%)
  "N01921", # Invånare 0-12 år, antal
  "N01927", # Invånare 13-18 år, antal
  "U01429", # Fysiskt aktiva minst 150 min/vecka
  "U01425", # Stillasittande > 7 timmar/dag
  "U09708", # Idrottshallar, samtliga, antal
  "U09717", # Idrottshallar, samtliga, antal/10 000 inv
  "U09843", # Idrottshall 18x36 till 22x42, antal/10 000 inv
  "U09864", # Idrottshall 22x42 eller större, antal/10 000 inv
  "U09905"  # Deltagartillfällen i hallidrotter per idrottshall
)

context_meta <- tibble::tribble(
  ~nyckeltalsid, ~report_use_priority, ~use_case, ~limitation,
  "N09102", "high", "Visar kommunens fritidskostnad per invånare som bakgrund till kommunens resursnivå inom fritidsområdet.", "Säger inget direkt om karate eller om hur resurserna fördelas mellan föreningar.",
  "N09103", "medium", "Visar hur stor andel av kommunens driftkostnad som går till fritidsverksamhet.", "Övergripande ekonomiskt mått utan direkt koppling till klubbens lokalfråga.",
  "N01921", "medium", "Visar storleken på det yngre barnunderlaget i kommunen.", "Demografiskt stöd, inte verksamhetsdata för klubben.",
  "N01927", "medium", "Visar storleken på tonårsunderlaget i kommunen.", "Demografiskt stöd, inte verksamhetsdata för klubben.",
  "U01429", "medium", "Kan användas som folkhälsokontext om vikten av fysisk aktivitet.", "Kommunnivåmått för vuxna 16-84 år, inte barn och unga i klubben.",
  "U01425", "low", "Kan användas som kompletterande folkhälsokontext om stillasittande.", "Samma begränsning som ovan och riskerar att bli för indirekt.",
  "U09708", "high", "Visar hur många idrottshallar kommunen totalt har enligt anläggningsenkäten.", "Säger inget om bokningsläge eller karateanpassning.",
  "U09717", "high", "Visar halltäthet per 10 000 invånare och fungerar bra i kommunbakgrund.", "Säger inget om tillgängliga tider eller ändamålsenlighet för kampsport.",
  "U09843", "medium", "Visar tillgång till mindre idrottshallar per capita.", "Karate kräver inte nödvändigtvis just denna hallkategori och måttet är inte sport-specifikt.",
  "U09864", "medium", "Visar tillgång till större idrottshallar per capita.", "Säger inget om faktiskt nyttjande av dessa hallar för karate.",
  "U09905", "low", "Kan indikera belastning på idrottshallar genom hallidrotter i kommunen.", "Karate ingår inte i de fem idrotter som ingår i nyckeltalet och bör därför bara användas mycket försiktigt."
)

kolada_context <- kolada_raw %>%
  filter(nyckeltalsid %in% selected_ids) %>%
  left_join(context_meta, by = "nyckeltalsid") %>%
  mutate(
    latest_year = case_when(
      !is.na(value_2024) ~ 2024,
      !is.na(value_2023) ~ 2023,
      !is.na(value_2022) ~ 2022,
      !is.na(value_2021) ~ 2021,
      !is.na(value_2020) ~ 2020,
      TRUE ~ NA_real_
    ),
    latest_value = dplyr::coalesce(value_2024, value_2023, value_2022, value_2021, value_2020),
    recommended_for_main_report = case_when(
      report_use_priority %in% c("high", "medium") ~ "ja",
      TRUE ~ "nej eller bara fotnot"
    )
  ) %>%
  select(
    nyckeltalsid,
    nyckeltal,
    source_sheet,
    omrade,
    latest_year,
    latest_value,
    value_2020,
    value_2021,
    value_2022,
    value_2023,
    value_2024,
    report_use_priority,
    recommended_for_main_report,
    use_case,
    limitation,
    nyckeltalsbeskrivning
  ) %>%
  arrange(desc(report_use_priority), nyckeltalsid)

run_log <- tibble::tibble(
  check = c(
    "kolada_source_exists",
    "selected_indicator_count_requested",
    "selected_indicator_count_found",
    "missing_selected_indicator_count"
  ),
  value = c(
    file.exists(kolada_path),
    length(selected_ids),
    nrow(kolada_context),
    length(setdiff(selected_ids, kolada_context$nyckeltalsid))
  )
)

readr::write_csv(kolada_context, file.path("data", "features", "kolada_context_metrics_v1.csv"))
readr::write_csv(run_log, file.path("docs", "run_logs", "kolada_extract_v1_run_log.csv"))

message("Built Kolada context extract:")
message("- data/features/kolada_context_metrics_v1.csv")
message("- docs/run_logs/kolada_extract_v1_run_log.csv")
