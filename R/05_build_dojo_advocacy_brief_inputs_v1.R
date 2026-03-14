suppressPackageStartupMessages({
  library(readr)
  library(readxl)
  library(dplyr)
  library(stringr)
  library(tidyr)
})

source("R/utils.R")

dir.create(file.path("data", "features"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path("docs", "run_logs"), recursive = TRUE, showWarnings = FALSE)

parse_num_sv <- function(x) {
  readr::parse_number(
    as.character(x),
    locale = readr::locale(decimal_mark = ".", grouping_mark = " ")
  )
}

pick_existing_path <- function(candidates, label) {
  match_path <- candidates[file.exists(candidates)][1]
  if (is.na(match_path) || length(match_path) == 0) {
    stop(sprintf("Missing input for %s. Checked: %s", label, paste(candidates, collapse = ", ")))
  }
  match_path
}

find_sheet <- function(path, pattern) {
  sheets <- readxl::excel_sheets(path)
  idx <- which(str_detect(normalize_text(sheets), pattern))[1]
  if (is.na(idx)) {
    stop(sprintf("Could not find sheet matching '%s' in %s", pattern, path))
  }
  sheets[idx]
}

club_name <- "Simrishamns Karateklubb"
club_key <- normalize_text(club_name)

dojo_path <- pick_existing_path(
  c(
    file.path("data", "raw", "google_drive", "Dojo", "Dojo mm 2024.xlsx"),
    file.path("data", "raw", "new_take", "Dojo mm 2024.xlsx"),
    file.path("data", "raw", "dojo_mm_2024.xlsx")
  ),
  "dojo benchmark workbook"
)

lok_path <- pick_existing_path(
  c(
    file.path("data", "raw", "google_drive", "Dojo", "LOK 2023 och 2024 - Ifylld av Simrishamns kommun.xls"),
    file.path("data", "raw", "google_drive", "Dojo", "LOK 2023 och 2024.xlsx"),
    file.path("data", "raw", "new_take", "LOK 2023 och 2024 - Ifylld av Simrishamns kommun.xls"),
    file.path("data", "raw", "new_take", "LOK 2023 och 2024.xlsx")
  ),
  "LOK workbook"
)

drift_path <- pick_existing_path(
  c(
    file.path("data", "raw", "google_drive", "Dojo", "driftbidrag 2023 och 2024.xlsx"),
    file.path("data", "raw", "new_take", "driftbidrag 2023 och 2024.xlsx"),
    file.path("data", "raw", "driftbidrag_2023_2024.xlsx")
  ),
  "driftbidrag workbook"
)

rules_path <- pick_existing_path(
  c(
    file.path("data", "raw", "google_drive", "Dojo", "Kommunens regler för LOK stöd.docx"),
    file.path("data", "raw", "new_take", "Kommunens regler för LOK stöd.docx")
  ),
  "municipal LOK rules"
)

budget_path <- pick_existing_path(
  c(
    file.path("data", "raw", "google_drive", "Dojo", "Simrishamns kommuns budget 2025.pdf"),
    file.path("data", "raw", "new_take", "Simrishamns kommuns budget 2025.pdf")
  ),
  "municipal budget"
)

dojo_sheet <- find_sheet(dojo_path, "skane")
dojo_raw <- readxl::read_excel(dojo_path, sheet = dojo_sheet)
if (ncol(dojo_raw) < 7) {
  stop("Dojo workbook has fewer than 7 columns in the Skane sheet.")
}

dojo_benchmark <- dojo_raw %>%
  dplyr::select(1:7) %>%
  rlang::set_names(c("kommun", "forening", "kommentar", "lok_stod", "egen_dojo", "medlemmar", "befolkning")) %>%
  mutate(
    kommun = as.character(kommun),
    forening = str_squish(as.character(forening)),
    kommentar = as.character(kommentar),
    lok_stod = parse_num_sv(lok_stod),
    egen_dojo = str_squish(as.character(egen_dojo)),
    medlemmar = parse_num_sv(medlemmar),
    befolkning = parse_num_sv(befolkning),
    dojo_access = case_when(
      egen_dojo %in% c("J", "J delas") ~ "Har tillgång till dojo",
      egen_dojo == "N" ~ "Ingen egen dojo",
      TRUE ~ "Oklart"
    ),
    medlemmar_per_10000 = if_else(!is.na(befolkning) & befolkning > 0, medlemmar / befolkning * 10000, NA_real_),
    forening_key = normalize_text(forening)
  ) %>%
  filter(!is.na(forening), forening != "")

assert_required_columns(
  dojo_benchmark,
  c("forening", "lok_stod", "egen_dojo", "medlemmar", "befolkning", "medlemmar_per_10000", "forening_key"),
  "dojo benchmark data"
)

club_benchmark <- dojo_benchmark %>%
  arrange(desc(medlemmar_per_10000), desc(medlemmar), forening) %>%
  mutate(rank_medlemmar_per_10000 = row_number()) %>%
  filter(forening_key == club_key)

if (nrow(club_benchmark) != 1) {
  stop(sprintf("Expected exactly one benchmark row for %s, found %s", club_name, nrow(club_benchmark)))
}

benchmark_top <- dojo_benchmark %>%
  arrange(desc(medlemmar_per_10000), desc(medlemmar), forening) %>%
  mutate(rank_medlemmar_per_10000 = row_number()) %>%
  select(rank_medlemmar_per_10000, forening, dojo_access, egen_dojo, medlemmar, befolkning, medlemmar_per_10000, lok_stod) %>%
  slice_head(n = 10)

benchmark_summary <- dojo_benchmark %>%
  mutate(dojo_access = factor(dojo_access, levels = c("Har tillgång till dojo", "Ingen egen dojo", "Oklart"))) %>%
  group_by(dojo_access) %>%
  summarise(
    antal_klubbar = n(),
    snitt_medlemmar = round(mean(medlemmar, na.rm = TRUE), 1),
    median_medlemmar = round(median(medlemmar, na.rm = TRUE), 1),
    snitt_lok_stod = round(mean(lok_stod, na.rm = TRUE), 1),
    median_lok_stod = round(median(lok_stod, na.rm = TRUE), 1),
    snitt_medlemmar_per_10000 = round(mean(medlemmar_per_10000, na.rm = TRUE), 1),
    .groups = "drop"
  ) %>%
  filter(!is.na(dojo_access))

lok_summary_2023 <- readxl::read_excel(lok_path, sheet = readxl::excel_sheets(lok_path)[2])
lok_summary_2024 <- readxl::read_excel(lok_path, sheet = readxl::excel_sheets(lok_path)[4])

club_lok_2023 <- lok_summary_2023 %>%
  filter(normalize_text(as.character(.[[2]])) == club_key | normalize_text(as.character(.[[6]])) == club_key) %>%
  transmute(
    forening = as.character(.[[2]]),
    statligt_lok = parse_num_sv(.[[4]]),
    kommunalt_lok = parse_num_sv(.[[9]])
  )

club_lok_2024 <- lok_summary_2024 %>%
  filter(normalize_text(as.character(.[[1]])) == club_key | normalize_text(as.character(.[[5]])) == club_key) %>%
  transmute(
    forening = as.character(.[[1]]),
    statligt_lok = parse_num_sv(.[[3]]),
    kommunalt_lok = parse_num_sv(.[[8]])
  )

if (nrow(club_lok_2023) != 1 || nrow(club_lok_2024) != 1) {
  stop(sprintf(
    "Expected one LOK summary row for %s in each year, found %s rows for 2023 and %s rows for 2024",
    club_name,
    nrow(club_lok_2023),
    nrow(club_lok_2024)
  ))
}

read_drift_sheet <- function(path, sheet_name) {
  x <- readxl::read_excel(path, sheet = sheet_name)
  name_map <- normalize_text(names(x))
  kund_col <- which(str_detect(name_map, "kund|forening"))[1]
  belopp_col <- which(str_detect(name_map, "belopp"))[1]
  if (is.na(kund_col) || is.na(belopp_col)) {
    stop(sprintf("Could not detect kund/belopp columns in drift sheet %s", sheet_name))
  }
  year_guess <- readr::parse_number(sheet_name)
  x %>%
    transmute(
      kund = str_squish(as.character(.data[[names(x)[kund_col]]])),
      belopp = parse_num_sv(.data[[names(x)[belopp_col]]]),
      bidragsar = as.integer(year_guess)
    ) %>%
    filter(!is.na(kund), kund != "")
}

drift_sheets <- readxl::excel_sheets(drift_path)
drift_long <- bind_rows(lapply(drift_sheets, function(s) read_drift_sheet(drift_path, s))) %>%
  mutate(kund_key = normalize_text(kund))

club_drift <- drift_long %>%
  filter(kund_key == club_key) %>%
  arrange(bidragsar)

drift_context_2024 <- drift_long %>%
  filter(bidragsar == 2024) %>%
  arrange(desc(belopp), kund) %>%
  mutate(rank_belopp_2024 = row_number()) %>%
  select(rank_belopp_2024, kund, belopp) %>%
  slice_head(n = 10)

source_table <- tibble::tibble(
  source_id = c("dojo_benchmark", "lok_summary", "driftbidrag", "lok_rules", "budget_2025"),
  title = c(
    "Dojo mm 2024.xlsx",
    "LOK 2023 och 2024 - Ifylld av Simrishamns kommun.xls",
    "driftbidrag 2023 och 2024.xlsx",
    "Kommunens regler för LOK stöd.docx",
    "Simrishamns kommuns budget 2025.pdf"
  ),
  path = c(dojo_path, lok_path, drift_path, rules_path, budget_path),
  used_for = c(
    "Benchmarking, members, own dojo status",
    "State and municipal LOK support for the club",
    "Whether the club appears in facility support payouts",
    "Municipal rules for local activity support",
    "Municipal priorities for children, young people, and culture/fritid"
  )
)

has_dojo_access_summary <- benchmark_summary %>%
  filter(dojo_access == "Har tillgång till dojo")

no_dojo_summary <- benchmark_summary %>%
  filter(dojo_access == "Ingen egen dojo")

metrics <- tibble::tibble(
  metric_id = c(
    "members_2024",
    "population_reference",
    "members_per_10000",
    "rank_members_per_10000",
    "benchmark_clubs",
    "own_dojo_status",
    "state_lok_2023",
    "state_lok_2024",
    "state_lok_change_kr",
    "state_lok_change_pct",
    "municipal_lok_2023",
    "municipal_lok_2024",
    "municipal_lok_change_kr",
    "municipal_lok_change_pct",
    "benchmark_with_dojo_access",
    "benchmark_without_dojo",
    "avg_members_with_dojo_access",
    "avg_members_without_dojo",
    "driftbidrag_hits_2023",
    "driftbidrag_hits_2024",
    "driftbidrag_recipients_2024",
    "driftbidrag_total_2024"
  ),
  label = c(
    "Medlemmar 2024",
    "Befolkning i kommunreferens",
    "Medlemmar per 10 000 invånare",
    "Placering i Skånebenchmark",
    "Antal benchmarkklubbar",
    "Tillgång till egen dojo",
    "Statligt LOK-stöd 2023",
    "Statligt LOK-stöd 2024",
    "Förändring statligt LOK-stöd",
    "Förändring statligt LOK-stöd (%)",
    "Kommunalt LOK-stöd 2023",
    "Kommunalt LOK-stöd 2024",
    "Förändring kommunalt LOK-stöd",
    "Förändring kommunalt LOK-stöd (%)",
    "Benchmarkklubbar med dojoåtkomst",
    "Benchmarkklubbar utan egen dojo",
    "Snittmedlemmar med dojoåtkomst",
    "Snittmedlemmar utan egen dojo",
    "Träffar i driftbidrag 2023",
    "Träffar i driftbidrag 2024",
    "Mottagare av driftbidrag 2024",
    "Total driftbidragssumma 2024"
  ),
  value_num = c(
    club_benchmark$medlemmar,
    club_benchmark$befolkning,
    round(club_benchmark$medlemmar_per_10000, 1),
    club_benchmark$rank_medlemmar_per_10000,
    nrow(dojo_benchmark),
    NA_real_,
    club_lok_2023$statligt_lok,
    club_lok_2024$statligt_lok,
    club_lok_2024$statligt_lok - club_lok_2023$statligt_lok,
    round((club_lok_2024$statligt_lok - club_lok_2023$statligt_lok) / club_lok_2023$statligt_lok * 100, 1),
    club_lok_2023$kommunalt_lok,
    club_lok_2024$kommunalt_lok,
    club_lok_2024$kommunalt_lok - club_lok_2023$kommunalt_lok,
    round((club_lok_2024$kommunalt_lok - club_lok_2023$kommunalt_lok) / club_lok_2023$kommunalt_lok * 100, 1),
    has_dojo_access_summary$antal_klubbar,
    no_dojo_summary$antal_klubbar,
    has_dojo_access_summary$snitt_medlemmar,
    no_dojo_summary$snitt_medlemmar,
    sum(club_drift$bidragsar == 2023),
    sum(club_drift$bidragsar == 2024),
    sum(drift_long$bidragsar == 2024),
    sum(drift_long$belopp[drift_long$bidragsar == 2024], na.rm = TRUE)
  ),
  value_text = c(
    as.character(club_benchmark$medlemmar),
    as.character(club_benchmark$befolkning),
    sprintf("%.1f", round(club_benchmark$medlemmar_per_10000, 1)),
    sprintf("%s av %s", club_benchmark$rank_medlemmar_per_10000, nrow(dojo_benchmark)),
    as.character(nrow(dojo_benchmark)),
    ifelse(club_benchmark$egen_dojo == "N", "Nej", club_benchmark$egen_dojo),
    as.character(club_lok_2023$statligt_lok),
    as.character(club_lok_2024$statligt_lok),
    as.character(club_lok_2024$statligt_lok - club_lok_2023$statligt_lok),
    sprintf("%.1f%%", round((club_lok_2024$statligt_lok - club_lok_2023$statligt_lok) / club_lok_2023$statligt_lok * 100, 1)),
    as.character(club_lok_2023$kommunalt_lok),
    as.character(club_lok_2024$kommunalt_lok),
    as.character(club_lok_2024$kommunalt_lok - club_lok_2023$kommunalt_lok),
    sprintf("%.1f%%", round((club_lok_2024$kommunalt_lok - club_lok_2023$kommunalt_lok) / club_lok_2023$kommunalt_lok * 100, 1)),
    as.character(has_dojo_access_summary$antal_klubbar),
    as.character(no_dojo_summary$antal_klubbar),
    as.character(has_dojo_access_summary$snitt_medlemmar),
    as.character(no_dojo_summary$snitt_medlemmar),
    as.character(sum(club_drift$bidragsar == 2023)),
    as.character(sum(club_drift$bidragsar == 2024)),
    as.character(sum(drift_long$bidragsar == 2024)),
    as.character(round(sum(drift_long$belopp[drift_long$bidragsar == 2024], na.rm = TRUE), 1))
  ),
  unit = c(
    "medlemmar",
    "invånare",
    "per 10 000 invånare",
    "placering",
    "antal klubbar",
    "ja/nej",
    "kronor",
    "kronor",
    "kronor",
    "procent",
    "kronor",
    "kronor",
    "kronor",
    "procent",
    "antal klubbar",
    "antal klubbar",
    "medlemmar",
    "medlemmar",
    "antal rader",
    "antal rader",
    "antal mottagare",
    "kronor"
  ),
  source_file = c(
    dojo_path,
    dojo_path,
    dojo_path,
    dojo_path,
    dojo_path,
    dojo_path,
    lok_path,
    lok_path,
    lok_path,
    lok_path,
    lok_path,
    lok_path,
    lok_path,
    lok_path,
    dojo_path,
    dojo_path,
    dojo_path,
    dojo_path,
    drift_path,
    drift_path,
    drift_path,
    drift_path
  )
)

run_log <- tibble::tibble(
  check = c(
    "dojo_source_exists",
    "lok_source_exists",
    "drift_source_exists",
    "club_rows_in_dojo_benchmark",
    "club_rows_in_lok_2023_summary",
    "club_rows_in_lok_2024_summary",
    "club_rows_in_driftbidrag"
  ),
  value = c(
    file.exists(dojo_path),
    file.exists(lok_path),
    file.exists(drift_path),
    nrow(club_benchmark),
    nrow(club_lok_2023),
    nrow(club_lok_2024),
    nrow(club_drift)
  )
)

readr::write_csv(metrics, file.path("data", "features", "dojo_advocacy_brief_metrics_v1.csv"))
readr::write_csv(benchmark_top, file.path("data", "features", "dojo_advocacy_brief_benchmark_top_v1.csv"))
readr::write_csv(benchmark_summary, file.path("data", "features", "dojo_advocacy_brief_benchmark_summary_v1.csv"))
readr::write_csv(drift_context_2024, file.path("data", "features", "dojo_advocacy_brief_driftbidrag_context_v1.csv"))
readr::write_csv(source_table, file.path("data", "features", "dojo_advocacy_brief_sources_v1.csv"))
readr::write_csv(run_log, file.path("docs", "run_logs", "dojo_advocacy_brief_v1_run_log.csv"))

message("Built dojo advocacy brief inputs:")
message("- data/features/dojo_advocacy_brief_metrics_v1.csv")
message("- data/features/dojo_advocacy_brief_benchmark_top_v1.csv")
message("- data/features/dojo_advocacy_brief_benchmark_summary_v1.csv")
message("- data/features/dojo_advocacy_brief_driftbidrag_context_v1.csv")
message("- data/features/dojo_advocacy_brief_sources_v1.csv")
message("- docs/run_logs/dojo_advocacy_brief_v1_run_log.csv")
