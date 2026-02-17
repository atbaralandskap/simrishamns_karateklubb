suppressPackageStartupMessages({
  library(readr)
  library(readxl)
  library(dplyr)
  library(stringr)
  library(tidyr)
})

source("R/utils.R")

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)

dojo_path <- file.path("data", "raw", "dojo_mm_2024.xlsx")
pop_path <- file.path("data", "raw", "befolkning_skane.csv")
bidrag_path <- file.path("data", "raw", "driftbidrag_2023_2024.xlsx")
overrides_path <- file.path("config", "manual_overrides.csv")

if (!file.exists(dojo_path)) stop("Missing input: data/raw/dojo_mm_2024.xlsx")
if (!file.exists(pop_path)) stop("Missing input: data/raw/befolkning_skane.csv")
if (!file.exists(bidrag_path)) stop("Missing input: data/raw/driftbidrag_2023_2024.xlsx")

sheet_candidates <- readxl::excel_sheets(dojo_path)
normalized_sheets <- normalize_text(sheet_candidates)
skane_idx <- which(str_detect(normalized_sheets, "skane"))[1]
if (is.na(skane_idx)) skane_idx <- 1

skane_raw <- readxl::read_excel(dojo_path, sheet = sheet_candidates[skane_idx])
if (ncol(skane_raw) < 7) stop("Dojo sheet has fewer than 7 columns; cannot map canonical schema.")

skane <- skane_raw %>%
  dplyr::select(1:7) %>%
  rlang::set_names(c("kommun", "forening", "kommentar", "lok_stod", "egen_dojo", "medlemmar", "befolkning_input")) %>%
  mutate(
    kommun = str_squish(as.character(kommun)),
    forening = str_squish(as.character(forening)),
    lok_stod = readr::parse_number(as.character(lok_stod), locale = locale(grouping_mark = " ", decimal_mark = ",")),
    medlemmar = readr::parse_number(as.character(medlemmar), locale = locale(grouping_mark = " ", decimal_mark = ",")),
    befolkning_input = readr::parse_number(as.character(befolkning_input), locale = locale(grouping_mark = " ", decimal_mark = ",")),
    egen_dojo = if_else(str_starts(str_to_upper(as.character(egen_dojo)), "J"), "J", "N"),
    kommun_key = normalize_text(kommun)
  )

assert_required_columns(skane, c("kommun", "forening", "lok_stod", "medlemmar", "kommun_key"), "skane")
if (any(is.na(skane$forening) | skane$forening == "")) stop("Found missing `forening` values in dojo data.")

pop_raw <- readr::read_csv(
  pop_path,
  skip = 1,
  locale = locale(encoding = "latin1"),
  show_col_types = FALSE
)

names(pop_raw) <- c("region", "befolkning")
pop_clean <- pop_raw %>%
  mutate(
    region = as.character(region),
    kommunkod = str_extract(region, "^\\d{4}"),
    kommun_namn = str_squish(str_remove(region, "^\\d{4}\\s*")),
    kommun_key = normalize_text(kommun_namn),
    befolkning = as.numeric(befolkning)
  ) %>%
  filter(!is.na(kommun_key), !is.na(befolkning))

assert_required_columns(pop_clean, c("kommun_key", "befolkning"), "population")

skane_joined <- skane %>%
  left_join(pop_clean %>% select(kommun_key, kommun_namn, kommunkod, befolkning), by = "kommun_key")

skane_joined <- skane_joined %>%
  mutate(
    kommun_namn = coalesce(kommun_namn, kommun),
    befolkning = coalesce(befolkning, befolkning_input)
  )

if (file.exists(overrides_path)) {
  overrides <- readr::read_csv(overrides_path, show_col_types = FALSE) %>%
    mutate(forening = as.character(forening))
  skane_joined <- skane_joined %>%
    left_join(overrides %>% select(forening, befolkning_override), by = "forening") %>%
    mutate(befolkning = coalesce(befolkning_override, befolkning)) %>%
    select(-befolkning_override)
}

missing_population <- skane_joined %>% filter(is.na(befolkning))
if (nrow(missing_population) > 0) {
  warning(sprintf("Population missing for %s rows. See data/processed/validation_log.csv", nrow(missing_population)))
}

validation_log <- tibble::tibble(
  check = c("rows_skane", "rows_population", "rows_after_join", "rows_missing_population"),
  value = c(nrow(skane), nrow(pop_clean), nrow(skane_joined), nrow(missing_population))
)

readr::write_csv(skane_joined, file.path("data", "processed", "skane_klubbar_clean.csv"))
readr::write_csv(validation_log, file.path("data", "processed", "validation_log.csv"))

get_bidrag_sheet <- function(path, year_label) {
  sheets <- readxl::excel_sheets(path)
  idx <- which(str_detect(normalize_text(sheets), year_label))[1]
  if (is.na(idx)) return(NULL)
  sheet_name <- sheets[idx]
  x <- readxl::read_excel(path, sheet = sheet_name)
  nm <- names(x)
  kund_col <- nm[str_detect(normalize_text(nm), "^kund$|forening|frening")][1]
  belopp_col <- nm[str_detect(normalize_text(nm), "belopp")][1]
  if (is.na(kund_col) || is.na(belopp_col)) return(NULL)
  x %>%
    transmute(
      kund = as.character(.data[[kund_col]]),
      belopp = readr::parse_number(as.character(.data[[belopp_col]]), locale = locale(grouping_mark = " ", decimal_mark = ",")),
      bidragsar = as.integer(year_label)
    )
}

bidrag_2023 <- get_bidrag_sheet(bidrag_path, "2023")
bidrag_2024 <- get_bidrag_sheet(bidrag_path, "2024")

if (is.null(bidrag_2023) || is.null(bidrag_2024)) {
  warning("Could not parse bidrag sheets by year. Check workbook column headers.")
} else {
  bidrag_long <- bind_rows(bidrag_2023, bidrag_2024) %>%
    filter(!is.na(kund), kund != "") %>%
    group_by(kund, bidragsar) %>%
    summarise(belopp = sum(belopp, na.rm = TRUE), .groups = "drop")
  readr::write_csv(bidrag_long, file.path("data", "processed", "driftbidrag_long.csv"))
}
