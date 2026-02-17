suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
})

input_path <- file.path("data", "processed", "skane_klubbar_clean.csv")
if (!file.exists(input_path)) stop("Missing input: data/processed/skane_klubbar_clean.csv. Run 01_ingest_and_validate.R first.")

skane_joined <- readr::read_csv(input_path, show_col_types = FALSE)

percapita <- skane_joined %>%
  filter(!is.na(kommun_namn), !is.na(befolkning), befolkning > 0) %>%
  group_by(kommun_namn, befolkning) %>%
  summarise(
    medlemmar = sum(medlemmar, na.rm = TRUE),
    lok_stod = sum(lok_stod, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    medlemmar_per_10000 = (medlemmar / befolkning) * 10000,
    lokstod_per_10000 = (lok_stod / befolkning) * 10000
  ) %>%
  arrange(desc(medlemmar_per_10000))

readr::write_csv(percapita, file.path("data", "processed", "percapita_metrics.csv"))
