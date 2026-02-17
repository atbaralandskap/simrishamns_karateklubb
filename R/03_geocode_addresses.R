suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(stringr)
})

source("R/utils.R")

input_path <- file.path("data", "raw", "foreningsadresser_simrishamn_full.csv")
output_path <- file.path("data", "processed", "foreningsadresser_simrishamn_geocoded.csv")

if (!file.exists(input_path)) stop("Missing input: data/raw/foreningsadresser_simrishamn_full.csv")

df <- readr::read_csv(input_path, locale = locale(encoding = "latin1"), show_col_types = FALSE)
names(df) <- c("forening", "adress", "kalla", "status")

df <- df %>%
  mutate(
    forening = as.character(forening),
    adress = as.character(adress),
    status = as.character(status)
  )

run_geocoding <- identical(tolower(Sys.getenv("RUN_GEOCODING", "false")), "true")

classify_geocode_quality <- function(df) {
  df %>%
    mutate(
      has_coords = !is.na(x_sweref99tm) & !is.na(y_sweref99tm),
      score_num = suppressWarnings(as.numeric(score)),
      geoadress_norm = normalize_text(coalesce(geoadress, "")),
      adress_norm = normalize_text(coalesce(adress, "")),
      is_kommun_level = str_detect(geoadress_norm, "kommun"),
      is_exact_match = geoadress_norm != "" & adress_norm != "" & geoadress_norm == adress_norm,
      geocode_quality = case_when(
        !has_coords ~ "low",
        is_kommun_level ~ "low",
        !is.na(score_num) & score_num >= 90 ~ "high",
        !is.na(score_num) & score_num >= 80 ~ "medium",
        is_exact_match ~ "medium",
        TRUE ~ "low"
      ),
      geocode_quality_reason = case_when(
        !has_coords ~ "No coordinates",
        is_kommun_level ~ "Municipality-level geocode",
        !is.na(score_num) & score_num >= 90 ~ "High geocoder score (>=90)",
        !is.na(score_num) & score_num >= 80 ~ "Moderate geocoder score (80-89.9)",
        is_exact_match ~ "Address text matches geocoded address",
        TRUE ~ "Low confidence match"
      )
    ) %>%
    select(-has_coords, -score_num, -geoadress_norm, -adress_norm, -is_kommun_level, -is_exact_match)
}

if (run_geocoding) {
  if (!requireNamespace("tidygeocoder", quietly = TRUE)) {
    stop("RUN_GEOCODING=true but package `tidygeocoder` is not installed.")
  }
  if (!requireNamespace("sf", quietly = TRUE)) {
    stop("RUN_GEOCODING=true but package `sf` is not installed.")
  }

  df_geo <- df %>%
    mutate(query = paste(forening, "Simrishamns kommun, Sweden")) %>%
    tidygeocoder::geocode(
      address = query,
      method = "arcgis",
      lat = lat,
      long = lon,
      full_results = TRUE
    ) %>%
    mutate(
      adress = if_else(!is.na(`attributes.Match_addr`), `attributes.Match_addr`, adress),
      status = if_else(is.na(lat), "geocoding_failed", "geocoded")
    ) %>%
    select(
      forening,
      adress,
      geoadress = `attributes.Match_addr`,
      lat,
      lon,
      score,
      city = `attributes.City`,
      postal = `attributes.Postal`,
      status
    )

  df_sf <- df_geo %>%
    filter(!is.na(lat), !is.na(lon)) %>%
    sf::st_as_sf(coords = c("lon", "lat"), crs = 4326) %>%
    sf::st_transform(3006)

  coords <- sf::st_coordinates(df_sf)
  df_out <- df_sf %>%
    mutate(x_sweref99tm = coords[, 1], y_sweref99tm = coords[, 2]) %>%
    sf::st_drop_geometry()

  df_out <- classify_geocode_quality(df_out)
  readr::write_csv(df_out, output_path)
} else {
  legacy_geo_path <- file.path("data", "foreningsadresser_simrishamn_geokodad.csv")
  if (file.exists(legacy_geo_path)) {
    legacy <- readr::read_csv(legacy_geo_path, locale = locale(encoding = "latin1"), show_col_types = FALSE)
    legacy_names <- normalize_text(names(legacy))

    pick_col <- function(pattern) {
      idx <- which(str_detect(legacy_names, pattern))[1]
      if (is.na(idx)) return(NULL)
      names(legacy)[idx]
    }

    forening_col <- pick_col("forening|frening")
    if (is.null(forening_col) && ncol(legacy) >= 1) forening_col <- names(legacy)[1]
    adress_col <- pick_col("^adress$")
    if (is.null(adress_col) && ncol(legacy) >= 2) adress_col <- names(legacy)[2]
    geoadress_col <- pick_col("geoadress|match addr")
    city_col <- pick_col("^city$")
    postal_col <- pick_col("postal")
    x_col <- pick_col("^x sweref99tm$|x sweref99 tm")
    if (is.null(x_col) && "x_sweref99tm" %in% names(legacy)) x_col <- "x_sweref99tm"
    y_col <- pick_col("^y sweref99tm$|y sweref99 tm")
    if (is.null(y_col) && "y_sweref99tm" %in% names(legacy)) y_col <- "y_sweref99tm"
    score_col <- pick_col("^score$")

    if (!is.null(forening_col) && !is.null(x_col) && !is.null(y_col)) {
      df_out <- legacy %>%
        transmute(
          forening = as.character(.data[[forening_col]]),
          adress = if (!is.null(adress_col)) as.character(.data[[adress_col]]) else NA_character_,
          geoadress = if (!is.null(geoadress_col)) as.character(.data[[geoadress_col]]) else NA_character_,
          lat = NA_real_,
          lon = NA_real_,
          score = if (!is.null(score_col)) suppressWarnings(as.numeric(.data[[score_col]])) else NA_real_,
          city = if (!is.null(city_col)) as.character(.data[[city_col]]) else NA_character_,
          postal = if (!is.null(postal_col)) as.character(.data[[postal_col]]) else NA_character_,
          x_sweref99tm = suppressWarnings(as.numeric(.data[[x_col]])),
          y_sweref99tm = suppressWarnings(as.numeric(.data[[y_col]])),
          status = "from_legacy_geocoded_file"
        )
    } else {
      df_out <- df %>%
        mutate(
          geoadress = NA_character_,
          lat = NA_real_,
          lon = NA_real_,
          score = NA_real_,
          city = NA_character_,
          postal = NA_character_,
          x_sweref99tm = NA_real_,
          y_sweref99tm = NA_real_,
          status = if_else(is.na(adress) | adress == "", "pending_address", "pending_geocoding")
        ) %>%
        select(forening, adress, geoadress, lat, lon, score, city, postal, x_sweref99tm, y_sweref99tm, status)
    }
  } else {
    df_out <- df %>%
      mutate(
        geoadress = NA_character_,
        lat = NA_real_,
        lon = NA_real_,
        score = NA_real_,
        city = NA_character_,
        postal = NA_character_,
        x_sweref99tm = NA_real_,
        y_sweref99tm = NA_real_,
        status = if_else(is.na(adress) | adress == "", "pending_address", "pending_geocoding")
      ) %>%
      select(forening, adress, geoadress, lat, lon, score, city, postal, x_sweref99tm, y_sweref99tm, status)
  }

  df_out <- classify_geocode_quality(df_out)
  readr::write_csv(df_out, output_path)
}
