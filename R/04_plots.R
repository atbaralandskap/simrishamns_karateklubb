suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(ggplot2)
  library(tidyr)
})

dir.create(file.path("outputs", "figures"), recursive = TRUE, showWarnings = FALSE)

percapita_path <- file.path("data", "processed", "percapita_metrics.csv")
if (file.exists(percapita_path)) {
  percapita <- readr::read_csv(percapita_path, show_col_types = FALSE)

  p_members <- ggplot(percapita, aes(x = reorder(kommun_namn, medlemmar_per_10000), y = medlemmar_per_10000)) +
    geom_col(fill = "#1f78b4") +
    coord_flip() +
    labs(
      title = "Karate-medlemmar per 10 000 invanare",
      x = "Kommun",
      y = "Medlemmar per 10 000 invanare"
    ) +
    theme_minimal(base_size = 12)

  ggsave(file.path("outputs", "figures", "medlemmar_per_10000.png"), p_members, width = 10, height = 6, dpi = 150)

  p_lokstod <- ggplot(percapita, aes(x = reorder(kommun_namn, lokstod_per_10000), y = lokstod_per_10000)) +
    geom_col(fill = "#33a02c") +
    coord_flip() +
    labs(
      title = "Lokalt stod per 10 000 invanare",
      x = "Kommun",
      y = "Lokalt stod (kr) per 10 000 invanare"
    ) +
    theme_minimal(base_size = 12)

  ggsave(file.path("outputs", "figures", "lokstod_per_10000.png"), p_lokstod, width = 10, height = 6, dpi = 150)
}

bidrag_path <- file.path("data", "processed", "driftbidrag_long.csv")
if (file.exists(bidrag_path)) {
  bidrag <- readr::read_csv(bidrag_path, show_col_types = FALSE) %>%
    pivot_wider(names_from = bidragsar, values_from = belopp) %>%
    mutate(`2024` = if_else(is.na(`2024`), 0, `2024`), sort_value = `2024`) %>%
    arrange(desc(sort_value)) %>%
    pivot_longer(cols = c(`2023`, `2024`), names_to = "bidragsar", values_to = "belopp")

  p_bidrag <- ggplot(bidrag, aes(x = reorder(kund, sort_value), y = belopp, fill = bidragsar)) +
    geom_col(position = position_dodge(width = 0.8), width = 0.7) +
    coord_flip() +
    scale_fill_manual(values = c("2023" = "#1f78b4", "2024" = "#33a02c")) +
    labs(
      title = "Bidrag per forening i Simrishamn 2023-2024",
      x = NULL,
      y = "Belopp (kr)",
      fill = "Ar"
    ) +
    theme_minimal(base_size = 12)

  ggsave(file.path("outputs", "figures", "bidrag_per_forening_2023_2024.png"), p_bidrag, width = 11, height = 7, dpi = 150)
}

geo_path <- file.path("data", "processed", "foreningsadresser_simrishamn_geocoded.csv")
if (file.exists(geo_path)) {
  geo <- readr::read_csv(geo_path, show_col_types = FALSE) %>%
    filter(!is.na(x_sweref99tm), !is.na(y_sweref99tm))

  if (nrow(geo) > 0) {
    p_map <- ggplot(geo, aes(x = x_sweref99tm, y = y_sweref99tm)) +
      geom_point(color = "#e31a1c", size = 2.4, alpha = 0.85) +
      labs(
        title = "Karate och foreningspunkter i Simrishamn (SWEREF99TM)",
        x = "X",
        y = "Y"
      ) +
      theme_minimal(base_size = 12)

    ggsave(file.path("outputs", "figures", "foreningskarta_sweref99tm.png"), p_map, width = 8, height = 8, dpi = 150)
  }
}
