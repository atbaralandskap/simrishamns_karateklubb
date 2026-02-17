library(readxl)
library(dplyr)
library(stringr)

# ---- Filväg ----
fil <- "C:/atbara_landskap/simrishamns_karateklubb/data/Dojo mm 2024.xlsx"

# ---- Läs fliken SKÅNE ----
skane_raw <- read_excel(fil, sheet = "Skåne")

# ---- Städa datan ----
skane <- skane_raw %>%
  rename(
    kommun     = 1,
    forening   = 2,
    kommentar  = 3,   # ← detta är din nya kolumn 3
    lok_stod   = 4,   # ← lokalt stöd är egentligen kolumn 4
    egen_dojo  = 5,
    medlemmar  = 6,
    befolkning = 7
  ) %>%
  mutate(
    # Rensa bort alla typer av mellanslag
    lok_stod   = str_replace_all(lok_stod, "\\s+", ""),
    medlemmar  = str_replace_all(medlemmar, "\\s+", ""),
    befolkning = str_replace_all(befolkning, "\\s+", ""),
    
    # Plocka ut siffrorna som numeriska
    lok_stod   = as.numeric(str_extract(lok_stod, "\\d+")),
    medlemmar  = as.numeric(str_extract(medlemmar, "\\d+")),
    befolkning = as.numeric(str_extract(befolkning, "\\d+")),
    
    egen_dojo = if_else(str_starts(egen_dojo, "J"), "J", "N")
  )



skane

bef <- read.csv(
  "C:/atbara_landskap/simrishamns_karateklubb/data/befolkning_skane.csv",
  fileEncoding = "latin1",
  header = TRUE,   # ← viktigt
  skip = 1          # ← hoppar över raden "Folkmängd efter region..."
)

names(bef) <- c("region", "befolkning")


library(dplyr)
library(stringr)
library(tidyr)

bef_clean <- bef %>%
  mutate(
    kommunkod   = str_extract(region, "^\\d{4}"),
    kommun_namn = str_trim(str_remove(region, "^\\d{4}\\s*")),
    befolkning  = as.numeric(befolkning)
  )

skane_fixed <- skane %>%
  mutate(
    befolkning = case_when(
      forening == "Landskrona Shotokan Academy" ~ 47309,
      TRUE ~ befolkning
    )
  )

skane_joined <- skane_fixed %>%
  left_join(bef_clean, by = "befolkning")

library(dplyr)
library(ggplot2)

# 1. Summera per kommun och räkna per capita
percapita <- skane_joined %>%
  group_by(kommun_namn, befolkning) %>%          # flera klubbar per kommun → summera
  summarise(
    medlemmar = sum(medlemmar, na.rm = TRUE),
    lok_stod  = sum(lok_stod,  na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    medlemmar_per_10000 = medlemmar / befolkning * 10000,
    lokstod_per_10000   = lok_stod  / befolkning * 10000
  )

# 2. Plot: medlemmar per 10 000 invånare
ggplot(percapita, aes(x = reorder(kommun_namn, medlemmar_per_10000),
                      y = medlemmar_per_10000)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Karate-medlemmar per 10 000 invånare, Skåne",
    x = "Kommun",
    y = "Medlemmar per 10 000 invånare"
  ) +
  theme_minimal(base_size = 13)


ggplot(percapita, aes(x = reorder(kommun_namn, lokstod_per_10000),
                      y = lokstod_per_10000)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Lokalt stöd per 10 000 invånare, Skåne",
    x = "Kommun",
    y = "Lokalt stöd (kr) per 10 000 invånare"
  ) +
  theme_minimal(base_size = 13)
