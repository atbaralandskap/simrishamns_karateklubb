install.packages("tidygeocoder")


library(dplyr)
library(readr)
library(tidygeocoder)
library(sf)


df <- read_csv("data/foreningsadresser_simrishamn_full.csv")

df_geo <- df %>%
  mutate(
    sokstrang = paste(Förening, "Simrishamns kommun, Sweden")
  ) %>%
  geocode(
    address      = sokstrang,
    method       = "arcgis",       # brukar funka bra för Sverige
    lat          = lat,
    long         = lon,
    full_results = TRUE            # ger fler fält, inkl. adress
  )

df_geo <- df_geo %>%
  mutate(
    Adress = ifelse(!is.na(`attributes.Match_addr`),
                    `attributes.Match_addr`,
                    Adress),
    Status = ifelse(is.na(lat),
                    "geokodning misslyckades",
                    "geokodad")
  )

df_clean <- df_geo %>%
  select(
    Förening,
    Adress,
    geoadress = `attributes.Match_addr`,
    lat,
    lon,
    score,
    City  = `attributes.City`,
    Postal = `attributes.Postal`
  )


df_sf <- df_clean %>%
  filter(!is.na(lat), !is.na(lon)) %>%        # bara de som hittats
  st_as_sf(coords = c("lon", "lat"), crs = 4326) %>%
  st_transform(3006)

coords <- st_coordinates(df_sf)

df_sf <- df_sf %>%
  mutate(
    x_sweref99tm = coords[, 1],
    y_sweref99tm = coords[, 2]
  )



mapview::mapview(df_sf, zcol = "Förening")

df_out <- df_sf %>%
  st_drop_geometry()

con <- file("foreningsadresser_simrishamn_utf8BOM.csv", open = "wb")

# Skriv BOM med tre bytes
writeBin(charToRaw("\xEF\xBB\xBF"), con)

# Skriv tabellen i UTF-8
write.table(
  df_out,
  con,
  sep = ",",
  row.names = FALSE,
  col.names = TRUE,
  fileEncoding = "UTF-8",
  qmethod = "double"
)

close(con)

