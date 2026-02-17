library(dplyr)
library(tidyr)
library(ggiraph)
library(ggplot2)

# -----------------------------------------------------------
# 1. Slå ihop 2023 + 2024, behåll endast relevanta kolumner
# -----------------------------------------------------------
df <- bind_rows(df_2023, df_2024) %>%
  select(Kund,
         Belopp = `Belopp (totala bidragsbeloppet)`,
         Bidragsår)

# -----------------------------------------------------------
# 2. Summera dubbletter (t.ex. Hammenhögs IF 2023)
# -----------------------------------------------------------
df_clean <- df %>%
  group_by(Kund, Bidragsår) %>%
  summarize(Belopp = sum(Belopp), .groups = "drop")

df_plot <- df_clean %>%
  tidyr::pivot_wider(names_from = Bidragsår, values_from = Belopp) %>%
  mutate(`2024` = ifelse(is.na(`2024`), 0, `2024`)) %>%
  mutate(sort_value = `2024`) %>%   # <-- NY kolumn
  arrange(desc(sort_value)) %>%
  tidyr::pivot_longer(
    cols = c(`2023`, `2024`),
    names_to = "Bidragsår",
    values_to = "Belopp"
  )

ggplot(df_plot, aes(x = reorder(Kund, sort_value), 
                    y = Belopp,
                    fill = Bidragsår)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  scale_fill_manual(values = c("2023" = "#1f78b4", "2024" = "#33a02c")) +
  coord_flip() +
  theme_minimal(base_size = 12) +
  labs(
    title = "Bidrag per förening i Simrishamns kommun 2023–2024",
    x = "",
    y = "Belopp (kr)"
  )

# library(dplyr)
# library(tidyr)
# library(plotly)
# 
# # 1. Slå ihop och summera dubbletter (som tidigare)
# df_clean_fixed <- df_clean %>%
#   group_by(Kund, Bidragsår) %>%
#   summarize(Belopp = sum(Belopp), .groups = "drop")
# 
# # 2. Bredda tabelen (2023 & 2024 som egna kolumner)
# df_wide <- df_clean_fixed %>%
#   pivot_wider(names_from = Bidragsår, values_from = Belopp)
# 
# # 3. Skapa value_2023 och value_2024 som plotly-tåliga namn
# df_wide <- df_wide %>%
#   mutate(
#     value_2023 = `2023`,
#     value_2024 = `2024`,
#     diff = value_2024 - value_2023,
#     status = ifelse(diff > 0, "Ökning", "Minskning"),
#     sort_value = value_2024
#   )
# 
# df_interactive <- df_wide %>%
#   mutate(
#     year_2023 = `2023`,
#     year_2024 = `2024`
#   ) %>%
#   pivot_longer(
#     cols = c(year_2023, year_2024),
#     names_to = "Bidragsår",
#     values_to = "Belopp"
#   ) %>%
#   mutate(
#     Bidragsår = ifelse(Bidragsår == "year_2023", "2023", "2024")
#   )
# 
# 
# plot_ly(
#   df_interactive,
#   x = ~Belopp,
#   y = ~reorder(Kund, sort_value),
#   type = "bar",
#   color = ~Bidragsår,
#   colors = c("2023" = "#1f78b4", "2024" = "#33a02c"),
#   text = ~paste0(
#     "<span style='font-size:18px;'><b>", Kund, "</b></span><br>",
#     "<span style='font-size:14px;'>",
#     "2023: ", year_2023, " kr<br>",
#     "2024: ", year_2024, " kr<br>",
#     "Skillnad: ", diff, " kr (", status, ")",
#     "</span>"
#   ),
#   hoverinfo = "text",
#   orientation = "h"
# ) %>%
#   layout(
#     barmode = "group",
#     bargap = 0.2,
#     title = "Interaktiv jämförelse av föreningsbidrag 2023–2024",
#     xaxis = list(title = "Belopp (kr)"),
#     yaxis = list(title = ""),
#     hoverlabel = list(
#       font = list(size = 16)  # större hovvertext
#     )
#   )
