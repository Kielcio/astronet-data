library(tidyverse)

paleta <- colorRampPalette(c("#e2664b", "white"))

odslony <- read_csv("odslony.csv") |>
  mutate(
    liczba_odslon = as.integer(liczba_odslon),
    litera = str_sub(slowo, 1, 1),
    sqrt_lo = sqrt(liczba_odslon)
  )

# Wszystkie
odslony |>
  select(-c(liczba_odslon, litera)) |>
  wordcloud2::wordcloud2(
    0.5,
    color = rep_len(paleta(5), nrow(odslony)),
    backgroundColor = "#333333"
  )

odslony |>
  top_n(100) |>
  select(-c(liczba_odslon, litera)) |>
  wordcloud2::wordcloud2(
    0.5,
    color = rep_len(paleta(5), nrow(odslony)),
    backgroundColor = "#333333"
  )
