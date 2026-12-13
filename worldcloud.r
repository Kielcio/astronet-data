library(tidyverse)
source("wordcloud2_linki.r")

paleta <- colorRampPalette(c("#e2664b", "white"))

odslony <- read_csv("odslony.csv")
odslony <- odslony |>
  mutate(
    liczba_odslon = as.integer(liczba_odslon),
    litera = str_sub(slowo, 1, 1),
    sqrt_lo = sqrt(liczba_odslon),
    odw_lo = max(odslony$liczba_odslon) - liczba_odslon
  ) |>
  arrange()

# Wszystkie
chmura_wszystkie <- odslony |>
  wordcloud2_z_linkami(
    odw_lo,
    size = 0.5,
    color = rep_len(paleta(5), nrow(odslony)),
    backgroundColor = "#333333"
  )

chmura_wszystkie

# Top 100
# chmura_top100 <- odslony |>
#   slice_max(liczba_odslon, n = 100) |>
#   wordcloud2_z_linkami(
#     sqrt_lo,
#     size = 0.5,
#     color = rep_len(paleta(5), nrow(odslony)),
#     backgroundColor = "#333333"
#   )

# chmura_top100

# Linki otwierają się w nowej karcie; podgląd w edytorze może je blokować,
# więc najpewniej sprawdzić chmurę w przeglądarce
htmlwidgets::saveWidget(
  chmura_wszystkie,
  "wordcloud.html",
  selfcontained = FALSE
)
