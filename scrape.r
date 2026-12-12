# Scrapowanie astrosłownika: słówka, linki i liczba odsłon --------------------

library(rvest)
library(dplyr)
library(purrr)
library(stringr)
library(readr)
library(tibble)

url_slownika <- "https://astronet.pl/slownik/"
# link z licznikiem, np. <a href="..." title="1371 odsłon">; XPath skopiowany
# z przeglądarki (div[1]) nie pasuje do surowego HTML (tam jest div[2])
selektor_odslon <- "main article p a[title$='odsłon']"
pauza_s <- 0.5 # odstęp między zapytaniami, żeby nie obciążać serwera

# 1. Lista słówek i linków do podstron ----------------------------------------

linki <- read_html(url_slownika) |>
  html_elements("ul.slowniklista li a")

slowka <- tibble(
  slowo = html_text2(linki),
  link = html_attr(linki, "href")
) |>
  distinct(link, .keep_all = TRUE)

# 2. Liczba odsłon z podstrony słówka -----------------------------------------

pobierz_odslony <- function(link) {
  Sys.sleep(pauza_s)

  read_html(link) |>
    html_element(selektor_odslon) |>
    html_attr("title") |> # np. "1371 odsłon"
    str_extract("\\d+") |>
    as.integer()
}

# błąd pobierania jednej strony nie przerywa całego scrapowania
pobierz_odslony_bezpiecznie <- possibly(
  pobierz_odslony,
  otherwise = NA_integer_,
  quiet = FALSE
)

# 3. Tabela wynikowa -----------------------------------------------------------

odslony <- slowka |>
  mutate(
    liczba_odslon = map_int(link, pobierz_odslony_bezpiecznie, .progress = TRUE)
  ) |>
  select(slowo, liczba_odslon, link) |>
  arrange(desc(liczba_odslon))

write_csv(odslony, "odslony.csv")

odslony
