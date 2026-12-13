# Chmura słów na stronę astronet.pl ---------------------------------------------
#
# Tworzy samodzielny fragment HTML (styl + kontener + skrypt z biblioteką
# i danymi) do wklejenia w widżet „HTML” Elementora w miejsce obecnej chmury
# #astro-cloud. Nie wymaga wgrywania innych plików ani pandoc.
#
# Wynik:
#   wynik/astro-cloud.html  fragment dla techników strony
#   wynik/podglad.html      ten sam fragment w pełnej stronie, do podglądu

library(tidyverse)

# Ustawienia --------------------------------------------------------------------

n_slow <- 80 # ile najpopularniejszych słówek pokazać
paleta <- colorRampPalette(c("#e2664b", "white"))

ustawienia <- list(
  min_font = 11, # px, najmniejsze słowo
  max_font_wysokosci = 0.2, # największe słowo: ułamek wysokości chmury...
  max_font_szerokosci = 0.1, # ...albo szerokości, co mniejsze
  font_weight = 700,
  odstep = 4, # px, siatka rozmieszczania słów (mniej = ciaśniej)
  min_obrot = -pi / 6,
  max_obrot = pi / 6,
  udzial_obroconych = 0.3,
  tlo = "rgba(0, 0, 0, 0)" # przezroczyste, widać tło strony
)
wysokosc_px <- 300
kolor_podswietlenia <- "rgba(255, 255, 255, 0.15)"

plik_szablonu <- "szablon/astro-cloud.html"
katalog_wyniku <- "wynik"

# Dane --------------------------------------------------------------------------

slowa <- read_csv("odslony.csv", show_col_types = FALSE) |>
  slice_max(liczba_odslon, n = n_slow, with_ties = FALSE) |>
  mutate(
    sqrt_lo = sqrt(liczba_odslon),
    # 0 = najmniej, 1 = najwięcej odsłon; skala pierwiastkowa jak w worldcloud.r
    waga = (sqrt_lo - min(sqrt_lo)) / (max(sqrt_lo) - min(sqrt_lo)),
    kolor = rep_len(paleta(5), n())
  )

# Składanie fragmentu ------------------------------------------------------------

# JSON wstawiany do <script>: "</" rozbiłoby znacznik, więc je maskujemy
do_skryptu <- function(x) {
  jsonlite::toJSON(x, auto_unbox = TRUE, digits = NA) |>
    str_replace_all(fixed("</"), "<\\/")
}

konfiguracja <- c(
  ustawienia,
  list(slowa = select(slowa, slowo, link, waga, kolor, odslony = liczba_odslon))
)

lista_linkow <- str_glue(
  '    <li><a href="{htmltools::htmlEscape(slowa$link, attribute = TRUE)}">',
  '{htmltools::htmlEscape(slowa$slowo)}</a></li>'
) |>
  str_flatten("\n")

wordcloud_js <- system.file(
  "htmlwidgets/lib/wordcloud2-0.0.1/wordcloud2-all.js",
  package = "wordcloud2",
  mustWork = TRUE
) |>
  read_file()

# str_replace() z fixed() wstawia zamiennik dosłownie
wstaw <- function(tekst, znacznik, wartosc) {
  str_replace(tekst, fixed(str_c("{{", znacznik, "}}")), wartosc)
}

fragment <- read_file(plik_szablonu) |>
  wstaw("DATA", format(Sys.Date())) |>
  wstaw("WYSOKOSC", as.character(wysokosc_px)) |>
  wstaw("KOLOR_PODSWIETLENIA", kolor_podswietlenia) |>
  wstaw("LISTA", lista_linkow) |>
  wstaw("WORDCLOUD_JS", wordcloud_js) |>
  wstaw("KONFIGURACJA", do_skryptu(konfiguracja))

stopifnot(!str_detect(fragment, fixed("{{"))) # wszystkie znaczniki podmienione

# Zapis -------------------------------------------------------------------------

dir.create(katalog_wyniku, showWarnings = FALSE)
write_file(fragment, file.path(katalog_wyniku, "astro-cloud.html"))

# podgląd: ciemne tło i kolumna o szerokości zbliżonej do tej na stronie
podglad <- str_c(
  '<!DOCTYPE html>\n<html lang="pl">\n<head>\n<meta charset="utf-8">\n',
  "<title>Podgląd chmury astrosłownika</title>\n",
  "<style>body { background: #1b1b1b; font-family: sans-serif; }",
  " .kolumna { max-width: 520px; margin: 0 auto; }</style>\n",
  '</head>\n<body>\n<div class="kolumna">\n',
  fragment,
  "\n</div>\n</body>\n</html>\n"
)
write_file(podglad, file.path(katalog_wyniku, "podglad.html"))
