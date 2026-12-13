# wordcloud2 z klikalnymi słowami ----------------------------------------------
#
# wordcloud2 (pakiet R) nie przekazuje do biblioteki wordcloud2.js opcji
# `click`. Po narysowaniu chmury rysujemy ją więc jeszcze raz, przez
# htmlwidgets::onRender(), z tymi samymi ustawieniami i z obsługą kliknięcia.
# Ponowne wywołanie WordCloud() zatrzymuje wcześniejsze rysowanie.

library(dplyr)
library(purrr)

js_klikalne_slowa <- "
function(el, x, dane) {
  var canvas = el.querySelector('canvas');

  WordCloud(canvas, {
    list: x.word.map(function(slowo, i) { return [slowo, x.freq[i]]; }),
    fontFamily: x.fontFamily,
    fontWeight: x.fontWeight,
    // wordcloud2.js zużywa tablicę kolorów (shift), więc bierzemy świeżą kopię
    color: Array.isArray(dane.kolor) ? dane.kolor.slice() : dane.kolor,
    minSize: x.minSize,
    weightFactor: x.weightFactor,
    backgroundColor: x.backgroundColor,
    gridSize: x.gridSize,
    minRotation: x.minRotation,
    maxRotation: x.maxRotation,
    shuffle: x.shuffle,
    shape: x.shape,
    rotateRatio: x.rotateRatio,
    ellipticity: x.ellipticity,
    hover: function(item, dimension, evt) {
      canvas.style.cursor = item ? 'pointer' : 'default';
      cv_handleHover(item, dimension, evt); // domyślny dymek wordcloud2
    },
    click: function(item) {
      var link = dane.linki[item[0]];
      if (link) window.open(link, '_blank', 'noopener');
    }
  });
}
"

# dane:  ramka z kolumnami `slowo` i `link`
# waga:  kolumna decydująca o wielkości słowa, np. liczba_odslon
# color: jak w wordcloud2::wordcloud2() (nazwa schematu albo wektor kolorów)
# ...:   pozostałe argumenty wordcloud2::wordcloud2()
wordcloud2_z_linkami <- function(dane, waga, color = "random-dark", ...) {
  linki <- set_names(as.list(dane$link), dane$slowo)

  chmura <- dane |>
    select(slowo, {{ waga }}) |>
    wordcloud2::wordcloud2(color = color, ...)

  # wordcloud2 dokleja własny hook z błędem (niezdefiniowana zmienna `iii`);
  # rzucony wyjątek zatrzymałby kolejne hooki, w tym nasz z obsługą kliknięć
  chmura$jsHooks$render <- NULL

  chmura |>
    htmlwidgets::onRender(
      js_klikalne_slowa,
      data = list(linki = linki, kolor = color)
    )
}
