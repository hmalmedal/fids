# Flyinfo

En Shiny-app inspirert av norske flyinformasjonsskjermer. Appen viser avganger og
ankomster fra Avinors offentlige XML-strøm, oppdaterer automatisk hvert tredje minutt og
bruker et innebygd eksempelsett dersom datastrømmen ikke er tilgjengelig.

## Start appen

```r
shiny::runApp()
```

Appen krever pakkene `shiny`, `xml2`, `dplyr`, `purrr`, `tibble`, `lubridate`,
`stringr` og `htmltools`.

Flyplassene som vises i nedtrekkslisten vedlikeholdes i `data/airports.csv`.

Designet er en selvstendig tolkning og bruker ikke Avinors logo eller andre
merkevareelementer.
