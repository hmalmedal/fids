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

Statuskodene tolkes etter Avinors feltbeskrivelse. Statustidene er oppgitt i
UTC i XML-strømmen og vises konvertert til norsk lokal tid i appen.

Mellomlandinger fra `via_airport` vises i opprinnelig rekkefølge under
destinasjonen. Ukjente flyplasskoder beholdes som IATA-koder.

Designet er en selvstendig tolkning og bruker ikke Avinors logo eller andre
merkevareelementer.
