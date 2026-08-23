suppressPackageStartupMessages({
  library(shiny)
  library(xml2)
  library(dplyr)
  library(purrr)
  library(tibble)
  library(lubridate)
  library(stringr)
  library(htmltools)
})

airport_data <- read.csv(
  file.path("data", "airports.csv"),
  encoding = "UTF-8",
  stringsAsFactors = FALSE,
  check.names = FALSE
)

airport_choices <- setNames(airport_data$code, airport_data$airport)

airport_labels <- setNames(names(airport_choices), airport_choices)
reference_cache <- new.env(parent = emptyenv())

xml_value <- function(node, xpath) {
  value <- xml_text(xml_find_first(node, xpath), trim = TRUE)
  ifelse(is.na(value) | value == "", NA_character_, value)
}

read_code_map <- function(url, node_xpath = "//*", text_xpath = NULL) {
  doc <- read_xml(url)
  nodes <- xml_find_all(doc, node_xpath)

  if (is.null(text_xpath)) {
    tibble(code = xml_attr(nodes, "code"), label = xml_attr(nodes, "name"))
  } else {
    tibble(
      code = map_chr(nodes, ~ xml_value(.x, ".//code")),
      label = map_chr(nodes, ~ xml_value(.x, text_xpath))
    )
  }
}

load_reference_data <- function() {
  if (
    exists("data", envir = reference_cache, inherits = FALSE) &&
      difftime(Sys.time(), reference_cache$updated, units = "hours") < 24
  ) {
    return(reference_cache$data)
  }

  airports <- read_code_map(
    "https://asrv.avinor.no/airportNames/v1.0",
    "/*/*"
  )
  airlines <- read_code_map(
    "https://asrv.avinor.no/airlineNames/v1.0",
    "/*/*"
  )
  statuses <- read_code_map(
    "https://asrv.avinor.no/flightStatuses/v1.0",
    ".//flightStatusArr | .//flightStatusDep",
    ".//statusTextNo"
  ) |>
    filter(!is.na(code), !is.na(label)) |>
    distinct(code, .keep_all = TRUE)

  data <- list(airports = airports, airlines = airlines, statuses = statuses)
  reference_cache$data <- data
  reference_cache$updated <- Sys.time()
  data
}

flight_status_text <- function(status_code, status_time, fallback) {
  case_when(
    status_code == "A" & !is.na(status_time) ~ paste("Landet", format(status_time, "%H:%M")),
    status_code == "D" & !is.na(status_time) ~ paste("Avreist", format(status_time, "%H:%M")),
    status_code == "E" & !is.na(status_time) ~ paste("Ny tid", format(status_time, "%H:%M")),
    status_code == "N" & !is.na(status_time) ~ paste("Ny info", format(status_time, "%H:%M")),
    status_code == "C" ~ "Innstilt",
    TRUE ~ coalesce(fallback, "I rute")
  )
}

filter_recent_flights <- function(flights, now = with_tz(Sys.time(), "Europe/Oslo")) {
  flights |>
    filter(!(
      status_code %in% c("A", "D") &
        !is.na(status_time) &
        status_time < now - minutes(10)
    ))
}

normalize_via_codes <- function(value, local_code, main_code) {
  if (is.na(value) || !nzchar(str_trim(value))) return(character())

  codes <- str_split(value, ",", simplify = FALSE)[[1]] |>
    str_trim() |>
    str_to_upper()
  codes <- codes[nzchar(codes)]
  codes <- codes[!codes %in% c(local_code, main_code)]
  unique(codes)
}

format_via_details <- function(codes, airport_names) {
  if (!length(codes)) {
    return(list(desktop = "", mobile = "", title = ""))
  }

  matched_names <- airport_names$label[match(codes, airport_names$code)]
  names <- coalesce(matched_names, codes)
  count <- length(codes)
  compact <- paste0(
    str_flatten(codes[seq_len(min(2, count))], collapse = " \u00b7 "),
    if (count > 2) paste0(" +", count - 2) else ""
  )

  list(
    desktop = if (count <= 2) str_flatten(names, collapse = " \u00b7 ") else compact,
    mobile = compact,
    title = paste("Mellomlanding:", str_flatten(names, collapse = " \u2192 "))
  )
}

add_via_details <- function(flights, local_code, airport_names) {
  flights |>
    mutate(
      via_codes = map2(
        via_code,
        airport_code,
        ~ normalize_via_codes(.x, local_code, .y)
      ),
      via_details = map(via_codes, ~ format_via_details(.x, airport_names)),
      via_desktop = map_chr(via_details, "desktop"),
      via_mobile = map_chr(via_details, "mobile"),
      via_title = map_chr(via_details, "title")
    ) |>
    select(-via_details)
}

fetch_flights <- function(airport_code, reference) {
  url <- paste0(
    "https://asrv.avinor.no/XmlFeed/v1.0?TimeFrom=3&TimeTo=20&airport=",
    URLencode(airport_code)
  )
  nodes <- xml_find_all(read_xml(url), ".//flight")

  if (!length(nodes)) stop("Ingen flygninger i datastr\u00f8mmen")

  flights <- tibble(
    id = map_chr(nodes, ~ coalesce(
      xml_attr(.x, "uniqueId"),
      xml_attr(.x, "uniqueID")
    )),
    airline_code = map_chr(nodes, ~ xml_value(.x, ".//airline")),
    flight_id = map_chr(nodes, ~ xml_value(.x, ".//flight_id")),
    scheduled = map_chr(nodes, ~ xml_value(.x, ".//schedule_time")),
    direction = map_chr(nodes, ~ xml_value(.x, ".//arr_dep")),
    airport_code = map_chr(nodes, ~ xml_value(.x, ".//airport")),
    via_code = map_chr(nodes, ~ xml_value(.x, ".//via_airport")),
    gate = map_chr(nodes, ~ xml_value(.x, ".//gate")),
    belt = map_chr(nodes, ~ xml_value(.x, ".//belt_number | .//belt")),
    status_code = map_chr(nodes, ~ xml_attr(xml_find_first(.x, ".//status"), "code")),
    status_time = map_chr(nodes, ~ xml_attr(xml_find_first(.x, ".//status"), "time"))
  ) |>
    mutate(
      scheduled = ymd_hms(scheduled, tz = "Europe/Oslo", quiet = TRUE),
      status_time = ymd_hms(status_time, tz = "Europe/Oslo", quiet = TRUE)
    ) |>
    left_join(reference$airports, by = c("airport_code" = "code")) |>
    rename(place = label) |>
    left_join(reference$airlines, by = c("airline_code" = "code")) |>
    rename(airline = label) |>
    left_join(reference$statuses, by = c("status_code" = "code")) |>
    rename(status = label) |>
    mutate(
      place = coalesce(place, airport_code, "Ukjent"),
      airline = coalesce(airline, airline_code, ""),
      status = flight_status_text(status_code, status_time, status),
      gate = na_if(gate, ""),
      belt = na_if(belt, "")
    ) |>
    add_via_details(airport_code, reference$airports)

  now <- with_tz(Sys.time(), "Europe/Oslo")
  upcoming <- flights |>
    filter(is.na(scheduled) | between(scheduled, now - hours(3), now + hours(20)))
  if (nrow(upcoming)) upcoming else flights
}

demo_flights <- function() {
  now <- floor_date(with_tz(Sys.time(), "Europe/Oslo"), "5 minutes")
  flights <- tibble(
    id = paste0("demo-", 1:12),
    airline_code = rep(c("DY", "SK", "WF"), 4),
    flight_id = c("DY 421", "SK 4513", "WF 507", "DY 422", "SK 1326", "WF 506",
                  "SK 2304", "DY 430", "WF 514", "SK 4514", "DY 431", "WF 515"),
    scheduled = now + minutes(c(10, 35, 65, 95, 130, 165, 205, 250, 300, 355, 420, 485)),
    direction = rep(c("D", "A"), 6),
    airport_code = c("OSL", "BGO", "TRD", "OSL", "SVG", "BGO", "OSL", "TOS", "BGO", "TRD", "OSL", "BGO"),
    via_code = c(NA, NA, NA, NA, "OSL", NA, NA, "BOO", NA, NA, "BGO, SVG, TOS", NA),
    gate = c("3", "2", "4", "3", NA, "2", "5", "3", "2", "4", "3", "2"),
    belt = c(NA, "1", NA, "2", NA, "1", NA, "2", NA, "1", NA, "2"),
    status_code = NA_character_, status_time = as.POSIXct(NA),
    place = c("Oslo", "Bergen", "Trondheim", "Oslo", "Stavanger", "Bergen", "Oslo", "Troms\u00f8", "Bergen", "Trondheim", "Oslo", "Bergen"),
    airline = rep(c("Norwegian", "SAS", "Wider\u00f8e"), 4),
    status = c("Boarding", "Forventet 20:45", "I rute", "Ny tid 21:30", "I rute", "Landet",
               "I rute", "I rute", "Forventet 23:10", "I rute", "I rute", "I rute")
  )

  demo_airports <- tibble(
    code = c("OSL", "BGO", "SVG", "TOS", "BOO"),
    label = c("Oslo", "Bergen", "Stavanger", "Troms\u00f8", "Bod\u00f8")
  )
  add_via_details(flights, "MOL", demo_airports)
}

status_class <- function(status) {
  case_when(
    str_detect(str_to_lower(status), "boarding|gate closing|g\u00e5 til gate") ~ "status-call",
    str_detect(str_to_lower(status), "innstilt|cancel") ~ "status-alert",
    str_detect(str_to_lower(status), "landet|ankommet|departed|avreist") ~ "status-muted",
    str_detect(str_to_lower(status), "forventet|ny tid|forsink") ~ "status-warn",
    TRUE ~ "status-ok"
  )
}

flight_row <- function(row, direction) {
  detail_label <- if (direction == "D") "Gate" else "B\u00e5nd"
  detail <- if (direction == "D") row$gate else row$belt
  detail <- ifelse(is.na(detail) || detail == "", "\u2013", detail)
  via <- if (nzchar(row$via_desktop)) {
    span(
      class = "via-line",
      title = row$via_title,
      span(class = "via-prefix", "via "),
      span(class = "via-desktop", row$via_desktop),
      span(class = "via-mobile", row$via_mobile)
    )
  }

  div(
    class = "flight-row",
    div(class = "time-cell", format(row$scheduled, "%H:%M")),
    div(
      class = "place-cell",
      span(class = "place-name", row$place),
      via,
      span(class = "airline-name", row$airline)
    ),
    div(class = "flight-cell", row$flight_id),
    div(class = "detail-cell", span(class = "mobile-label", detail_label), detail),
    div(class = paste("status-cell", status_class(row$status)), row$status)
  )
}

ui <- fluidPage(
  tags$head(
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(rel = "preconnect", href = "https://fonts.gstatic.com", crossorigin = "anonymous"),
    tags$link(href = "https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700&family=JetBrains+Mono:wght@500;600&display=swap", rel = "stylesheet"),
    tags$link(rel = "stylesheet", type = "text/css", href = "styles.css"),
    tags$script(HTML("
      function tickClock() {
        const now = new Date();
        const clock = document.getElementById('live-clock');
        const date = document.getElementById('live-date');
        if (clock) clock.textContent = now.toLocaleTimeString('nb-NO', {hour:'2-digit', minute:'2-digit', second:'2-digit'});
        if (date) date.textContent = now.toLocaleDateString('nb-NO', {weekday:'long', day:'numeric', month:'long'});
      }
      document.addEventListener('DOMContentLoaded', () => { tickClock(); setInterval(tickClock, 1000); });
    "))
  ),
  div(
    class = "screen-shell",
    tags$header(
      class = "topbar",
      div(
        class = "identity",
        div(class = "mark", span(), span(), span()),
        div(
          div(class = "product-name", "FLYINFO"),
          uiOutput("airport_title", inline = TRUE)
        )
      ),
      div(
        class = "clock-wrap",
        div(id = "live-clock", class = "clock", "--:--:--"),
        div(id = "live-date", class = "date", "")
      )
    ),
    tags$main(
      class = "content",
      div(
        class = "toolbar",
        div(
          class = "direction-control",
          radioButtons(
            "direction", NULL,
            choices = c("Avganger" = "D", "Ankomster" = "A"),
            selected = "D", inline = TRUE
          )
        ),
        div(
          class = "toolbar-actions",
          selectInput("airport", NULL, choices = airport_choices, selected = "MOL"),
          actionButton("refresh", "Oppdater", class = "refresh-button", icon = icon("rotate"))
        )
      ),
      div(
        class = "board",
        div(
          class = "board-heading",
          div("Tid"), div(textOutput("place_heading", inline = TRUE)),
          div("Fly"), div(textOutput("detail_heading", inline = TRUE)), div("Status")
        ),
        uiOutput("flight_board")
      ),
      div(
        class = "board-footer",
        uiOutput("feed_state", inline = TRUE),
        div(
          class = "footer-meta",
          span(class = "footer-note", "Tidene vises i lokal tid"),
          tags$a(
            class = "data-credit",
            href = "https://www.avinor.no/",
            target = "_blank",
            rel = "noopener noreferrer",
            "Flydata fra Avinor"
          )
        )
      )
    )
  )
)

server <- function(input, output, session) {
  flights <- reactiveVal(demo_flights())
  source_state <- reactiveVal(list(live = FALSE, updated = Sys.time()))
  reference <- reactiveVal(NULL)
  auto_refresh <- reactiveTimer(180000)

  update_feed <- function() {
    tryCatch({
      refs <- reference()
      if (is.null(refs)) {
        refs <- load_reference_data()
        reference(refs)
      }
      flights(fetch_flights(input$airport, refs))
      source_state(list(live = TRUE, updated = Sys.time()))
    }, error = function(e) {
      if (!nrow(flights())) flights(demo_flights())
      source_state(list(live = FALSE, updated = Sys.time()))
    })
  }

  observeEvent(input$airport, update_feed(), ignoreInit = FALSE)
  observeEvent(input$refresh, update_feed())
  observeEvent(auto_refresh(), update_feed(), ignoreInit = TRUE)

  output$airport_title <- renderUI({
    span(class = "airport-name", airport_labels[[input$airport]])
  })
  output$place_heading <- renderText(if (input$direction == "D") "Til" else "Fra")
  output$detail_heading <- renderText(if (input$direction == "D") "Gate" else "B\u00e5nd")

  visible_flights <- reactive({
    invalidateLater(30000, session)
    flights() |>
      filter_recent_flights() |>
      filter(direction == input$direction) |>
      arrange(scheduled) |>
      slice_head(n = 10)
  })

  output$flight_board <- renderUI({
    rows <- visible_flights()
    if (!nrow(rows)) {
      return(div(class = "empty-state", "Ingen planlagte flygninger akkurat n\u00e5"))
    }
    tagList(map(seq_len(nrow(rows)), ~ flight_row(rows[.x, ], input$direction)))
  })

  output$feed_state <- renderUI({
    state <- source_state()
      div(
        class = paste("feed-status", if (state$live) "is-live" else "is-demo"),
        span(class = "signal-dot"),
        if (state$live) "Direkte flydata" else "Reservevisning",
        span(class = "updated", paste("\u00b7 oppdatert", format(state$updated, "%H:%M")))
      )
  })
}

shinyApp(ui, server)
