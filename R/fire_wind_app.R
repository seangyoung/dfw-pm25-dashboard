fire_context_controls <- function(id, stations) {
  ns <- shiny::NS(id)
  ids <- stations$aqs_site_id
  default <- if ("48_113_0069" %in% ids) "48_113_0069" else ids[1]
  shiny::tagList(
    shiny::selectInput(ns("site"), "PM2.5 monitor", selected = default,
      choices = stats::setNames(ids, paste(stations$site_name, stations$data_source, sep = " · "))),
    shiny::dateRangeInput(ns("dates"), "Central dates (up to 14 days)",
      start = "2024-02-26", end = "2024-03-03",
      min = "2023-01-01", max = "2024-12-30", format = "yyyy-mm-dd"),
    shiny::selectInput(ns("radius"), "Distance from monitor",
      choices = c("50 km" = 50, "100 km" = 100, "150 km" = 150, "200 km" = 200),
      selected = 150),
    shiny::selectInput(ns("angle"), "Upwind sector",
      choices = c("±30°" = 30, "±45°" = 45, "±60°" = 60), selected = 45)
  )
}

fire_context_panel <- function(id) {
  ns <- shiny::NS(id)
  bslib::nav_panel(
    "Fire & wind", value = "fire_wind",
    shiny::uiOutput(ns("summary")),
    bslib::card(
      fill = FALSE, bslib::card_header("Fire detection groups and monitoring locations"),
      leaflet::leafletOutput(ns("map"), height = 450)
    ),
    bslib::card(
      fill = FALSE, bslib::card_header("PM2.5, detections, and observed surface wind"),
      plotly::plotlyOutput(ns("timeline"), height = 540)
    ),
    shiny::p(
      class = "method-note",
      paste(
        "The 2023–2024 pilot uses nominal- and high-confidence NASA FIRMS VIIRS S-NPP detections",
        "within 300 km of DFW Airport. Repeat detections within 1 km and 90 minutes",
        "of the first detection are grouped. A fire can appear in more than one group.",
        "At each group’s first detection time, the most recent routine airport wind report",
        "within 90 minutes is compared with the bearing from the monitor to the group.",
        "Speeds below 1 m/s and calm, variable, or missing directions leave the group unclassified.",
        "This is a surface-wind screening tool. Smoke transport and source attribution",
        "would require additional evidence. Satellite overpass timing and clouds affect detection."
      )
    )
  )
}

fire_context_server <- function(id, active, stations, load_bundle, load_context) {
  shiny::moduleServer(id, function(input, output, session) {
    selection <- shiny::reactive({
      shiny::req(active(), input$site, input$dates, input$radius, input$angle)
      context <- load_context()
      dates <- as.Date(input$dates)
      shiny::validate(
        shiny::need(length(dates) == 2L && !anyNA(dates) &&
          dates[1] >= context$coverage[1] && dates[2] <= context$coverage[2] &&
          diff(dates) >= 0 && diff(dates) < 14, "Select 1–14 dates within 2023–2024.")
      )
      station <- stations[match(input$site, stations$aqs_site_id), , drop = FALSE]
      airport <- fire_context_airport()
      site_offset <- fire_context_geometry(
        station$longitude, station$latitude, airport$lon, airport$lat
      )$distance_km
      requested_radius <- as.numeric(input$radius)
      radius <- min(requested_radius, context$provenance$extent_radius_km - site_offset)
      shiny::validate(shiny::need(is.finite(radius) && radius > 0,
        "This monitor is outside the fire archive footprint."))
      bounds <- fire_context_utc(as.numeric(as.POSIXct(
        as.character(c(dates[1], dates[2] + 1)), tz = "America/Chicago"
      )))
      in_window <- function(x) !is.na(x) & x >= bounds[1] & x < bounds[2]
      fires <- fire_context_screen(
        context$groups[in_window(context$groups$timestamp), , drop = FALSE],
        station, context$wind, radius, as.numeric(input$angle)
      )
      hourly <- load_bundle(input$site)$hourly
      if (!"datetime_utc" %in% names(hourly)) {
        hourly$datetime_utc <- hourly$datetime_lstd + 6 * 3600
      }
      timestamps <- seq(bounds[1], bounds[2] - 3600, by = "hour")
      pm25 <- hourly$composite_pm25_ug_m3[match(
        as.numeric(timestamps), as.numeric(hourly$datetime_utc)
      )]
      list(station = station, fires = fires, bounds = bounds, radius = radius,
           requested_radius = requested_radius, timestamps = timestamps, pm25 = pm25,
           wind = context$wind[in_window(context$wind$timestamp), , drop = FALSE])
    })
    colors <- c("Upwind" = "#B45309", "Other bearing" = "#3B6390",
      "Wind unavailable or calm/variable" = "#64676C")
    format_time <- function(x, zone) {
      format(x, "%b %d %H:%M %Z", tz = zone)
    }
    times_hover <- function(x) {
      paste0(format_time(x, "America/Chicago"), "<br>", format_time(x, "UTC"))
    }

    output$summary <- shiny::renderUI({
      x <- selection()
      shiny::tagList(
        shiny::p(sprintf(
          "%s detection groups · %s upwind · %s without usable directional wind · %s/%s PM2.5 hours",
          nrow(x$fires), sum(x$fires$screen == "Upwind"),
          sum(x$fires$screen == "Wind unavailable or calm/variable"),
          sum(is.finite(x$pm25)), length(x$timestamps)
        )),
        if (x$radius < x$requested_radius) shiny::p(sprintf(
          "Radius limited to %.1f km to stay inside the prepared fire archive.", x$radius
        ))
      )
    })
    output$map <- leaflet::renderLeaflet({
      x <- selection()
      airport <- fire_context_airport()
      station <- x$station
      fires <- x$fires
      map <- leaflet::leaflet() |>
        leaflet::addProviderTiles(leaflet::providers$OpenStreetMap) |>
        leaflet::addCircles(lng = station$longitude, lat = station$latitude,
          radius = x$radius * 1000, color = "#526576", weight = 1,
          dashArray = "5 4", fill = FALSE)
      if (nrow(fires)) {
        labels <- sprintf(
          "%s<br>%s<br>%.1f km · %d detections · %s<br>Peak FRP %s MW<br>Airport wind from %s° at %s m/s",
          fires$screen, times_hover(fires$timestamp), fires$distance_km,
          fires$detections, fires$satellites, format(round(fires$max_frp_mw, 1), trim = TRUE),
          ifelse(is.na(fires$wind_from_deg), "—", fires$wind_from_deg),
          ifelse(is.na(fires$wind_speed_ms), "—", fires$wind_speed_ms)
        )
        map <- leaflet::addCircleMarkers(
          map, lng = fires$longitude, lat = fires$latitude, stroke = FALSE,
          fillColor = unname(colors[fires$screen]), fillOpacity = 0.85,
          radius = pmin(9, 3 + sqrt(fires$detections)),
          popup = labels
        )
      }
      lat_span <- x$radius / 111
      lon_span <- lat_span / cos(station$latitude * pi / 180)
      map |>
        leaflet::addCircleMarkers(lng = airport$lon, lat = airport$lat,
          radius = 7, color = "#4338CA", fillOpacity = 0.85, label = airport$name) |>
        leaflet::addCircleMarkers(lng = station$longitude, lat = station$latitude,
          radius = 8, color = "#087766", fillOpacity = 0.95, label = station$site_name) |>
        leaflet::addLegend(position = "bottomright",
          colors = c("#087766", "#4338CA", unname(colors)),
          labels = c("PM2.5 monitor", "Airport wind station", names(colors)), opacity = 1) |>
        leaflet::fitBounds(station$longitude - lon_span, station$latitude - lat_span,
          station$longitude + lon_span, station$latitude + lat_span)
    })
    output$timeline <- plotly::renderPlotly({
      x <- selection()
      # Plotly uses epoch milliseconds on date axes. Explicit UTC instants
      # keep the traces aligned even when the browser runs in another zone.
      axis_time <- function(t) as.numeric(t) * 1000
      pm <- plotly::plot_ly(
        x = axis_time(x$timestamps), y = x$pm25, type = "scatter", mode = "lines",
        line = list(color = "#087766"), connectgaps = FALSE,
        text = times_hover(x$timestamps), hovertemplate = "%{text}<br>%{y:.1f} µg/m³<extra></extra>",
        showlegend = FALSE
      ) |> plotly::layout(xaxis = list(type = "date"),
        yaxis = list(title = "PM2.5 (µg/m³)", rangemode = "tozero"))
      detection_hours <- floor(as.numeric(x$fires$timestamp) / 3600) * 3600
      groups <- plotly::plot_ly()
      for (category in names(colors)) {
        counts <- tabulate(
          match(detection_hours[x$fires$screen == category], as.numeric(x$timestamps)),
          nbins = length(x$timestamps)
        )
        present <- counts > 0
        groups <- plotly::add_trace(groups,
          x = axis_time(x$timestamps[present]), y = counts[present],
          type = "bar", name = category, marker = list(color = unname(colors[category])),
          text = times_hover(x$timestamps[present]),
          hovertemplate = "%{text}<br>%{y} groups<extra>%{fullData.name}</extra>",
          showlegend = FALSE
        )
      }
      groups <- plotly::layout(groups, xaxis = list(type = "date"),
        yaxis = list(title = "Fire groups", rangemode = "tozero"))
      wind_present <- is.finite(x$wind$from_deg) & is.finite(x$wind$speed_ms)
      reports <- x$wind[wind_present, , drop = FALSE]
      wind <- plotly::plot_ly(
        x = axis_time(reports$timestamp), y = reports$from_deg, type = "scatter",
        mode = "markers", marker = list(color = "#4338CA", size = 4),
        text = sprintf("%s<br>%.1f m/s", times_hover(reports$timestamp), reports$speed_ms),
        hovertemplate = "%{text}<br>Wind from %{y}°<extra></extra>", showlegend = FALSE
      ) |> plotly::layout(xaxis = list(type = "date"),
        yaxis = list(title = "Wind from", range = c(0, 360),
          tickvals = c(0, 90, 180, 270, 360), ticktext = c("N", "E", "S", "W", "N")))
      plotly::subplot(pm, groups, wind, nrows = 3, shareX = TRUE, titleY = TRUE,
        margin = 0.04, heights = c(0.43, 0.24, 0.33)) |>
        plotly::layout(barmode = "stack",
          xaxis = list(title = "UTC (hover for Central time)", type = "date",
            range = axis_time(x$bounds)))
    })
  })
}
