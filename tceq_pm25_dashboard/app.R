.find_tceq_project_root <- function(source_file = NULL, working_dir = getwd()) {
  source_file <- as.character(source_file)
  source_file <- source_file[
    !is.na(source_file) & nzchar(source_file)
  ]
  source_dirs <- vapply(source_file, function(path) {
    dirname(normalizePath(path, winslash = "/", mustWork = FALSE))
  }, character(1))
  starts <- unique(c(
    source_dirs,
    normalizePath(working_dir, winslash = "/", mustWork = TRUE)
  ))

  for (start in starts) {
    here <- start
    repeat {
      if (file.exists(file.path(here, "R", "utils.R")) &&
          file.exists(file.path(here, "config", "config.yml"))) {
        return(here)
      }

      # Also support opening the historical parent folder as the RStudio project.
      nested <- file.path(here, "TX_FireHealth")
      if (file.exists(file.path(nested, "R", "utils.R")) &&
          file.exists(file.path(nested, "config", "config.yml"))) {
        return(nested)
      }

      parent <- dirname(here)
      if (identical(parent, here)) break
      here <- parent
    }
  }

  stop(
    "Could not locate the TX_FireHealth project root. Open the project in ",
    "RStudio or set the working directory to TX_FireHealth before running ",
    "the dashboard."
  )
}

source_file <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
root <- .find_tceq_project_root(source_file, getwd())
app_dir <- file.path(root, "tceq_pm25_dashboard")
source(file.path(root, "R", "utils.R"))
source(file.path(root, "R", "tceq_pm25_dashboard.R"))
source(file.path(root, "R", "dallas_aqmesh.R"))
source(file.path(root, "R", "pm25_regional.R"))
source(file.path(root, "R", "tceq_pm25_dashboard_app.R"))
source(file.path(root, "R", "fire_wind.R"))
source(file.path(root, "R", "fire_wind_app.R"))
portal_export_path <- Sys.getenv("AQMESH_PORTAL_XLSX")
portal_bundle <- NULL
if (nzchar(portal_export_path)) {
  source(file.path(root, "R", "aqmesh_portal.R"))
  portal_bundle <- aqmesh_portal_bundle(portal_export_path)
  portal_coordinates <- Sys.getenv("AQMESH_PORTAL_COORDINATES")
  if (nzchar(portal_coordinates)) {
    coordinates <- suppressWarnings(as.numeric(strsplit(portal_coordinates, ",", fixed = TRUE)[[1]]))
    if (length(coordinates) != 2L || any(!is.finite(coordinates)) ||
        abs(coordinates[1]) > 90 || abs(coordinates[2]) > 180) {
      stop("AQMESH_PORTAL_COORDINATES must be latitude,longitude in decimal degrees.")
    }
    portal_bundle$metadata$latitude <- coordinates[1]
    portal_bundle$metadata$longitude <- coordinates[2]
  }
} else {
  for (candidate in file.path(unique(c(app_dir, root)), "aqmesh_portal_snapshot.rds")) {
    if (file.exists(candidate)) {
      portal_bundle <- readRDS(candidate)
      break
    }
  }
}
require_packages(c(
  "bslib", "dplyr", "DT", "ggplot2", "htmltools", "jsonlite", "leaflet",
  "plotly", "purrr", "readr", "scales", "shiny", "tibble", "tidyr",
  "viridisLite", "yaml"
))
sass_cache_path <- file.path(tempdir(), "tx_firehealth_sass_cache")
dir.create(sass_cache_path, recursive = TRUE, showWarnings = FALSE)
options(sass.cache = sass_cache_path)

cfg <- read_config()
combined_cache_dir <- pm25_dashboard_cache_dir(cfg)
tceq_cache_dir <- tceq_dashboard_cache_dir(cfg)
bundled_cache_dir <- file.path(app_dir, "deploy_cache")
cache_is_complete <- function(path) {
  all(file.exists(file.path(
    path, c("station_index.rds", "event_index.rds", "cache_manifest.json")
  )))
}
cache_dir <- if (cache_is_complete(combined_cache_dir)) {
  combined_cache_dir
} else if (cache_is_complete(tceq_cache_dir)) {
  tceq_cache_dir
} else if (cache_is_complete(bundled_cache_dir)) {
  bundled_cache_dir
} else {
  combined_cache_dir
}
if (!cache_is_complete(cache_dir)) {
  stop(
    "The DFW PM2.5 dashboard cache is missing. Run from the project root:\n",
    "Rscript --vanilla scripts/08i_update_dfw_pm25_dashboard.R\n",
    "or restore the versioned tceq_pm25_dashboard/deploy_cache directory."
  )
}

station_index <- readRDS(file.path(cache_dir, "station_index.rds"))
if (!"data_source" %in% names(station_index)) {
  station_index$data_source <- "TCEQ"
  station_index$network_label <- "Texas Commission on Environmental Quality"
  station_index$source_station_id <- station_index$aqs_site_id
  station_index$time_label <- "LST"
}
event_index <- readRDS(file.path(cache_dir, "event_index.rds"))
cache_manifest <- jsonlite::read_json(
  file.path(cache_dir, "cache_manifest.json"), simplifyVector = TRUE
)
raw_manifest_path <- file.path(
  tceq_dashboard_raw_dir(root), "download_manifest.csv"
)
cache_stale <- if (!is.null(cache_manifest$data_sources) &&
                   "Dallas AQMesh" %in% cache_manifest$data_sources) {
  pm25_combined_cache_is_stale(cache_manifest, root, cfg)
} else {
  tceq_cache_is_stale(cache_manifest, raw_manifest_path)
}

max_cached_sites <- suppressWarnings(as.integer(Sys.getenv(
  "TCEQ_DASHBOARD_CACHE_SITES", unset = "3"
)))
if (length(max_cached_sites) != 1L || is.na(max_cached_sites) ||
    max_cached_sites < 1L) {
  max_cached_sites <- 3L
}
load_bundle <- tceq_dashboard_bundle_loader(cache_dir, max_cached_sites)

fire_context_paths <- file.path(c(app_dir, root), "fire_context.rds")
fire_context_path <- fire_context_paths[file.exists(fire_context_paths)][1]
fire_context_available <- !is.na(fire_context_path)
fire_stations <- tceq_dashboard_pm25_sites(station_index)
fire_stations <- fire_stations[
  fire_stations$first_date <= as.Date("2024-12-30") &
    fire_stations$last_date >= as.Date("2023-01-01"), , drop = FALSE
]
fire_context_available <- fire_context_available && nrow(fire_stations) > 0L
load_fire_context <- local({
  context <- NULL
  function() {
    if (is.null(context)) context <<- readRDS(fire_context_path)
    context
  }
})

regional_cache_files <- c(
  daily = "regional_daily.rds", reach = "regional_reach.rds",
  links = "regional_event_links.rds", hourly_index = "regional_hourly_index.rds",
  measurement_daily = "regional_measurement_daily.rds",
  spatial = "spatial_support.rds", validation = "spatial_validation.rds"
)
regional_hourly_files <- if (!is.null(cache_manifest$regional_analysis$hourly_files)) {
  unlist(cache_manifest$regional_analysis$hourly_files, use.names = FALSE)
} else character()
regional_available <- all(file.exists(file.path(
  cache_dir, c(regional_cache_files, regional_hourly_files)
)))
regional_objects <- new.env(parent = emptyenv())
load_regional <- function(name) {
  if (!regional_available) return(NULL)
  path <- if (name %in% names(regional_cache_files)) {
    regional_cache_files[[name]]
  } else if (grepl("^hourly_[0-9]{4}$", name)) {
    file.path("regional_hourly", paste0("year_", sub("^hourly_", "", name), ".rds"))
  } else return(NULL)
  if (!file.exists(file.path(cache_dir, path))) return(NULL)
  if (!exists(name, envir = regional_objects, inherits = FALSE)) {
    assign(
      name, readRDS(file.path(cache_dir, path)),
      envir = regional_objects
    )
  }
  get(name, envir = regional_objects, inherits = FALSE)
}

site_station_index <- dplyr::bind_rows(station_index, portal_bundle$metadata)
site_choices <- stats::setNames(
  site_station_index$aqs_site_id,
  paste0(
    site_station_index$site_name, " · ", site_station_index$data_source,
    ifelse(site_station_index$active, "", " · historical")
  )
)
default_site <- tceq_dashboard_default_site(site_station_index)
default_bundle <- if (!is.null(portal_bundle) &&
    default_site == portal_bundle$metadata$aqs_site_id) {
  portal_bundle
} else load_bundle(default_site)
default_dates <- tceq_dashboard_default_dates(default_bundle)
anchor_events <- event_index[event_index$event_type == "multi_day", , drop = FALSE]
anchor_events$event_key <- pm25_event_key(
  anchor_events$aqs_site_id, anchor_events$event_id
)
anchor_names <- station_index$site_name[
  match(anchor_events$aqs_site_id, station_index$aqs_site_id)
]
anchor_choices <- stats::setNames(
  anchor_events$event_key,
  paste0(
    anchor_names, " · ", anchor_events$data_source, " · ",
    anchor_events$start_date, " to ", anchor_events$end_date
  )
)
default_anchor <- if (length(anchor_choices)) unname(anchor_choices[[1]]) else ""

theme <- bslib::bs_theme(
  version = 5, bootswatch = "flatly", primary = "#16697A",
  secondary = "#6B7280", success = "#287D5B", warning = "#D97706"
)

metric_box <- function(title, output_id, showcase = NULL) {
  bslib::value_box(
    title = title,
    value = shiny::textOutput(output_id, inline = TRUE),
    showcase = showcase,
    theme = "light"
  )
}

ui <- bslib::page_sidebar(
  title = shiny::div(
    class = "app-title",
    shiny::span("DFW PM2.5 Monitor Explorer"),
    shiny::tags$small(
      "TCEQ regulatory monitors and City of Dallas AQMesh community sensors"
    )
  ),
  theme = theme,
  fillable = TRUE,
  shiny::tags$head(
    shiny::tags$link(
      rel = "stylesheet", type = "text/css", href = "styles.css?v=regional-ui-4"
    ),
    shiny::tags$script(shiny::HTML(
      "Shiny.addCustomMessageHandler('tceq-set-disabled', function(message) {\n",
      "  var element = document.getElementById(message.id);\n",
      "  if (element) element.disabled = Boolean(message.disabled);\n",
      "});\n",
      "Shiny.addCustomMessageHandler('pm25-download-csv', function(message) {\n",
      "  var blob = new Blob(['\\ufeff', message.content], {type: 'text/csv;charset=utf-8'});\n",
      "  var url = URL.createObjectURL(blob);\n",
      "  var link = document.createElement('a');\n",
      "  link.style.display = 'none';\n",
      "  link.href = url;\n",
      "  link.download = message.filename;\n",
      "  document.body.appendChild(link);\n",
      "  link.click();\n",
      "  setTimeout(function() {\n",
      "    link.remove();\n",
      "    URL.revokeObjectURL(url);\n",
      "  }, 1000);\n",
      "});\n",
      "document.addEventListener('click', function(event) {\n",
      "  var link = event.target.closest('a.pm25-client-download');\n",
      "  if (!link) return;\n",
      "  event.preventDefault();\n",
      "  event.stopImmediatePropagation();\n",
      "  Shiny.setInputValue(link.id + '_request', Date.now(), {priority: 'event'});\n",
      "}, true);\n",
      "(function() {\n",
      "  var overlays = {}, legends = {}, mapSyncs = {}, mapSyncRequests = {};\n",
      "  var palettes = {\n",
      "    concentration: ['#440154','#414487','#2A788E','#22A884','#7AD151','#FDE725'],\n",
      "    disagreement: ['#FFF7EC','#FDD49E','#FC8D59','#D7301F','#7F0000']\n",
      "  };\n",
      "  function hexToRgb(hex) { return [parseInt(hex.slice(1,3),16), parseInt(hex.slice(3,5),16), parseInt(hex.slice(5,7),16)]; }\n",
      "  function color(value, lower, upper, paletteName) {\n",
      "    var palette = palettes[paletteName] || palettes.concentration;\n",
      "    lower = Number.isFinite(lower) ? lower : 0;\n",
      "    var span = Math.max(1e-9, upper - lower);\n",
      "    var t = Math.max(0, Math.min(1, (value - lower) / span));\n",
      "    var p = t * (palette.length - 1), i = Math.min(palette.length - 2, Math.floor(p)), f = p - i;\n",
      "    var a = hexToRgb(palette[i]), b = hexToRgb(palette[i + 1]);\n",
      "    return [Math.round(a[0]+f*(b[0]-a[0])), Math.round(a[1]+f*(b[1]-a[1])), Math.round(a[2]+f*(b[2]-a[2])), 190];\n",
      "  }\n",
      "  function surfaceColor(value, message) {\n",
      "    if (message.categorical === 'contribution') {\n",
      "      if (value === 1) return [15,118,110,205];\n",
      "      if (value === 2) return [124,58,237,205];\n",
      "      if (value === 3) return [217,119,6,215];\n",
      "      return [0,0,0,0];\n",
      "    }\n",
      "    return color(value, message.lower, message.upper, message.palette);\n",
      "  }\n",
      "  function legendRow(container, colorValue, label, markerClass) {\n",
      "    var row = L.DomUtil.create('div', 'pm25-legend-row', container);\n",
      "    var swatch = L.DomUtil.create('span', markerClass || 'pm25-legend-swatch', row);\n",
      "    if (colorValue) swatch.style.background = colorValue;\n",
      "    var text = L.DomUtil.create('span', '', row); text.textContent = label;\n",
      "  }\n",
      "  function updateLegend(map, message) {\n",
      "    if (legends[message.id]) map.removeControl(legends[message.id]);\n",
      "    var control = L.control({position: 'bottomright'});\n",
      "    control.onAdd = function() {\n",
      "      var div = L.DomUtil.create('div', 'pm25-surface-legend');\n",
      "      var title = L.DomUtil.create('div', 'pm25-legend-title', div);\n",
      "      title.textContent = message.legend.title;\n",
      "      if (message.legend.type === 'categorical') {\n",
      "        legendRow(div, '#0F766E', 'TCEQ only');\n",
      "        legendRow(div, '#7C3AED', 'AQMesh only');\n",
      "        legendRow(div, '#D97706', 'Both networks');\n",
      "      } else {\n",
      "        var gradient = L.DomUtil.create('div', 'pm25-legend-gradient', div);\n",
      "        var gradientPalette = palettes[message.palette] || palettes.concentration;\n",
      "        gradient.style.background = 'linear-gradient(to right,' + gradientPalette.join(',') + ')';\n",
      "        var labels = L.DomUtil.create('div', 'pm25-legend-scale', div);\n",
      "        [message.legend.low, message.legend.mid, message.legend.high].forEach(function(label) {\n",
      "          var span = L.DomUtil.create('span', '', labels); span.textContent = label;\n",
      "        });\n",
      "      }\n",
      "      var blank = L.DomUtil.create('div', 'pm25-legend-note', div);\n",
      "      blank.textContent = 'Blank area = unsupported';\n",
      "      var sensorTitle = L.DomUtil.create('div', 'pm25-legend-subtitle', div);\n",
      "      sensorTitle.textContent = 'Sensor values';\n",
      "      if (message.legend.sensors.indexOf('TCEQ') >= 0)\n",
      "        legendRow(div, '#0F766E', 'TCEQ', 'pm25-legend-marker pm25-legend-marker-tceq');\n",
      "      if (message.legend.sensors.indexOf('Dallas AQMesh') >= 0)\n",
      "        legendRow(div, '#7C3AED', 'Dallas AQMesh', 'pm25-legend-marker pm25-legend-marker-aqmesh');\n",
      "      var frameLabels = message.legend.frame || [];\n",
      "      if (!Array.isArray(frameLabels)) frameLabels = [frameLabels];\n",
      "      if (frameLabels.length) {\n",
      "        var frame = L.DomUtil.create('div', 'pm25-legend-frame', div);\n",
      "        frameLabels.forEach(function(label) {\n",
      "          var line = L.DomUtil.create('div', 'pm25-legend-frame-line', frame);\n",
      "          line.textContent = label;\n",
      "        });\n",
      "      }\n",
      "      L.DomEvent.disableClickPropagation(div); L.DomEvent.disableScrollPropagation(div);\n",
      "      return div;\n",
      "    };\n",
      "    control.addTo(map); legends[message.id] = control;\n",
      "  }\n",
      "  function drawSurface(message, attempt) {\n",
      "    var widget = HTMLWidgets.find('#' + message.id);\n",
      "    if (!widget || !widget.getMap) {\n",
      "      if (attempt < 20) setTimeout(function() { drawSurface(message, attempt + 1); }, 100);\n",
      "      return;\n",
      "    }\n",
      "    var map = widget.getMap();\n",
      "    if (overlays[message.id]) map.removeLayer(overlays[message.id]);\n",
      "    var canvas = document.createElement('canvas');\n",
      "    canvas.width = message.cols; canvas.height = message.rows;\n",
      "    var context = canvas.getContext('2d'), image = context.createImageData(message.cols, message.rows);\n",
      "    for (var i = 0; i < message.values.length; i++) {\n",
      "      var value = message.values[i], rgba = Number.isFinite(value) ? surfaceColor(value, message) : [0,0,0,0];\n",
      "      image.data[i*4] = rgba[0]; image.data[i*4+1] = rgba[1]; image.data[i*4+2] = rgba[2]; image.data[i*4+3] = rgba[3];\n",
      "    }\n",
      "    context.putImageData(image, 0, 0);\n",
      "    var bounds = [[message.bounds.south, message.bounds.west],[message.bounds.north, message.bounds.east]];\n",
      "    overlays[message.id] = L.imageOverlay(canvas.toDataURL('image/png'), bounds, {opacity: 0.72, interactive: false}).addTo(map);\n",
      "    updateLegend(map, message);\n",
      "    if (message.fit) map.fitBounds(bounds, {padding:[8,8]});\n",
      "  }\n",
      "  Shiny.addCustomMessageHandler('pm25-surface-frame', function(message) { drawSurface(message, 0); });\n",
      "  function clearMapSync(id) {\n",
      "    var sync = mapSyncs[id];\n",
      "    if (!sync) return;\n",
      "    sync.entries.forEach(function(entry) {\n",
      "      if (entry.map && entry.handler) entry.map.off('moveend', entry.handler);\n",
      "    });\n",
      "    delete mapSyncs[id];\n",
      "  }\n",
      "  function configureMapSync(message, attempt) {\n",
      "    if (mapSyncRequests[message.id] !== message) return;\n",
      "    clearMapSync(message.id);\n",
      "    if (!message.enabled) return;\n",
      "    var entries = message.maps.map(function(id) {\n",
      "      var widget = HTMLWidgets.find('#' + id);\n",
      "      return widget && widget.getMap ? {id: id, map: widget.getMap()} : null;\n",
      "    });\n",
      "    if (entries.some(function(entry) { return !entry; })) {\n",
      "      if (attempt < 40) setTimeout(function() { configureMapSync(message, attempt + 1); }, 100);\n",
      "      return;\n",
      "    }\n",
      "    var sync = {entries: entries, busy: false};\n",
      "    entries.forEach(function(entry) {\n",
      "      entry.handler = function() {\n",
      "        if (sync.busy) return;\n",
      "        sync.busy = true;\n",
      "        var center = entry.map.getCenter(), zoom = entry.map.getZoom();\n",
      "        entries.forEach(function(target) {\n",
      "          if (target !== entry) target.map.setView(center, zoom, {animate: false});\n",
      "        });\n",
      "        sync.busy = false;\n",
      "      };\n",
      "      entry.map.on('moveend', entry.handler);\n",
      "    });\n",
      "    mapSyncs[message.id] = sync;\n",
      "    entries[1].map.setView(entries[0].map.getCenter(), entries[0].map.getZoom(), {animate: false});\n",
      "  }\n",
      "  Shiny.addCustomMessageHandler('pm25-map-sync', function(message) {\n",
      "    mapSyncRequests[message.id] = message;\n",
      "    configureMapSync(message, 0);\n",
      "  });\n",
      "  Shiny.addCustomMessageHandler('pm25-sidebar-top', function(message) {\n",
      "    setTimeout(function() {\n",
      "      var sidebar = document.querySelector('.bslib-sidebar-layout > .sidebar');\n",
      "      if (sidebar) sidebar.scrollTop = 0;\n",
      "    }, 60);\n",
      "  });\n",
      "  Shiny.addCustomMessageHandler('pm25-map-resize', function(ids) {\n",
      "    setTimeout(function() { ids.forEach(function(id) { var w=HTMLWidgets.find('#'+id); if(w&&w.getMap) w.getMap().invalidateSize(); }); }, 120);\n",
      "  });\n",
      "})();"
    ))
  ),
  sidebar = bslib::sidebar(
    width = 370,
    if (fire_context_available) shiny::conditionalPanel(
      condition = "input.dashboard_tabs == 'fire_wind'",
      fire_context_controls("fire_context", fire_stations)
    ),
    shiny::conditionalPanel(
      condition = paste(
        "input.dashboard_tabs != 'spatial' &&",
        "input.dashboard_tabs != 'fire_wind' &&",
        "!(input.dashboard_tabs == 'events' && input.event_tabs != 'single_site')"
      ),
      shiny::selectInput(
        "data_source", "Monitoring network",
        choices = c(
          "Combined" = "Combined", "TCEQ" = "TCEQ",
          "Dallas AQMesh" = "Dallas AQMesh",
          if (!is.null(portal_bundle)) "AQMesh portal"
        ), selected = "Combined"
      ),
      shiny::selectInput(
        "site", "Monitoring site", choices = site_choices, selected = default_site
      ),
      shiny::uiOutput("site_details"),
      shiny::uiOutput("measurement_control"),
      shiny::uiOutput("temperature_unit_control"),
      leaflet::leafletOutput("site_map", height = 310),
      shiny::conditionalPanel(
        condition = paste(
          "!(input.dashboard_tabs == 'site_overview' &&",
          "input.site_tabs == 'trends')"
        ),
      shiny::tags$label(
        class = "date-window-label", `for` = "date_window_days", "Date window"
      ),
      shiny::div(
        class = "date-window-controls",
        shiny::actionButton(
          "date_previous", NULL, icon = shiny::icon("chevron-left"),
          title = "Move to the preceding window", `aria-label` = "Earlier period"
        ),
        shiny::selectInput(
          "date_window_days", NULL,
          choices = c(
            "7 days" = "7", "14 days" = "14", "30 days" = "30",
            "60 days" = "60", "90 days" = "90"
          ), selected = "30", width = "100%"
        ),
        shiny::actionButton(
          "date_next", NULL, icon = shiny::icon("chevron-right"),
          title = "Move to the following window", `aria-label` = "Later period"
        ),
        shiny::actionButton(
          "date_latest", "Latest", title = "Return to the latest available data"
        )
      ),
      shiny::dateRangeInput(
        "date_range", "Exact dates", start = default_dates[1], end = default_dates[2],
        min = tceq_dashboard_date_bounds(default_bundle)[1],
        max = tceq_dashboard_date_bounds(default_bundle)[2],
        format = "yyyy-mm-dd", separator = " to "
      ),
      shiny::uiOutput("date_window_summary"),
      shiny::helpText("The temporal heatmap is limited to 90 days.")
      ),
      shiny::uiOutput("cache_status"),
      shiny::div(
        class = "download-row",
        shiny::downloadButton("download_hourly", "Download visible measurement"),
        shiny::downloadButton("download_events", "Download site events")
      )
    ),
    shiny::conditionalPanel(
      condition = paste(
        "input.dashboard_tabs == 'events' &&",
        "(input.event_tabs == 'regional' || input.event_tabs == 'maps')"
      ),
      shiny::conditionalPanel(
        condition = "input.event_tabs == 'regional'",
        shiny::selectInput(
          "regional_event_network", "Anchor network",
          choices = c(
            "Both networks" = "All", "TCEQ" = "TCEQ",
            "Dallas AQMesh" = "Dallas AQMesh"
          ), selected = "All"
        ),
        shiny::div(
          class = "regional-event-filter-grid",
          shiny::selectInput(
            "regional_event_min_days", "Minimum span",
            choices = c(
              "2+ days" = "2", "3+ days" = "3", "5+ days" = "5",
              "7+ days" = "7", "14+ days" = "14"
            ), selected = "2"
          ),
          shiny::selectInput(
            "regional_event_min_sites", "Minimum aligned sites",
            choices = c(
              "Any" = "1", "2+ sites" = "2", "3+ sites" = "3",
              "5+ sites" = "5", "10+ sites" = "10"
            ), selected = "1"
          )
        ),
        shiny::selectizeInput(
          "regional_anchor", "Anchor multi-day event", choices = anchor_choices,
          selected = default_anchor, options = list(maxOptions = 5000)
        ),
        shiny::uiOutput("regional_event_filter_status")
      ),
      shiny::conditionalPanel(
        condition = "input.event_tabs == 'maps'",
        shiny::selectizeInput(
          "regional_map_event", "Multi-day particulate event",
          choices = anchor_choices, selected = default_anchor,
          options = list(maxOptions = 5000)
        ),
        shiny::helpText(
          "Selecting an MDPE sets the map window to the event plus two context days on each side. You can then edit the dates directly."
        )
      ),
      shiny::dateRangeInput(
        "regional_dates", "Regional date window",
        start = default_dates[1], end = default_dates[2],
        min = min(station_index$first_date), max = max(station_index$last_date),
        format = "yyyy-mm-dd", separator = " to "
      ),
      shiny::conditionalPanel(
        condition = "input.event_tabs == 'maps'",
        shiny::div(
          class = "regional-spatial-controls",
          shiny::selectInput(
            "regional_map_view", "Surface network",
            choices = c("Combined", "TCEQ", "Dallas AQMesh", "Disagreement"),
            selected = "Combined"
          ),
          shiny::selectInput(
            "regional_metric", "Map time scale",
            choices = c(
              "Daily average" = "daily_avg", "Daily maximum" = "daily_max",
              "Hourly" = "hourly"
            ), selected = "daily_avg"
          ),
          shiny::uiOutput("regional_frame_control"),
          shiny::checkboxInput(
            "regional_adaptive", "Adaptive scale for static frame", FALSE
          ),
          shiny::checkboxInput(
            "regional_compare", "Compare TCEQ and AQMesh maps", FALSE
          ),
          shiny::selectInput(
            "regional_speed", "Animation speed",
            choices = c("Slow" = "1800", "Normal" = "1000", "Fast" = "500"),
            selected = "1000"
          ),
          shiny::actionButton(
            "regional_generate", "Generate animation",
            icon = shiny::icon("film")
          ),
          shiny::uiOutput("regional_animation_status")
        )
      ),
      shiny::uiOutput("regional_cache_status"),
      shiny::conditionalPanel(
        condition = "input.event_tabs == 'regional'",
        shiny::div(
          class = "download-row",
          shiny::downloadButton(
            "download_regional_reach", "Download reach",
            class = "pm25-client-download"
          ),
          shiny::downloadButton(
            "download_regional_overlap", "Download overlaps",
            class = "pm25-client-download"
          )
        )
      ),
      shiny::conditionalPanel(
        condition = "input.event_tabs == 'maps'",
        shiny::div(
          class = "download-row",
          shiny::downloadButton(
            "download_regional_grid", "Download current grid",
            class = "pm25-client-download"
          )
        )
      )
    ),
    shiny::conditionalPanel(
      condition = "input.dashboard_tabs == 'spatial'",
      shiny::div(
        class = "regional-spatial-controls",
      shiny::selectInput(
        "spatial_measurement", "Measurement",
        choices = stats::setNames(
          tceq_dashboard_measurement_catalog()$key,
          tceq_dashboard_measurement_catalog()$label
        ),
        selected = "pm25"
      ),
      shiny::conditionalPanel(
        condition = "input.spatial_measurement == 'temperature'",
        shiny::selectInput(
          "spatial_temperature_unit", "Temperature units",
          choices = c("Celsius (°C)" = "C", "Fahrenheit (°F)" = "F"),
          selected = "C"
        )
      ),
      shiny::selectInput(
        "spatial_map_view", "Surface network",
        choices = c("Combined", "TCEQ", "Dallas AQMesh", "Disagreement"),
        selected = "Combined"
      ),
      shiny::selectInput(
        "spatial_metric", "Daily statistic",
        choices = c("Daily average" = "daily_avg", "Daily maximum" = "daily_max"),
        selected = "daily_avg"
      ),
      shiny::dateRangeInput(
        "spatial_dates", "Date window",
        start = default_dates[1], end = default_dates[2],
        min = min(station_index$first_date), max = max(station_index$last_date),
        format = "yyyy-mm-dd", separator = " to "
      ),
      shiny::uiOutput("spatial_frame_control"),
      shiny::checkboxInput(
        "spatial_adaptive", "Adaptive scale for static frame", FALSE
      ),
      shiny::checkboxInput(
        "spatial_compare", "Compare TCEQ and AQMesh maps", FALSE
      ),
      shiny::selectInput(
        "spatial_speed", "Animation speed",
        choices = c("Slow" = "1800", "Normal" = "1000", "Fast" = "500"),
        selected = "1000"
      ),
      shiny::actionButton(
        "spatial_generate", "Generate animation",
        icon = shiny::icon("film")
      ),
      shiny::uiOutput("spatial_animation_status"),
      shiny::uiOutput("spatial_cache_status")
      ),
      shiny::div(
        class = "download-row",
        shiny::downloadButton(
          "download_spatial_grid", "Download current grid",
          class = "pm25-client-download"
        )
      )
    )
  ),
  bslib::navset_card_tab(
    id = "dashboard_tabs",
    selected = if (nzchar(portal_export_path)) "site_overview" else
      if (fire_context_available) "fire_wind" else "site_overview",
    bslib::nav_panel(
      "Site Overview", value = "site_overview",
      bslib::navset_card_tab(
        id = "site_tabs",
        bslib::nav_panel(
      "Overview", value = "overview",
      bslib::layout_columns(
        col_widths = c(2, 2, 2, 2, 2, 2),
        metric_box("Valid coverage", "kpi_coverage"),
        metric_box("Latest valid date", "kpi_latest"),
        metric_box("Maximum", "kpi_max"),
        metric_box("95th percentile", "kpi_p95"),
        metric_box("PM2.5 spikes", "kpi_spikes"),
        metric_box("PM2.5 MDPEs", "kpi_multiday")
      ),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(
          shiny::textOutput("overview_daily_title", inline = TRUE)
        ),
        plotly::plotlyOutput("overview_daily_plot", height = "480px")
      ),
      shiny::p(
        class = "method-note",
        shiny::textOutput("overview_method_note", inline = TRUE)
      )
    ),
    bslib::nav_panel(
      "Hourly heatmap", value = "heatmap",
      shiny::div(
        class = "heatmap-controls",
        shiny::checkboxInput(
          "adaptive_heatmap", "Use an adaptive color scale", value = FALSE
        )
      ),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(shiny::textOutput("heatmap_title", inline = TRUE)),
        plotly::plotlyOutput("heatmap_plot", height = "700px")
      ),
      shiny::p(class = "method-note", shiny::textOutput("heatmap_caption", inline = TRUE))
    ),
    bslib::nav_panel(
      "Trends", value = "trends",
      bslib::layout_columns(
        col_widths = c(6, 6),
        bslib::card(
          full_screen = TRUE,
          bslib::card_header(shiny::textOutput("diurnal_title", inline = TRUE)),
          plotly::plotlyOutput("diurnal_plot", height = "390px")
        ),
        bslib::card(
          full_screen = TRUE,
          bslib::card_header(shiny::textOutput("seasonal_title", inline = TRUE)),
          plotly::plotlyOutput("seasonal_plot", height = "390px")
        )
      ),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(shiny::textOutput("long_term_title", inline = TRUE)),
        plotly::plotlyOutput("long_term_plot", height = "500px")
      )
        )
      )
    ),
    bslib::nav_panel(
      "PM2.5 Events", value = "events",
      bslib::navset_card_tab(
        id = "event_tabs",
        bslib::nav_panel(
          "Single Site", value = "single_site",
      bslib::layout_columns(
        col_widths = c(7, 5),
        bslib::card(
          full_screen = TRUE,
          bslib::card_header(
            shiny::div(
              class = "card-header-controls",
              shiny::span("Identified events"),
              shiny::selectInput(
                "event_type", NULL,
                choices = c(
                  "All event types" = "all", "Short-term spikes" = "short_spike",
                  "Multi-day particulate events" = "multi_day"
                ), selected = "all", width = "250px"
              )
            )
          ),
          DT::DTOutput("event_table")
        ),
        bslib::card(
          full_screen = TRUE,
          bslib::card_header("Events by year"),
          plotly::plotlyOutput("event_annual_plot", height = "360px")
        )
      ),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header("Selected event: hourly detail"),
        shiny::uiOutput("event_details"),
        shiny::selectizeInput(
          "raw_series", "Optional raw report-table overlays",
          choices = character(), selected = character(), multiple = TRUE,
          options = list(plugins = list("remove_button"), placeholder = "Composite only")
        ),
        shiny::p(
          class = "method-note",
          paste(
            "Raw series are diagnostic overlays only; TCEQ report-table identifiers are month-local,",
            "while Dallas AQMesh pod identifiers and revision counts are retained explicitly.",
            "Event labels remain composite-based."
          )
        ),
        plotly::plotlyOutput("event_plot", height = "560px")
      ),
      shiny::p(
        class = "method-note",
        paste(
          "A multi-day particulate event contains at least two core days.",
          "Each core day has at least 18 valid hours, daily maximum ≥25 µg/m³,",
          "daily median ≥15 µg/m³, and daily IQR ≥10 µg/m³.",
          "One adequately observed non-core trough day may bridge core days."
        )
      )
        ),
        bslib::nav_panel(
          "Regional", value = "regional",
          bslib::layout_columns(
            col_widths = c(3, 3, 3, 3),
            metric_box("Peak balanced reach", "regional_kpi_reach"),
            metric_box("Directly overlapping sites", "regional_kpi_sites"),
            metric_box("Peak affected date", "regional_kpi_date"),
            metric_box("Coverage at peak", "regional_kpi_coverage")
          ),
          bslib::card(
            full_screen = TRUE,
            bslib::card_header("Multi-day event alignment across sensors"),
            plotly::plotlyOutput("regional_alignment_plot", height = "620px")
          ),
          bslib::layout_columns(
            col_widths = c(7, 5),
            bslib::card(
              full_screen = TRUE,
              bslib::card_header("Daily observed reach"),
              shiny::uiOutput("regional_coverage_badge"),
              plotly::plotlyOutput("regional_reach_plot", height = "420px")
            ),
            bslib::card(
              full_screen = TRUE,
              bslib::card_header("Direct and span-only overlaps"),
              shiny::uiOutput("regional_overlap_panel")
            )
          ),
          shiny::p(
            class = "method-note",
            paste(
              "Balanced reach averages within-network percentages when at least three sites in a network are eligible.",
              "An affected site-day meets the MDPE core criteria: maximum ≥25, median ≥15, and IQR ≥10 µg/m³.",
              "It is descriptive and is not a regulatory determination."
            )
          )
        ),
        bslib::nav_panel(
          "Maps", value = "maps",
          shiny::uiOutput("regional_surface_summary"),
          shiny::conditionalPanel(
            condition = "!input.regional_compare",
            bslib::card(
              full_screen = TRUE,
              fill = FALSE,
              class = "regional-map-card",
              bslib::card_header("Exploratory regional PM2.5 surface"),
              leaflet::leafletOutput("regional_surface_map", height = "690px")
            )
          ),
          shiny::conditionalPanel(
            condition = "input.regional_compare",
            bslib::layout_columns(
              col_widths = c(6, 6),
              bslib::card(
                full_screen = TRUE, fill = FALSE,
                class = "regional-map-card",
                bslib::card_header("TCEQ surface"),
                leaflet::leafletOutput("regional_tceq_map", height = "620px")
              ),
              bslib::card(
                full_screen = TRUE, fill = FALSE,
                class = "regional-map-card",
                bslib::card_header("Dallas AQMesh surface"),
                leaflet::leafletOutput("regional_aqmesh_map", height = "620px")
              )
            )
          ),
          shiny::p(
            class = "method-note",
            paste(
              "Surfaces use inverse-distance weighting only where sensor support is adequate.",
              "Blank areas are intentionally not extrapolated. AQMesh and Combined views are exploratory and non-regulatory."
            )
          )
        )
      )
    ),
    bslib::nav_panel(
      "Spatial explorer", value = "spatial",
      shiny::uiOutput("spatial_surface_summary"),
      shiny::conditionalPanel(
        condition = "!input.spatial_compare",
        bslib::card(
          full_screen = TRUE, fill = FALSE, class = "regional-map-card",
          bslib::card_header("Exploratory multi-measurement surface"),
          leaflet::leafletOutput("spatial_surface_map", height = "690px")
        )
      ),
      shiny::conditionalPanel(
        condition = "input.spatial_compare",
        bslib::layout_columns(
          col_widths = c(6, 6),
          bslib::card(
            full_screen = TRUE, fill = FALSE, class = "regional-map-card",
            bslib::card_header("TCEQ surface"),
            leaflet::leafletOutput("spatial_tceq_map", height = "620px")
          ),
          bslib::card(
            full_screen = TRUE, fill = FALSE, class = "regional-map-card",
            bslib::card_header("Dallas AQMesh surface"),
            leaflet::leafletOutput("spatial_aqmesh_map", height = "620px")
          )
        )
      ),
      shiny::p(
        class = "method-note",
        paste(
          paste(
            "Daily surfaces are available for PM2.5, PM10, NO₂, O₃, SO₂, CO,",
            "TVOC, temperature, and relative humidity where monitoring support is adequate."
          ),
          "Blank areas are intentionally not extrapolated. AQMesh and Combined views are exploratory and non-regulatory."
        )
      )
    ),
    if (fire_context_available) fire_context_panel("fire_context"),
    bslib::nav_panel(
      "Data quality",
      shiny::uiOutput("quality_summary"),
      bslib::layout_columns(
        col_widths = c(8, 4),
        bslib::card(
          full_screen = TRUE,
          bslib::card_header("Annual PM2.5 coverage and composite source"),
          plotly::plotlyOutput("quality_plot", height = "430px")
        ),
        bslib::card(
          full_screen = TRUE,
          bslib::card_header("Raw PM2.5 hourly quality flags"),
          DT::DTOutput("flag_table")
        )
      ),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header("Computed versus source-reported daily average"),
        plotly::plotlyOutput("daily_difference_plot", height = "430px")
      ),
      shiny::uiOutput("source_method_note")
    )
  )
)

dashboard_server <- tceq_dashboard_server(
  station_index = station_index,
  event_index = event_index,
  load_bundle = load_bundle,
  cache_manifest = cache_manifest,
  cache_stale = cache_stale,
  load_regional = load_regional,
  regional_available = regional_available,
  portal_bundle = portal_bundle
)

server <- function(input, output, session) {
  dashboard_server(input, output, session)
  if (fire_context_available) {
    fire_context_server(
      "fire_context", shiny::reactive(identical(input$dashboard_tabs, "fire_wind")),
      fire_stations, load_bundle, load_fire_context
    )
  }
}

shiny::shinyApp(ui, server)
