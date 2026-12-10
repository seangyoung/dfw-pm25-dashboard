# AQMesh's single-location exporter repeats the A1 cell reference on every
# body cell. Read the cells in document order after checking each row's width.
aqmesh_read_portal_export <- function(path) {
  members <- utils::unzip(path, list = TRUE)$Name
  sheets <- grep("^xl/worksheets/sheet[0-9]+[.]xml$", members, value = TRUE)
  if (length(sheets) != 1L) stop("Export exactly one monitoring location.")
  con <- unz(path, sheets[[1]], open = "rb")
  on.exit(close(con))
  doc <- xml2::read_xml(con, options = "NONET")
  ns <- c(x = "http://schemas.openxmlformats.org/spreadsheetml/2006/main")
  rows <- xml2::xml_find_all(doc, "/x:worksheet/x:sheetData/x:row", ns)
  if (length(rows) < 2L) stop("The export contains no readings.")
  cells <- function(row) {
    xml2::xml_text(xml2::xml_find_first(
      xml2::xml_find_all(row, "./x:c", ns), "./x:is/x:t | ./x:v", ns
    ))
  }
  header <- cells(rows[[1]])
  if (anyNA(header) || anyDuplicated(header)) stop("Invalid AQMesh header.")
  values <- lapply(rows[-1], cells)
  if (any(lengths(values) != length(header))) stop("AQMesh table row widths differ.")
  raw <- as.data.frame(do.call(rbind, values), stringsAsFactors = FALSE)
  names(raw) <- header
  required <- c("POD Serial Number", "Location Name", "UTC (Interval start)",
    "UTC (Interval end)", "PM State", "PM2.5 Scaled µg/m³")
  if (!all(required %in% header)) {
    stop("Choose UTC, 1 hour, Scaled, and PM2.5 in the AQMesh portal before exporting.")
  }
  pod <- unique(raw[["POD Serial Number"]])
  site <- unique(raw[["Location Name"]])
  if (length(pod) != 1L || length(site) != 1L || anyNA(c(pod, site)) ||
      any(!nzchar(c(pod, site)))) stop("Export exactly one pod and location.")
  excel_utc <- function(x) {
    as.POSIXct(round(suppressWarnings(as.numeric(x)) * 86400),
      origin = "1899-12-30", tz = "UTC")
  }
  start <- excel_utc(raw[["UTC (Interval start)"]])
  end <- excel_utc(raw[["UTC (Interval end)"]])
  if (anyNA(start) || anyNA(end) || any(as.numeric(end) - as.numeric(start) != 3600) ||
      any(as.numeric(start) %% 3600 != 0)) stop("Expected whole-hour UTC intervals.")
  if (anyDuplicated(start)) stop("The export contains duplicate UTC intervals.")
  order <- order(start)
  list(pod = pod, site = site, start = start[order], end = end[order],
    raw = raw[order, , drop = FALSE],
    measurements = intersect(c("PM2.5 Scaled µg/m³", "PM10 Scaled µg/m³",
      "NO2 Scaled ppb", "TVOC (EO) Scaled ppb", "Temperature C", "Humidity %RH"), header))
}

aqmesh_portal_measurement <- function(data, measurement) {
  state_column <- switch(measurement,
    "PM2.5 Scaled µg/m³" = "PM State", "PM10 Scaled µg/m³" = "PM State",
    "NO2 Scaled ppb" = "NO2 State", "TVOC (EO) Scaled ppb" = "TVOC (EO) State", NULL)
  raw <- data$raw[[measurement]]
  value <- suppressWarnings(as.numeric(raw))
  state <- if (is.null(state_column)) rep("Unavailable", length(raw)) else
    data$raw[[state_column]]
  if (is.null(state)) state <- rep(NA_character_, length(raw))
  state_ok <- is.null(state_column) | tolower(trimws(state)) %in% c("reading", "ok")
  range_ok <- switch(measurement,
    "Temperature C" = value >= -40 & value <= 65,
    "Humidity %RH" = value >= 0 & value <= 100,
    value >= 0 & value < 9999)
  flag <- ifelse(!is.finite(value), "Missing or nonnumeric",
    ifelse(!state_ok, "Sensor state", ifelse(!range_ok, "Outside screening range", "")))
  value[nzchar(flag)] <- NA_real_
  data.frame(timestamp_utc = data$start, interval_end_utc = data$end,
    value = value, reported_value = raw, sensor_state = state, flag = flag)
}

aqmesh_portal_bundle <- function(path, source_label = basename(path)) {
  data <- aqmesh_read_portal_export(path)
  network <- "AQMesh portal"
  id <- paste0("PORTAL_AQMESH_", data$pod)
  wall <- aqmesh_wall_datetime(data$start)
  state <- data$raw[["PM State"]]
  raw <- tibble::tibble(
    aqs_site_id = id, site_name = data$site, datetime_utc = data$start,
    interval_end_utc = data$end, datetime_lstd = wall, date = as.Date(wall, tz = "UTC"),
    hour = as.integer(format(wall, "%H", tz = "UTC")),
    hour_lstd = format(wall, "%H:00", tz = "UTC"),
    data_source = network, pod_serial_number = data$pod,
    source_file = source_label, report_block = NA_integer_, poc = NA_integer_,
    raw_series_key = id, regulatory_qa = FALSE, revision_count = NA_integer_,
    parameter_code = "AQMESH_PM25_SCALED",
    particleprotocol_version = if ("Particle Protocol Version" %in% names(data$raw)) {
      data$raw[["Particle Protocol Version"]]
    } else NA_character_,
    reading_status = state, reading_status_normalized = aqmesh_normalize_status(state)
  )
  columns <- list(
    c("PM2.5 Scaled µg/m³", "pm25_ug_m3", "value_flag"),
    c("PM10 Scaled µg/m³", "pm10_ug_m3", "pm10_flag"),
    c("NO2 Scaled ppb", "no2_ppb", "no2_flag"),
    c("TVOC (EO) Scaled ppb", "tvoc_ppb", "tvoc_flag"),
    c("Temperature C", "temperature_c", "temperature_flag"),
    c("Humidity %RH", "relative_humidity_percent", "humidity_flag")
  )
  for (channel in columns) {
    if (channel[1] %in% data$measurements) {
      measurement <- aqmesh_portal_measurement(data, channel[1])
      raw[[channel[2]]] <- measurement$value
      raw[[channel[3]]] <- ifelse(nzchar(measurement$flag), measurement$flag, NA_character_)
    } else {
      raw[[channel[2]]] <- NA_real_
      raw[[channel[3]]] <- NA_character_
    }
  }
  for (channel in c("o3", "so2", "co")) {
    raw[[paste0(channel, if (channel == "co") "_ppm" else "_ppb")]] <- NA_real_
    raw[[paste0(channel, "_flag")]] <- NA_character_
  }
  raw$pm25_raw <- data$raw[["PM2.5 Scaled µg/m³"]]
  raw$pm25_scaled_raw <- suppressWarnings(as.numeric(raw$pm25_raw))
  raw$pm25_prescale_raw <- if ("PM2.5 PreScaled µg/m³" %in% names(data$raw)) {
    suppressWarnings(as.numeric(data$raw[["PM2.5 PreScaled µg/m³"]]))
  } else NA_real_
  hourly_utc <- aqmesh_build_utc_composite(raw, field_only = FALSE)
  hourly <- aqmesh_complete_display_hours(aqmesh_build_display_composite(hourly_utc))
  hourly$data_source <- network
  hourly$composite_selection[hourly$composite_selection == "aqmesh_scaled_latest_revision"] <-
    "aqmesh_scaled_portal_export"
  daily <- aqmesh_build_daily_summary(hourly_utc)
  daily$data_source <- network
  events <- dplyr::mutate(tceq_build_event_index(hourly_utc, daily),
    data_source = network, time_label = "Central time")
  metadata <- tibble::tibble(
    aqs_site_id = id, site_name = data$site, source_station_id = data$site,
    data_source = network, network_label = network,
    pod_serial_number = as.integer(data$pod),
    latitude = NA_real_, longitude = NA_real_, county = NA_character_,
    city = NA_character_, cams_id = NA_integer_, active = TRUE, time_label = "Central time",
    first_date = min(raw$date), last_date = max(raw$date),
    valid_hours = sum(is.finite(raw$pm25_ug_m3))
  )
  list(metadata = metadata, hourly = hourly, daily = daily, events = events,
    raw_hourly = raw, provenance = list(source = "AQMeshData portal export",
      workbook = source_label, sha256 = sha256_file(path)))
}

aqmesh_portal_set_location <- function(bundle, coordinates, analysis_crs = 3083L) {
  coordinates <- suppressWarnings(as.numeric(strsplit(coordinates, ",", fixed = TRUE)[[1]]))
  if (length(coordinates) != 2L || any(!is.finite(coordinates)) ||
      abs(coordinates[1]) > 90 || abs(coordinates[2]) > 180) {
    stop("AQMesh coordinates must be latitude,longitude in decimal degrees.")
  }
  require_packages("sf")
  bundle$metadata$latitude <- coordinates[1]
  bundle$metadata$longitude <- coordinates[2]
  point <- sf::st_as_sf(bundle$metadata, coords = c("longitude", "latitude"), crs = 4326)
  xy <- sf::st_coordinates(sf::st_transform(point, analysis_crs))
  bundle$spatial_point <- list(crs = analysis_crs, x = xy[1, "X"], y = xy[1, "Y"])
  bundle
}
