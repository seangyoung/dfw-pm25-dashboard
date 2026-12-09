fire_context_airport <- function() {
  list(name = "DFW International Airport (KDFW)", station = "72259003927",
       lat = 32.897, lon = -97.019)
}

fire_context_utc <- function(seconds) {
  as.POSIXct(seconds, origin = "1970-01-01", tz = "UTC")
}

fire_context_geometry <- function(lon, lat, origin_lon, origin_lat) {
  radians <- pi / 180
  phi <- lat * radians
  origin_phi <- origin_lat * radians
  delta <- (lon - origin_lon) * radians
  a <- sin((phi - origin_phi) / 2)^2 +
    cos(origin_phi) * cos(phi) * sin(delta / 2)^2
  list(
    distance_km = 6371.0088 * 2 * asin(sqrt(pmin(1, a))),
    bearing = (atan2(
      sin(delta) * cos(phi),
      cos(origin_phi) * sin(phi) - sin(origin_phi) * cos(phi) * cos(delta)
    ) / radians + 360) %% 360
  )
}

fire_context_clean_detections <- function(raw, radius_km = 300) {
  required <- c("latitude", "longitude", "acq_date", "acq_time", "satellite",
                "confidence", "instrument", "type", "frp")
  stopifnot(all(required %in% names(raw)))
  airport <- fire_context_airport()
  time <- suppressWarnings(as.numeric(raw$acq_time))
  day <- as.Date(as.character(raw$acq_date), format = "%Y-%m-%d")
  hour <- time %/% 100
  minute <- time %% 100
  valid <- is.finite(time) & time == floor(time) & hour %in% 0:23 &
    minute %in% 0:59 & !is.na(day) & is.finite(raw$latitude) &
    abs(raw$latitude) <= 90 & is.finite(raw$longitude) & abs(raw$longitude) <= 180 &
    tolower(raw$confidence) %in% c("n", "h", "nominal", "high") &
    toupper(raw$instrument) %in% "VIIRS" & raw$type %in% 0
  x <- data.frame(
    timestamp = fire_context_utc(as.numeric(day[valid]) * 86400 +
      hour[valid] * 3600 + minute[valid] * 60),
    latitude = raw$latitude[valid], longitude = raw$longitude[valid],
    satellite = toupper(trimws(raw$satellite[valid])),
    confidence = substr(tolower(raw$confidence[valid]), 1, 1),
    frp_mw = ifelse(is.finite(raw$frp[valid]) & raw$frp[valid] >= 0,
                    raw$frp[valid], NA_real_)
  )
  x$satellite[x$satellite %in% c("N", "SNPP", "SUOMI NPP")] <- "S-NPP"
  x$satellite[x$satellite %in% c("1", "N20", "NOAA-20", "J1")] <- "NOAA-20"
  x$satellite[x$satellite %in% c("2", "N21", "NOAA-21", "J2")] <- "NOAA-21"
  distance <- fire_context_geometry(
    x$longitude, x$latitude, airport$lon, airport$lat
  )$distance_km
  x <- x[distance <= radius_km & x$satellite %in% c("S-NPP", "NOAA-20", "NOAA-21"), ]
  x <- x[order(x$timestamp, x$latitude, x$longitude, x$satellite,
               x$confidence != "h", -x$frp_mw), ]
  unique_key <- c("timestamp", "latitude", "longitude", "satellite")
  keep <- !duplicated(x[unique_key])
  list(detections = x[keep, ], eligible_rows = nrow(x), duplicates = sum(!keep))
}

fire_context_group_detections <- function(x, distance_km = 1, minutes = 90) {
  x <- x[order(x$timestamp, x$latitude, x$longitude, x$satellite), ]
  seconds <- as.numeric(x$timestamp)
  # Each member must be close to the first detection. This prevents chains
  # of nearby pixels from linking hours or kilometers beyond the thresholds.
  group <- integer(nrow(x))
  last <- findInterval(seconds + minutes * 60, seconds)
  for (i in seq_len(nrow(x))) {
    if (group[i] != 0L) next
    candidates <- seq.int(i, last[i])
    candidates <- candidates[group[candidates] == 0L]
    distance <- fire_context_geometry(
      x$longitude[candidates], x$latitude[candidates], x$longitude[i], x$latitude[i]
    )$distance_km
    group[candidates[distance <= distance_km]] <- i
  }
  first <- which(group == seq_along(group))
  result <- x[first, c("timestamp", "latitude", "longitude")]
  members <- split(seq_along(group), factor(group, levels = first))
  result$detections <- lengths(members)
  result$satellites <- vapply(members, function(i) {
    paste(sort(unique(x$satellite[i])), collapse = ", ")
  }, character(1))
  result$max_frp_mw <- vapply(members, function(i) {
    values <- x$frp_mw[i]
    if (all(is.na(values))) NA_real_ else max(values, na.rm = TRUE)
  }, numeric(1))
  result
}

fire_context_clean_wind <- function(raw) {
  stopifnot(all(c("DATE", "REPORT_TYPE", "WND") %in% names(raw)))
  x <- raw[raw$REPORT_TYPE %in% "FM-15", ]
  tokens <- strsplit(ifelse(is.na(x$WND), "", x$WND), ",", fixed = TRUE)
  field <- function(i) vapply(tokens, function(z) z[i], character(1))
  direction <- suppressWarnings(as.numeric(field(1)))
  speed <- suppressWarnings(as.numeric(field(4))) / 10
  accepted <- c("0", "1", "4", "5")
  direction_ok <- field(2) %in% accepted & !field(3) %in% c("C", "V") &
    direction %in% 0:360
  speed_ok <- field(5) %in% accepted & is.finite(speed) & speed >= 0 & speed < 999.9
  timestamp <- as.POSIXct(x$DATE, format = "%Y-%m-%dT%H:%M:%S", tz = "UTC")
  wind <- data.frame(
    timestamp = timestamp, from_deg = ifelse(direction_ok, direction %% 360, NA_real_),
    speed_ms = ifelse(speed_ok, speed, NA_real_)
  )
  wind <- wind[!is.na(wind$timestamp), ]
  wind <- wind[order(wind$timestamp, is.na(wind$speed_ms), is.na(wind$from_deg),
                     wind$from_deg, wind$speed_ms), ]
  wind[!duplicated(wind$timestamp), ]
}

fire_context_wind_at <- function(timestamp, wind, max_minutes = 90) {
  if (!length(timestamp)) return(wind[integer(), , drop = FALSE])
  index <- findInterval(as.numeric(timestamp), as.numeric(wind$timestamp))
  index[index == 0L] <- NA_integer_
  matched <- wind[index, , drop = FALSE]
  stale <- !is.na(matched$timestamp) &
    as.numeric(difftime(timestamp, matched$timestamp, units = "mins")) > max_minutes
  matched[stale, ] <- NA
  matched
}

fire_context_screen <- function(fires, station, wind, radius_km, half_angle) {
  geometry <- fire_context_geometry(
    fires$longitude, fires$latitude, station$longitude[[1]], station$latitude[[1]]
  )
  keep <- geometry$distance_km <= radius_km
  result <- fires[keep, , drop = FALSE]
  matched <- fire_context_wind_at(result$timestamp, wind)
  difference <- abs((geometry$bearing[keep] - matched$from_deg + 180) %% 360 - 180)
  usable <- is.finite(difference) & is.finite(matched$speed_ms) &
    matched$speed_ms >= 1 & geometry$distance_km[keep] > 0
  result$distance_km <- geometry$distance_km[keep]
  result$bearing <- geometry$bearing[keep]
  result$wind_time_utc <- matched$timestamp
  result$wind_from_deg <- matched$from_deg
  result$wind_speed_ms <- matched$speed_ms
  result$screen <- ifelse(
    usable, ifelse(difference <= half_angle, "Upwind", "Other bearing"),
    "Wind unavailable or calm/variable"
  )
  result
}
