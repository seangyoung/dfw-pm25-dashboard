# Time parsing, duplicate removal, bounded grouping, and directional screening.
airport <- fire_context_airport()
raw <- data.frame(
  latitude = airport$lat + c(0, 0, .005, .011, 0, 0, 0, 0),
  longitude = airport$lon, acq_date = "2024-02-29",
  acq_time = c("0003", "3", "0040", "0050", "0134", "0060", "0003", "0003"),
  satellite = c("N", "SNPP", "N20", "N", "N", "N", "N", "N"),
  confidence = c("n", "h", "n", "n", "n", "n", "l", "h"),
  instrument = "VIIRS", type = c(rep(0, 7), 2), frp = c(4, 5, 7, 1, 1, 1, 1, 1)
)
clean <- fire_context_clean_detections(raw)
grouped <- fire_context_group_detections(clean$detections)
stopifnot(clean$duplicates == 1L, nrow(clean$detections) == 4L,
  format(clean$detections$timestamp[1], "%H:%M", tz = "UTC") == "00:03",
  clean$detections$confidence[1] == "h", nrow(grouped) == 3L,
  identical(unname(grouped$detections), c(2L, 1L, 1L)),
  grouped$max_frp_mw[1] == 7, grouped$satellites[1] == "NOAA-20, S-NPP",
  nrow(fire_context_group_detections(clean$detections[FALSE, ])) == 0L)
wind <- fire_context_clean_wind(data.frame(
  DATE = paste0("2024-02-29T", c("00:00", "00:00", "01:00", "02:00", "03:00", "04:00"), ":00"),
  REPORT_TYPE = c(rep("FM-15", 5), "FM-16"),
  WND = c("350,1,N,0030,1", "999,9,V,0030,1", "999,9,V,0040,1",
    "180,1,N,0050,1", "360,1,N,0100,7", "010,1,N,0030,1")
))
stopifnot(nrow(wind) == 4L, wind$from_deg[1] == 350, wind$speed_ms[1] == 3,
  is.na(wind$from_deg[2]), is.na(wind$speed_ms[4]))
times <- wind$timestamp[1] + c(-1, 30, 60, 130, 280) * 60
probe <- grouped[rep(1, length(times)), ]
probe$timestamp <- times
station <- data.frame(latitude = airport$lat - 0.1, longitude = airport$lon)
screen <- fire_context_screen(probe, station, wind, 20, 30)
stopifnot(identical(screen$screen, c(
  "Wind unavailable or calm/variable", "Upwind", "Wind unavailable or calm/variable",
  "Other bearing", "Wind unavailable or calm/variable"
)))
stopifnot(nrow(fire_context_screen(probe[FALSE, ], station, wind, 20, 30)) == 0L,
  is.na(fire_context_wind_at(wind$timestamp[4] + 5460, wind)$timestamp))

context_path <- file.path(root, "tceq_pm25_dashboard", "fire_context.rds")
if (file.exists(context_path)) {
  context <- readRDS(context_path)
  index <- readRDS(file.path(root, "tceq_pm25_dashboard", "deploy_cache", "station_index.rds"))
  stations <- index[index$aqs_site_id %in% c("48_113_0069", "48_113_0312"), ]
  calls <- 0L
  active <- shiny::reactiveVal(FALSE)
  shiny::testServer(fire_context_server, args = list(
    active = active, stations = stations,
    load_bundle = function(site) readRDS(file.path(
      root, "tceq_pm25_dashboard", "deploy_cache",
      stations$site_cache_file[match(site, stations$aqs_site_id)]
    )),
    load_context = function() {
      calls <<- calls + 1L
      context
    }
  ), {
    session$setInputs(site = "48_113_0069", dates = as.Date(c("2024-02-26", "2024-03-03")),
      radius = "150", angle = "45")
    stopifnot(inherits(tryCatch(selection(), error = identity), "shiny.silent.error"),
      calls == 0L)
    active(TRUE)
    x <- selection()
    stopifnot(length(x$timestamps) == 168L, nrow(x$fires) > 0L, any(is.finite(x$pm25)))
    session$flushReact()
    stopifnot(nzchar(output$map), nzchar(output$timeline))
    session$setInputs(dates = as.Date(c("2024-03-10", "2024-03-10")), radius = "50")
    stopifnot(length(selection()$timestamps) == 23L)
    session$setInputs(dates = as.Date(c("2024-03-01", "2024-03-15")))
    stopifnot(inherits(tryCatch(selection(), error = identity), "validation"))
  })
}
