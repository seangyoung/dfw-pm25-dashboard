# Deterministic unit checks for the TCEQ DFW PM2.5 dashboard data layer.

site_fixture <- paste(
  "<html><body><h1>Test Site C999 Site Photographs</h1><ul>",
  "<li>EPA site number: 48-439-0999</li><li>State: Texas</li>",
  "<li>County: Tarrant</li><li>City: Fort Worth</li>",
  "<li>Address: 1 Test Street</li>",
  "<li>Latitude: 32 degrees North (+32.750000 degrees)</li>",
  "<li>Longitude: 97 degrees West (-97.250000 degrees)</li>",
  "<li>Elevation: 100 m</li>",
  "<li>Real-time monitoring since: Monday, January 1, 2001</li>",
  "<li>Current status: Active</li></ul></body></html>"
)
parsed_site <- tceq_parse_site_metadata(site_fixture, 999L, "48_439_0999")
stopifnot(
  nrow(parsed_site) == 1L,
  parsed_site$latitude == 32.75,
  parsed_site$longitude == -97.25,
  isTRUE(parsed_site$active)
)

raw_composite_test <- tibble::tibble(
  aqs_site_id = "48_439_1053",
  site_name = "California Parkway North",
  date = as.Date("2024-01-01"),
  hour = c(0L, 0L, 0L, 1L, 1L, 2L),
  hour_lstd = sprintf("%02d:00", c(0L, 0L, 0L, 1L, 1L, 2L)),
  pm25_raw = c("10", "14", "100", "20", "24", "NEG"),
  pm25_ug_m3 = c(10, 14, 100, 20, 24, NA),
  value_flag = c(NA, NA, NA, NA, NA, "NEG"),
  poc = c(2L, 2L, 3L, 2L, 3L, 2L),
  source_file = "test.csv",
  report_block = c(1L, 2L, 3L, 1L, 2L, 1L),
  parameter_code = "88101",
  regulatory_qa = c(TRUE, TRUE, FALSE, FALSE, FALSE, FALSE)
)
composite_test <- tceq_build_hourly_composite(raw_composite_test)
stopifnot(
  composite_test$composite_pm25_ug_m3[composite_test$hour == 0L] == 12,
  composite_test$contributing_records[composite_test$hour == 0L] == 2L,
  !composite_test$qa_fallback[composite_test$hour == 0L],
  composite_test$composite_pm25_ug_m3[composite_test$hour == 1L] == 22,
  composite_test$qa_fallback[composite_test$hour == 1L],
  is.na(composite_test$composite_pm25_ug_m3[composite_test$hour == 2L]),
  composite_test$value_flag_summary[composite_test$hour == 2L] == "NEG"
)

# Parameter 88101 is the primary site-hour measurement. Parameter 88502 is used
# only when the primary parameter has no finite value for that site-hour.
parameter_fallback_test <- raw_composite_test[0, ] |>
  dplyr::bind_rows(tibble::tibble(
    aqs_site_id = "48_439_1053",
    site_name = "California Parkway North",
    date = as.Date("2024-01-02"),
    hour = c(0L, 0L, 1L),
    hour_lstd = c("00:00", "00:00", "01:00"),
    pm25_raw = c("10", "100", "20"),
    pm25_ug_m3 = c(10, 100, 20),
    value_flag = NA_character_,
    poc = c(1L, 3L, 3L),
    source_file = c("primary.csv", "acceptable.csv", "acceptable.csv"),
    report_block = 1L,
    parameter_code = c("88101", "88502", "88502"),
    regulatory_qa = c(TRUE, NA, NA)
  ))
parameter_composite <- tceq_build_hourly_composite(parameter_fallback_test)
stopifnot(
  parameter_composite$composite_pm25_ug_m3[parameter_composite$hour == 0L] == 10,
  parameter_composite$selected_parameter_code[parameter_composite$hour == 0L] == "88101",
  !parameter_composite$parameter_fallback[parameter_composite$hour == 0L],
  parameter_composite$composite_pm25_ug_m3[parameter_composite$hour == 1L] == 20,
  parameter_composite$selected_parameter_code[parameter_composite$hour == 1L] == "88502",
  parameter_composite$parameter_fallback[parameter_composite$hour == 1L],
  parameter_composite$qa_status_unavailable[parameter_composite$hour == 1L],
  !parameter_composite$qa_fallback[parameter_composite$hour == 1L]
)

# Supplemental TCEQ measurements retain parameter-specific units and QA
# preference. Negative pollutant values are flags, while below-freezing
# temperature values remain valid before conversion from Fahrenheit to Celsius.
supplemental_clean_gas <- tceq_clean_supplemental_measurement(
  c("12", "-1", "QAS"), "42602"
)
supplemental_clean_co <- tceq_clean_supplemental_measurement(
  c("0.8", "-0.1", "101"), "42101"
)
supplemental_clean_pm10_lc <- tceq_clean_supplemental_measurement(
  c("42", "-1", "QAS"), "85101"
)
supplemental_clean_temperature <- tceq_clean_supplemental_measurement(
  c("32", "-4"), "62101"
)
supplemental_temperature_sd <- tceq_clean_supplemental_measurement(
  "9", "62101", temperature_difference = TRUE
)
supplemental_out_of_range <- dplyr::bind_rows(
  tceq_clean_supplemental_measurement(c("-40", "141"), "62101"),
  tceq_clean_supplemental_measurement("101", "62201")
)
stopifnot(nrow(load_tceq_dfw_supplemental(tempdir(), character())) == 0L)
stopifnot(
  supplemental_clean_gas$normalized_value[1] == 12,
  is.na(supplemental_clean_gas$normalized_value[2]),
  supplemental_clean_gas$flag[2] == "NEG",
  supplemental_clean_gas$flag[3] == "QAS",
  supplemental_clean_co$normalized_value[1] == 0.8,
  supplemental_clean_co$flag[2] == "NEG",
  supplemental_clean_co$flag[3] == "OUT_OF_RANGE",
  supplemental_clean_pm10_lc$normalized_value[1] == 42,
  supplemental_clean_pm10_lc$flag[2] == "NEG",
  supplemental_clean_pm10_lc$flag[3] == "QAS",
  supplemental_clean_temperature$normalized_value[1] == 0,
  abs(supplemental_clean_temperature$normalized_value[2] + 20) < 1e-8,
  supplemental_temperature_sd$normalized_value == 5,
  all(is.na(supplemental_out_of_range$normalized_value)),
  all(supplemental_out_of_range$flag == "OUT_OF_RANGE")
)
supplemental_pm10_raw_test <- tibble::tibble(
  aqs_site_id = "48_113_9999", site_name = "PM10 priority test",
  date = as.Date("2024-01-01"), hour = c(0L, 0L, 1L, 1L),
  hour_lstd = c("00:00", "00:00", "01:00", "01:00"),
  datetime_lstd = tceq_lstd_datetime(
    as.Date("2024-01-01"), c(0L, 0L, 1L, 1L)
  ),
  parameter_code = c("81102", "85101", "81102", "85101"),
  measurement_value = c(30, 40, NA, 42),
  value_flag = c(NA, NA, "QAS", NA),
  regulatory_qa = c(FALSE, TRUE, FALSE, TRUE)
)
supplemental_pm10_hourly_test <- tceq_build_supplemental_hourly(
  supplemental_pm10_raw_test
)
stopifnot(
  supplemental_pm10_hourly_test$composite_pm10_ug_m3[1] == 30,
  supplemental_pm10_hourly_test$tceq_pm10_parameter_code[1] == "81102",
  supplemental_pm10_hourly_test$tceq_pm10_measurement_basis[1] ==
    "standard_conditions",
  !supplemental_pm10_hourly_test$tceq_pm10_parameter_fallback[1],
  supplemental_pm10_hourly_test$tceq_pm10_qa_fallback[1],
  supplemental_pm10_hourly_test$composite_pm10_ug_m3[2] == 42,
  supplemental_pm10_hourly_test$tceq_pm10_parameter_code[2] == "85101",
  supplemental_pm10_hourly_test$tceq_pm10_measurement_basis[2] ==
    "local_conditions",
  supplemental_pm10_hourly_test$tceq_pm10_parameter_fallback[2],
  !supplemental_pm10_hourly_test$tceq_pm10_qa_fallback[2]
)
supplemental_raw_test <- tibble::tibble(
  aqs_site_id = "48_113_0069", site_name = "Dallas Hinton St.",
  date = as.Date("2024-01-01"), hour = c(0L, 0L, 1L),
  hour_lstd = c("00:00", "00:00", "01:00"),
  datetime_lstd = tceq_lstd_datetime(
    as.Date("2024-01-01"), c(0L, 0L, 1L)
  ),
  parameter_code = c("42602", "42602", "62101"),
  measurement_value = c(10, 100, 20), value_flag = NA_character_,
  regulatory_qa = c(TRUE, FALSE, NA)
)
supplemental_hourly_test <- tceq_build_supplemental_hourly(
  supplemental_raw_test
)
stopifnot(
  supplemental_hourly_test$composite_no2_ppb[
    supplemental_hourly_test$hour == 0L
  ] == 10,
  supplemental_hourly_test$no2_contributing_records[
    supplemental_hourly_test$hour == 0L
  ] == 1L,
  supplemental_hourly_test$composite_temperature_c[
    supplemental_hourly_test$hour == 1L
  ] == 20,
  supplemental_hourly_test$tceq_temperature_qa_status_unavailable[
    supplemental_hourly_test$hour == 1L
  ]
)
supplemental_only_test <- tceq_build_supplemental_only_hourly(
  supplemental_hourly_test
)
empty_pm25_raw <- tibble::tibble(
  aqs_site_id = character(), date = as.Date(character()),
  parameter_code = character(), source_file = character(),
  report_block = integer(), poc = integer(), daily_max_ug_m3 = double(),
  daily_avg_ug_m3 = double(), daily_std_ug_m3 = double(),
  daily_max_flag = character(), daily_avg_flag = character(),
  daily_std_flag = character()
)
supplemental_only_daily <- tceq_build_daily_summary(
  supplemental_only_test, empty_pm25_raw
)
stopifnot(
  nrow(supplemental_only_test) == 2L,
  all(supplemental_only_test$total_records == 0L),
  all(is.na(supplemental_only_test$composite_pm25_ug_m3)),
  all(supplemental_only_test$composite_selection == "missing"),
  supplemental_only_test$composite_no2_ppb[
    supplemental_only_test$hour == 0L
  ] == 10,
  nrow(supplemental_only_daily) == 1L,
  supplemental_only_daily$valid_hours == 0L,
  !supplemental_only_daily$event_eligible,
  nrow(tceq_build_event_index(
    supplemental_only_test, supplemental_only_daily
  )) == 0L
)

make_hourly_test <- function(values, start = "2024-01-01 00:00:00") {
  datetime <- as.POSIXct(start, tz = "UTC") + seq_along(values) * 3600 - 3600
  tibble::tibble(
    aqs_site_id = "test_site",
    site_name = "Test site",
    date = as.Date(datetime, tz = "UTC"),
    hour = as.integer(format(datetime, "%H", tz = "UTC")),
    hour_lstd = format(datetime, "%H:00", tz = "UTC"),
    datetime_lstd = datetime,
    composite_pm25_ug_m3 = values,
    contributing_records = ifelse(is.finite(values), 1L, 0L),
    qa_fallback = FALSE,
    parameter_fallback = FALSE,
    qa_status_unavailable = FALSE,
    total_records = 1L,
    available_records = ifelse(is.finite(values), 1L, 0L),
    has_regulatory_value = is.finite(values),
    value_flag_summary = ifelse(is.finite(values), "", "LST"),
    composite_min_ug_m3 = values,
    composite_max_ug_m3 = values,
    composite_spread_ug_m3 = 0,
    contributor_pocs = "1",
    contributor_sources = "test.csv::1::1",
    selected_parameter_code = ifelse(is.finite(values), "88101", NA_character_),
    composite_selection = ifelse(is.finite(values), "88101_qa_preferred", "missing")
  )
}

spike_hourly <- make_hourly_test(c(rep(36, 5), 35, rep(36, 6), 10, 42))
spikes <- tceq_detect_short_spikes(spike_hourly)
stopifnot(
  nrow(spikes) == 2L,
  identical(spikes$duration_hours, c(5L, 1L)),
  all(spikes$peak_hourly_ug_m3 == c(36, 42))
)

missing_break <- tceq_detect_short_spikes(make_hourly_test(c(40, 40, NA, 40)))
stopifnot(identical(missing_break$duration_hours, c(2L, 1L)))
midnight_spike <- tceq_detect_short_spikes(
  make_hourly_test(c(40, 41, 42), "2024-01-01 22:00:00")
)
stopifnot(nrow(midnight_spike) == 1L, midnight_spike$span_days == 2L)

daily_metric_values <- c(5, 8, 10, 12, 14, 15, 15, 15, 15, 15, 15, 15,
                         15, 15, 15, 15, 15, 16, 18, 20, 22, 24, 25, 30)
daily_metric_test <- pm25_build_computed_daily(make_hourly_test(daily_metric_values))
stopifnot(
  daily_metric_test$computed_daily_max_ug_m3 == max(daily_metric_values),
  daily_metric_test$computed_daily_median_ug_m3 == stats::median(daily_metric_values),
  daily_metric_test$computed_daily_q25_ug_m3 ==
    as.numeric(stats::quantile(daily_metric_values, 0.25)),
  daily_metric_test$computed_daily_q75_ug_m3 ==
    as.numeric(stats::quantile(daily_metric_values, 0.75)),
  daily_metric_test$computed_daily_iqr_ug_m3 == stats::IQR(daily_metric_values)
)

make_daily_test <- function(maximum, median, iqr, valid = rep(24L, length(maximum)),
                            start = as.Date("2024-01-01")) {
  dates <- start + seq_along(maximum) - 1L
  daily <- tibble::tibble(
    aqs_site_id = "test_site", date = dates, valid_hours = valid,
    represented_hours = 24L, computed_daily_max_ug_m3 = maximum,
    computed_daily_avg_ug_m3 = median,
    computed_daily_median_ug_m3 = median,
    computed_daily_q25_ug_m3 = median - iqr / 2,
    computed_daily_q75_ug_m3 = median + iqr / 2,
    computed_daily_iqr_ug_m3 = iqr,
    computed_daily_std_ug_m3 = 1,
    qa_fallback_hours = 0L, parameter_fallback_hours = 0L,
    contributing_records = valid,
    event_eligible = valid >= 18L
  )
  hourly <- purrr::map2_dfr(dates, median, function(date, value) {
    make_hourly_test(rep(value, 24), paste(date, "00:00:00"))
  })
  list(daily = daily, hourly = hourly)
}

bridged <- make_daily_test(c(25, 18, 31), c(15, 10, 16), c(10, 5, 11))
bridged_events <- tceq_detect_multiday_events(bridged$daily, bridged$hourly)
stopifnot(
  nrow(bridged_events) == 1L,
  bridged_events$span_days == 3L,
  bridged_events$trough_dates == "2024-01-02"
)

two_troughs <- make_daily_test(
  c(25, 18, 19, 31), c(15, 10, 11, 16), c(10, 5, 6, 11)
)
stopifnot(nrow(tceq_detect_multiday_events(two_troughs$daily, two_troughs$hourly)) == 0L)
incomplete_trough <- make_daily_test(
  c(25, 18, 31), c(15, 10, 16), c(10, 5, 11), c(24L, 17L, 24L)
)
stopifnot(nrow(tceq_detect_multiday_events(
  incomplete_trough$daily, incomplete_trough$hourly
)) == 0L)
threshold_equal <- make_daily_test(c(25, 25), c(15, 15), c(10, 10))
stopifnot(nrow(tceq_detect_multiday_events(
  threshold_equal$daily, threshold_equal$hourly
)) == 1L)
below_max <- make_daily_test(c(24.9, 30), c(15, 16), c(10, 11))
below_median <- make_daily_test(c(25, 30), c(14.9, 16), c(10, 11))
below_iqr <- make_daily_test(c(25, 30), c(15, 16), c(9.9, 11))
stopifnot(
  nrow(tceq_detect_multiday_events(below_max$daily, below_max$hourly)) == 0L,
  nrow(tceq_detect_multiday_events(below_median$daily, below_median$hourly)) == 0L,
  nrow(tceq_detect_multiday_events(below_iqr$daily, below_iqr$hourly)) == 0L
)
exact_coverage <- make_daily_test(
  c(30, 31), c(15, 16), c(10, 11), c(18L, 18L)
)
stopifnot(nrow(tceq_detect_multiday_events(
  exact_coverage$daily, exact_coverage$hourly
)) == 1L)

# Cross-sensor reach is network-balanced, so the denser AQMesh network does not
# automatically dominate the primary regional percentage.
regional_reach_fixture <- dplyr::bind_rows(
  tibble::tibble(
    date = as.Date("2024-05-21"), data_source = "TCEQ",
    event_eligible = TRUE, threshold_core = c(TRUE, TRUE, TRUE),
    event_active = TRUE
  ),
  tibble::tibble(
    date = as.Date("2024-05-21"), data_source = "Dallas AQMesh",
    event_eligible = TRUE,
    threshold_core = c(TRUE, FALSE, FALSE, FALSE, FALSE, FALSE),
    event_active = c(TRUE, rep(FALSE, 5))
  )
)
regional_reach_test <- pm25_daily_reach(regional_reach_fixture)
stopifnot(
  nrow(regional_reach_test) == 1L,
  abs(regional_reach_test$balanced_participation_percent - (100 + 100 / 6) / 2) < 1e-8,
  abs(regional_reach_test$raw_affected_percent - 100 * 4 / 9) < 1e-8,
  regional_reach_test$coverage_label == "Both networks"
)

# Direct overlap links do not chain A to C merely because both overlap B.
regional_station_fixture <- tibble::tibble(
  aqs_site_id = c("a", "b", "c"), site_name = c("A", "B", "C"),
  data_source = c("TCEQ", "Dallas AQMesh", "TCEQ"),
  latitude = c(32.7, 32.8, 32.9), longitude = c(-97.1, -97.0, -96.9)
)
regional_event_fixture <- tibble::tibble(
  aqs_site_id = c("a", "b", "c"), event_id = c("e1", "e2", "e3"),
  event_type = "multi_day", data_source = regional_station_fixture$data_source,
  start_date = as.Date(c("2024-01-01", "2024-01-02", "2024-01-04")),
  end_date = as.Date(c("2024-01-03", "2024-01-05", "2024-01-06")),
  core_dates = c(
    "2024-01-01|2024-01-02", "2024-01-02|2024-01-04",
    "2024-01-04|2024-01-05"
  ),
  trough_dates = c("2024-01-03", "2024-01-03", "2024-01-06"),
  peak_hourly_ug_m3 = c(40, 42, 44), peak_daily_max_ug_m3 = c(35, 36, 37),
  max_daily_avg_ug_m3 = c(22, 23, 24), coverage_warning = FALSE,
  min_core_daily_median_ug_m3 = c(15, 16, 17),
  min_core_daily_iqr_ug_m3 = c(10, 11, 12),
  qa_fallback = FALSE, parameter_fallback = FALSE
)
regional_link_test <- pm25_build_regional_event_links(
  regional_event_fixture, regional_station_fixture
)
links_from_a <- regional_link_test[
  regional_link_test$anchor_event_key == "a::e1", , drop = FALSE
]
stopifnot(
  nrow(links_from_a) == 1L,
  links_from_a$other_event_key == "b::e2",
  links_from_a$relationship == "shared_core",
  links_from_a$shared_core_days == 1L
)

# UTC rows remain distinct through a repeated local fall-back hour.
regional_hourly_fixture <- tibble::tibble(
  aqs_site_id = rep("a", 2),
  datetime_utc = as.POSIXct(
    c("2024-11-03 06:00:00", "2024-11-03 07:00:00"), tz = "UTC"
  ),
  composite_pm25_ug_m3 = c(10, 12)
)
regional_hourly_test <- pm25_build_regional_hourly(
  regional_hourly_fixture, regional_station_fixture[1, , drop = FALSE]
)
stopifnot(
  nrow(regional_hourly_test$index$years) == 1L,
  length(regional_hourly_test$shards[["2024"]]$timestamp_utc) == 2L,
  identical(
    as.numeric(regional_hourly_test$shards[["2024"]]$values[, 1]), c(10, 12)
  )
)

# Measurement-wide regional daily caches retain units outside the data table,
# require 18 valid hours for mapping, and preserve valid negative temperatures.
regional_measurement_hourly_fixture <- tibble::tibble(
  aqs_site_id = "a",
  date = as.Date("2024-01-01") + rep(0:1, each = 24),
  composite_pm25_ug_m3 = c(rep(12, 24), rep(18, 17), rep(NA_real_, 7)),
  composite_temperature_c = c(seq(-5, 18, length.out = 24), rep(20, 24))
)
regional_measurement_daily_test <- pm25_build_regional_measurement_daily(
  regional_measurement_hourly_fixture,
  tibble::tibble(data_source = "TCEQ")
)
stopifnot(
  identical(sort(unique(regional_measurement_daily_test$measurement)),
            c("pm25", "temperature")),
  nrow(regional_measurement_daily_test) == 4L,
  !regional_measurement_daily_test$eligible[
    regional_measurement_daily_test$measurement == "pm25" &
      regional_measurement_daily_test$date == as.Date("2024-01-02")
  ],
  min(regional_measurement_daily_test$daily_average[
    regional_measurement_daily_test$measurement == "temperature"
  ]) > -5
)

# IDW requires supported geometry and blends network surfaces by local support.
regional_spatial_fixture <- list(
  grid = tibble::tibble(
    x = 0, y = 0.5, longitude = -97, latitude = 32.75,
    inside_region = TRUE, row = 1L, column = 1L
  ),
  x_values = 0, y_values = 0.5,
  station_ids = c("t1", "t2", "t3", "q1", "q2", "q3"),
  station_network = c(rep("TCEQ", 3), rep("Dallas AQMesh", 3)),
  station_x = c(-1000, 1000, 0, -1200, 1200, 0),
  station_y = c(0, 0, 2000, -200, -200, 2200),
  distances_m = matrix(
    sqrt((c(-1000, 1000, 0, -1200, 1200, 0) - 0)^2 +
      (c(0, 0, 2000, -200, -200, 2200) - 500)^2),
    nrow = 1
  )
)
regional_surface_test <- pm25_interpolate_surface(
  c(t1 = 10, t2 = 20, t3 = 30, q1 = 30, q2 = 40, q3 = 50),
  regional_spatial_fixture
)
stopifnot(
  regional_surface_test$supported,
  is.finite(regional_surface_test$combined),
  regional_surface_test$combined > regional_surface_test$tceq$value,
  regional_surface_test$combined < regional_surface_test$aqmesh$value,
  regional_surface_test$contribution == "Both networks"
)
insufficient_surface <- pm25_interpolate_surface(
  c(t1 = 10, t2 = 20), regional_spatial_fixture, view = "TCEQ"
)
stopifnot(!insufficient_surface$supported, is.na(insufficient_surface$value))
portal_point_fixture <- list(
  point = list(crs = 3083L, x = 0, y = 2000),
  station = tibble::tibble(aqs_site_id = "portal", data_source = "Dallas AQMesh"),
  timestamp_utc = as.POSIXct(c("2024-11-03 06:00:00", "2024-11-03 07:00:00"), tz = "UTC"),
  hourly_pm25 = c(40, 50)
)
portal_window <- as.Date(rep("2024-11-03", 2))
portal_spatial <- pm25_add_portal_spatial_point(
  c(regional_spatial_fixture, list(analysis_crs = 3083L)), portal_point_fixture
)
portal_only_hourly <- pm25_add_portal_hourly(NULL, portal_point_fixture, portal_window)
portal_joined_hourly <- pm25_add_portal_hourly(
  list(
    timestamp_utc = portal_point_fixture$timestamp_utc[2],
    values = matrix(c(20, 30), nrow = 1),
    site_ids = c("q1", "q2"), data_source = rep("Dallas AQMesh", 2)
  ),
  portal_point_fixture, portal_window
)
portal_only_surface <- pm25_interpolate_surface(c(portal = 40), portal_spatial)
portal_combined_surface <- pm25_interpolate_surface(
  portal_joined_hourly$values[2, ], portal_spatial
)
stopifnot(
  identical(portal_only_hourly$timestamp_utc, portal_point_fixture$timestamp_utc),
  identical(as.numeric(portal_only_hourly$values[, "portal"]), c(40, 50)),
  all(is.na(portal_joined_hourly$values[1, c("q1", "q2")])),
  portal_joined_hourly$values[2, "q1"] == 20,
  portal_only_surface$valid_aqmesh == 1L, !portal_only_surface$supported,
  portal_combined_surface$valid_aqmesh == 3L, portal_combined_surface$supported,
  portal_combined_surface$contribution == "AQMesh only",
  portal_combined_surface$value > 25
)
modeled_reach_test <- pm25_surface_modeled_reach(
  list(value = c(25, 30, 24), supported = rep(TRUE, 3)),
  list(value = c(15, 16, 20), supported = rep(TRUE, 3)),
  list(value = c(10, 9, 12), supported = rep(TRUE, 3))
)
stopifnot(abs(modeled_reach_test - 100 / 3) < 1e-8)

validation_daily_fixture <- tibble::tibble(
  aqs_site_id = regional_spatial_fixture$station_ids,
  date = as.Date("2024-07-01"),
  computed_daily_avg_ug_m3 = c(10, 20, 30, 30, 40, 50),
  computed_daily_max_ug_m3 = c(15, 25, 35, 35, 45, 55)
)
validation_station_fixture <- tibble::tibble(
  aqs_site_id = regional_spatial_fixture$station_ids,
  data_source = regional_spatial_fixture$station_network
)
validation_summary_test <- pm25_surface_validation(
  validation_daily_fixture, validation_station_fixture,
  regional_spatial_fixture, daily_frame_limit = 1L
)
stopifnot(
  nrow(validation_summary_test) == 4L,
  all(c("mae", "rmse", "bias", "observations") %in%
    names(validation_summary_test)),
  all(validation_summary_test$observations >= 0L)
)

loader_reads <- new.env(parent = emptyenv())
loader_reads$n <- integer()
bounded_loader <- tceq_dashboard_bundle_loader(
  "unused", max_entries = 2L,
  reader = function(cache_dir, site_id) {
    loader_reads$n[site_id] <- dplyr::coalesce(loader_reads$n[site_id], 0L) + 1L
    list(site_id = site_id)
  }
)
stopifnot(
  bounded_loader("site_a")$site_id == "site_a",
  bounded_loader("site_b")$site_id == "site_b",
  bounded_loader("site_c")$site_id == "site_c",
  bounded_loader("site_b")$site_id == "site_b",
  bounded_loader("site_a")$site_id == "site_a",
  loader_reads$n["site_a"] == 2L,
  loader_reads$n["site_b"] == 1L,
  loader_reads$n["site_c"] == 1L
)

heatmap_test <- tceq_complete_heatmap(
  make_hourly_test(10),
  as.Date("2024-01-01"), as.Date("2024-01-03")
)
stopifnot(nrow(heatmap_test) == 72L, length(unique(heatmap_test$hour)) == 24L)
too_long <- try(tceq_validate_heatmap_range(
  as.Date("2024-01-01"), as.Date("2024-04-01")
), silent = TRUE)
stopifnot(inherits(too_long, "try-error"))

app_server_source <- readLines(
  file.path(find_repo_root(), "R", "tceq_pm25_dashboard_app.R"),
  warn = FALSE
)
app_ui_source <- readLines(
  file.path(find_repo_root(), "tceq_pm25_dashboard", "app.R"),
  warn = FALSE
)
stopifnot(
  any(grepl("World_Light_Gray_Base", app_server_source, fixed = TRUE)),
  any(grepl("World_Light_Gray_Reference", app_server_source, fixed = TRUE)),
  !any(grepl("CartoDB.Positron", app_server_source, fixed = TRUE)),
  any(grepl("pm25-download-csv", app_ui_source, fixed = TRUE)),
  any(grepl("pm25-client-download", app_ui_source, fixed = TRUE)),
  any(grepl("download_regional_grid_request", app_server_source, fixed = TRUE)),
  any(grepl("download_spatial_grid_request", app_server_source, fixed = TRUE)),
  any(grepl("regional_measurement_daily", app_server_source, fixed = TRUE)),
  any(grepl('"Spatial explorer"', app_ui_source, fixed = TRUE)),
  any(grepl('"Site Overview"', app_ui_source, fixed = TRUE)),
  any(grepl('"Trends", value = "trends"', app_ui_source, fixed = TRUE)),
  any(grepl('"PM2.5 Events", value = "events"', app_ui_source, fixed = TRUE)),
  any(grepl("input.site_tabs == 'trends'", app_ui_source, fixed = TRUE)),
  any(grepl('"temperature_unit_control"', app_ui_source, fixed = TRUE)),
  any(grepl('"spatial_temperature_unit"', app_ui_source, fixed = TRUE)),
  any(grepl('"regional_overlap_panel"', app_ui_source, fixed = TRUE)),
  any(grepl("palettes.disagreement", app_ui_source, fixed = TRUE)) ||
    any(grepl("disagreement:", app_ui_source, fixed = TRUE)),
  any(grepl("pm25_only = TRUE", app_server_source, fixed = TRUE)),
  any(grepl("daily_minimum", app_server_source, fixed = TRUE)),
  !any(grepl('"regional_layer"', app_ui_source, fixed = TRUE)),
  !any(grepl('"spatial_layer"', app_ui_source, fixed = TRUE)),
  !any(grepl('"Map layer"', app_ui_source, fixed = TRUE)),
  any(grepl("pm25-map-sync", app_ui_source, fixed = TRUE)),
  any(grepl("map.on('moveend'", app_ui_source, fixed = TRUE)),
  !any(grepl("pm25-start-animation", app_ui_source, fixed = TRUE)),
  any(grepl('"Generate animation"', app_ui_source, fixed = TRUE)),
  !any(grepl('"Generate & play animation"', app_ui_source, fixed = TRUE)),
  any(grepl("readr::format_csv", app_server_source, fixed = TRUE))
)
public_build_script <- file.path(find_repo_root(), "scripts", "build_shinylive.R")
if (file.exists(public_build_script)) {
  build_source <- readLines(public_build_script, warn = FALSE)
  stopifnot(
    file.exists(file.path(find_repo_root(), "deployment", "startup.css")),
    file.exists(file.path(find_repo_root(), "deployment", "startup.js")),
    any(grepl('fetch("./app.json?v=%s")', build_source, fixed = TRUE)),
    any(grepl("versioned_assets", build_source, fixed = TRUE))
  )
}

# Server-level checks use compact in-memory site bundles; no external cache or
# live TCEQ request is required by the project test suite.
source(file.path(find_repo_root(), "R", "tceq_pm25_dashboard_app.R"))
fahrenheit_info <- tceq_dashboard_measurement_info("temperature", "F")
stopifnot(
  fahrenheit_info$unit == "°F",
  fahrenheit_info$fixed_min == 14,
  fahrenheit_info$fixed_max == 113,
  identical(tceq_dashboard_temperature_unit("invalid"), "C"),
  identical(tceq_dashboard_convert_temperature(c(0, 25), "F"), c(32, 77))
)
stopifnot(
  identical(
    tceq_dashboard_regional_frame_labels(as.Date("2024-07-01"), "daily_avg"),
    "Date: 2024-07-01"
  ),
  identical(
    tceq_dashboard_regional_frame_labels(
      as.POSIXct("2024-07-01 18:00:00", tz = "UTC"), "hourly"
    ),
    c("Central: 2024-07-01 13:00 CDT", "UTC: 2024-07-01 18:00 UTC")
  )
)
measurement_catalog <- tceq_dashboard_measurement_catalog()
stopifnot(identical(
  measurement_catalog$key,
  c(
    "pm25", "pm10", "no2", "o3", "so2", "co", "tvoc",
    "temperature", "humidity"
  )
))
tceq_supplemental_display <- tceq_dashboard_measurement_hourly(
  list(
    metadata = tibble::tibble(data_source = "TCEQ"),
    hourly = supplemental_hourly_test
  ),
  "no2"
)
stopifnot(
  tceq_supplemental_display$composite_selection[
    tceq_supplemental_display$hour == 0L
  ] == "tceq_regulatory_qa_preferred"
)
window_bounds <- as.Date(c("2024-01-01", "2024-06-30"))
latest_30 <- tceq_dashboard_window_dates(
  window_bounds[1], window_bounds[2], 30L, window_bounds[2]
)
stopifnot(
  identical(latest_30, as.Date(c("2024-06-01", "2024-06-30"))),
  identical(
    tceq_dashboard_shift_dates(latest_30, window_bounds[1], window_bounds[2], -1L),
    as.Date(c("2024-05-02", "2024-05-31"))
  ),
  identical(
    tceq_dashboard_shift_dates(
      as.Date(c("2024-01-01", "2024-01-30")),
      window_bounds[1], window_bounds[2], -1L
    ),
    as.Date(c("2024-01-01", "2024-01-30"))
  ),
  identical(
    tceq_dashboard_window_dates(
      as.Date("2024-01-01"), as.Date("2024-01-10"), 30L,
      as.Date("2024-01-10")
    ),
    as.Date(c("2024-01-01", "2024-01-10"))
  )
)
server_hourly_a <- make_hourly_test(c(40, 41, rep(10, 46)))
server_hourly_b <- make_hourly_test(rep(12, 48))
server_hourly_b$composite_pm10_ug_m3 <- seq(20, 67)
server_hourly_b$pm10_flag_summary <- ""
server_hourly_b$pm10_contributing_records <- 1L
server_hourly_b$composite_no2_ppb <- seq(5, 52)
server_hourly_b$no2_flag_summary <- ""
server_hourly_b$no2_contributing_records <- 1L
server_hourly_b$composite_o3_ppb <- seq(10, 57)
server_hourly_b$o3_flag_summary <- ""
server_hourly_b$o3_contributing_records <- 1L
server_hourly_b$composite_so2_ppb <- seq(2, 49)
server_hourly_b$so2_flag_summary <- ""
server_hourly_b$so2_contributing_records <- 1L
server_hourly_b$composite_co_ppm <- seq(0.1, 1.04, length.out = 48)
server_hourly_b$co_flag_summary <- ""
server_hourly_b$co_contributing_records <- 1L
server_hourly_b$composite_tvoc_ppb <- seq(1, 48)
server_hourly_b$tvoc_flag_summary <- ""
server_hourly_b$tvoc_contributing_records <- 1L
server_hourly_b$composite_temperature_c <- rep(25, 48)
server_hourly_b$temperature_flag_summary <- ""
server_hourly_b$temperature_contributing_records <- 1L
server_hourly_b$composite_relative_humidity_percent <- rep(50, 48)
server_hourly_b$humidity_flag_summary <- ""
server_hourly_b$humidity_contributing_records <- 1L
server_hourly_b$composite_pm10_ug_m3[1:24] <- NA_real_
make_server_bundle <- function(site_id, hourly) {
  hourly$aqs_site_id <- site_id
  daily <- hourly |>
    dplyr::group_by(.data$aqs_site_id, .data$date) |>
    dplyr::summarise(
      valid_hours = sum(is.finite(.data$composite_pm25_ug_m3)),
      represented_hours = dplyr::n(),
      computed_daily_max_ug_m3 = max(.data$composite_pm25_ug_m3),
      computed_daily_avg_ug_m3 = mean(.data$composite_pm25_ug_m3),
      computed_daily_median_ug_m3 = stats::median(.data$composite_pm25_ug_m3),
      computed_daily_q25_ug_m3 = stats::quantile(.data$composite_pm25_ug_m3, 0.25),
      computed_daily_q75_ug_m3 = stats::quantile(.data$composite_pm25_ug_m3, 0.75),
      computed_daily_iqr_ug_m3 = stats::IQR(.data$composite_pm25_ug_m3),
      computed_daily_std_ug_m3 = stats::sd(.data$composite_pm25_ug_m3),
      qa_fallback_hours = 0L, contributing_records = dplyr::n(),
      event_eligible = TRUE, .groups = "drop"
    )
  raw <- hourly |>
    dplyr::transmute(
      aqs_site_id = .data$aqs_site_id, date = .data$date, hour = .data$hour,
      datetime_lstd = .data$datetime_lstd, pm25_ug_m3 = .data$composite_pm25_ug_m3,
      pm25_raw = as.character(.data$composite_pm25_ug_m3), value_flag = NA_character_,
      source_file = "cams_0001_2024-01_pm25.csv", report_block = 1L, poc = 1L,
      regulatory_qa = TRUE,
      parameter_code = "88101", parameter_name = "PM-2.5 (Local Conditions)",
      raw_series_key = tceq_raw_series_key(.data$source_file, .data$report_block, .data$poc)
    )
  list(
    hourly = hourly, daily = daily, raw_hourly = raw,
    events = tceq_build_event_index(hourly, daily)
  )
}
server_bundles <- list(
  site_a = make_server_bundle("site_a", server_hourly_a),
  site_b = make_server_bundle("site_b", server_hourly_b)
)
stopifnot(identical(
  tceq_dashboard_date_bounds(server_bundles$site_b, "pm10"),
  as.Date(c("2024-01-02", "2024-01-02"))
))
server_stations <- tibble::tibble(
  aqs_site_id = c("site_a", "site_b"), site_name = c("A site", "B site"),
  active = c(TRUE, TRUE), last_date = as.Date(c("2024-01-02", "2024-01-02")),
  first_date = as.Date(c("2024-01-01", "2024-01-01")),
  cams_id = c(1L, 2L), city = "Test", county = "Test",
  latitude = c(32.7, 32.8), longitude = c(-97.3, -97.2),
  data_source = c("TCEQ", "Dallas AQMesh"),
  network_label = c("TCEQ", "City of Dallas AQMesh"),
  source_station_id = c("site_a", "Dallas location 1"),
  time_label = c("LST", "local time"), valid_hours = c(48L, 48L)
)
server_events <- dplyr::bind_rows(
  server_bundles$site_a$events, server_bundles$site_b$events
)
shiny::testServer(
  tceq_dashboard_server(
    server_stations, server_events,
    load_bundle = function(site_id) server_bundles[[site_id]]
  ),
  {
    stopifnot(selected_site() == "site_a")
    session$setInputs(data_source = "Dallas AQMesh")
    session$flushReact()
    stopifnot(selected_site() == "site_b", nrow(available_stations()) == 1L)
    session$setInputs(data_source = "Combined")
    session$flushReact()
    stopifnot(nrow(available_stations()) == 2L)
    session$setInputs(site = "site_b")
    session$flushReact()
    stopifnot(
      selected_site() == "site_b", nrow(filtered_hourly()) == 48L,
      identical(supported_measurements()$key, measurement_catalog$key)
    )
    session$setInputs(measurement = "pm10")
    session$flushReact()
    stopifnot(
      selected_measurement() == "pm10",
      measurement_info()$unit == "µg/m³",
      nrow(measurement_daily()) == 2L,
      max(filtered_measurement_hourly()$display_value) == 67
    )
    session$setInputs(measurement = "temperature", temperature_unit = "F")
    session$flushReact()
    stopifnot(
      selected_measurement() == "temperature",
      measurement_info()$unit == "°F",
      all(measurement_hourly()$display_value == 77),
      all(measurement_daily()$daily_minimum == 77)
    )
    session$setInputs(dashboard_tabs = "events")
    session$flushReact()
    stopifnot(
      selected_measurement() == "pm25",
      nrow(available_stations()) == 2L
    )
    session$setInputs(dashboard_tabs = "site_overview", site_tabs = "overview")
    session$flushReact()
    session$setInputs(site_map_marker_click = list(id = "site_a"))
    session$flushReact()
    stopifnot(
      selected_site() == "site_a", nrow(site_events()) == 1L,
      selected_measurement() == "pm25"
    )
    session$setInputs(event_type = "multi_day")
    session$flushReact()
    stopifnot(nrow(site_events()) == 0L)
    session$setInputs(event_type = "short_spike", date_range = as.Date(c(
      "2024-01-01", "2024-01-01"
    )))
    session$flushReact()
    stopifnot(nrow(filtered_hourly()) == 24L, !is.null(selected_event()))
    raw_key <- server_bundles$site_a$raw_hourly$raw_series_key[1]
    session$setInputs(raw_series = raw_key)
    session$flushReact()
    stopifnot(identical(input$raw_series, raw_key))
    session$flushReact()
    stopifnot(identical(input$raw_series, raw_key))
  }
)

# Regional server logic stays lazy and preserves direct anchor-event comparison.
regional_anchor_event <- server_bundles$site_a$events[1, , drop = FALSE] |>
  dplyr::mutate(
    event_id = "MULTI_site_a_20240101",
    event_type = "multi_day",
    start_date = as.Date("2024-01-01"), end_date = as.Date("2024-01-02"),
    span_days = 2L, duration_hours = 48,
    core_dates = "2024-01-01|2024-01-02", trough_dates = ""
  )
regional_single_site_event <- regional_anchor_event |>
  dplyr::mutate(
    aqs_site_id = "site_b", event_id = "MULTI_site_b_20240201",
    start_date = as.Date("2024-02-01"), end_date = as.Date("2024-02-02"),
    core_dates = "2024-02-01|2024-02-02"
  )
regional_server_events <- dplyr::bind_rows(
  server_events, regional_anchor_event, regional_single_site_event
)
regional_server_stations <- dplyr::bind_rows(
  server_stations,
  tibble::tibble(
    aqs_site_id = "site_c", site_name = "C missing site", active = TRUE,
    last_date = as.Date("2024-01-02"), first_date = as.Date("2024-01-01"),
    cams_id = 3L, city = "Test", county = "Test", latitude = 32.9,
    longitude = -97.1, data_source = "TCEQ", network_label = "TCEQ",
    source_station_id = "site_c", time_label = "LST", valid_hours = 0L
  )
)
stopifnot(
  identical(
    tceq_dashboard_pm25_sites(regional_server_stations)$aqs_site_id,
    c("site_a", "site_b")
  ),
  identical(
    tceq_dashboard_regional_marker_radius(
      c("TCEQ", "TCEQ", "Dallas AQMesh", "Dallas AQMesh"),
      c(10, NA, 10, NA)
    ),
    c(7, 4.55, 4, 2.6)
  )
)
regional_server_daily <- dplyr::bind_rows(
  tibble::tibble(
    aqs_site_id = "site_a", date = as.Date(c("2024-01-01", "2024-01-02")),
    data_source = "TCEQ", valid_hours = 24L,
    computed_daily_max_ug_m3 = c(42, 38),
    computed_daily_avg_ug_m3 = c(24, 22),
    computed_daily_median_ug_m3 = c(18, 17),
    computed_daily_iqr_ug_m3 = c(12, 11), qa_fallback_hours = 0L,
    parameter_fallback_hours = 0L, event_eligible = TRUE,
    threshold_core = TRUE, event_active = TRUE, event_core = TRUE,
    event_trough = FALSE
  ),
  tibble::tibble(
    aqs_site_id = "site_b", date = as.Date(c("2024-01-01", "2024-01-02")),
    data_source = "Dallas AQMesh", valid_hours = 24L,
    computed_daily_max_ug_m3 = c(20, 18),
    computed_daily_avg_ug_m3 = c(12, 11),
    computed_daily_median_ug_m3 = c(12, 11),
    computed_daily_iqr_ug_m3 = c(5, 4), qa_fallback_hours = 0L,
    parameter_fallback_hours = 0L, event_eligible = TRUE,
    threshold_core = FALSE, event_active = FALSE, event_core = FALSE,
    event_trough = FALSE
  ),
  tibble::tibble(
    aqs_site_id = "site_c", date = as.Date("2024-01-01"),
    data_source = "TCEQ", valid_hours = 5L,
    computed_daily_max_ug_m3 = 12, computed_daily_avg_ug_m3 = 8,
    computed_daily_median_ug_m3 = 7, computed_daily_iqr_ug_m3 = 3,
    qa_fallback_hours = 0L, parameter_fallback_hours = 0L,
    event_eligible = FALSE, threshold_core = FALSE, event_active = FALSE,
    event_core = FALSE, event_trough = FALSE
  )
)
regional_server_reach <- pm25_daily_reach(regional_server_daily)
regional_server_measurements <- dplyr::bind_rows(
  regional_server_daily |>
    dplyr::transmute(
      .data$aqs_site_id, .data$date, .data$data_source,
      measurement = "pm25", .data$valid_hours,
      daily_average = .data$computed_daily_avg_ug_m3,
      daily_maximum = .data$computed_daily_max_ug_m3,
      eligible = .data$event_eligible
    ),
  tibble::tibble(
    aqs_site_id = c("site_a", "site_b"),
    date = as.Date("2024-01-01"),
    data_source = c("TCEQ", "Dallas AQMesh"),
    measurement = "temperature", valid_hours = 24L,
    daily_average = c(12, 14), daily_maximum = c(18, 20), eligible = TRUE
  )
)
regional_server_links <- tibble::tibble(
  anchor_event_key = "site_a::MULTI_site_a_20240101",
  relationship = "shared_core", other_data_source = "Dallas AQMesh",
  other_site_name = "B site", other_site_id = "site_b", other_event_id = "b-event",
  other_start_date = as.Date("2024-01-02"), other_end_date = as.Date("2024-01-03"),
  shared_core_dates = "2024-01-02", shared_core_days = 1L,
  span_overlap_days = 1L, start_lag_days = 1L, distance_km = 12,
  peak_hourly_ug_m3 = 40, peak_daily_max_ug_m3 = 35,
  max_daily_avg_ug_m3 = 22, coverage_warning = "", qa_fallback = FALSE,
  min_core_daily_median_ug_m3 = 16, min_core_daily_iqr_ug_m3 = 11,
  parameter_fallback = FALSE
)
regional_loader <- function(name) switch(
  name,
  daily = regional_server_daily,
  reach = regional_server_reach,
  links = regional_server_links,
  measurement_daily = regional_server_measurements,
  spatial = regional_spatial_fixture,
  NULL
)
shiny::testServer(
  tceq_dashboard_server(
    regional_server_stations, regional_server_events,
    load_bundle = function(site_id) server_bundles[[site_id]],
    load_regional = regional_loader, regional_available = TRUE
  ),
  {
    session$setInputs(
      dashboard_tabs = "events",
      event_tabs = "regional",
      regional_anchor = "site_a::MULTI_site_a_20240101",
      regional_dates = as.Date(c("2024-01-01", "2024-01-02")),
      regional_event_network = "All", regional_event_min_days = "2",
      regional_event_min_sites = "2",
      regional_metric = "daily_avg", regional_map_view = "Combined",
      regional_compare = FALSE
    )
    session$flushReact()
    stopifnot(
      regional_anchor()$event_id == "MULTI_site_a_20240101",
      nrow(regional_window_daily()) == 5L,
      nrow(regional_window_reach()) == 2L,
      nrow(regional_anchor_links()) == 1L,
      regional_anchor_links()$relationship == "shared_core",
      nrow(regional_filtered_events()) == 1L,
      regional_filtered_events()$aligned_sites == 2L,
      regional_frame_index() == 1L,
      !any(grepl(
        "C missing site", as.character(regional_alignment_data()$site_label),
        fixed = TRUE
      ))
    )
    session$setInputs(
      regional_event_min_sites = "1",
      regional_anchor = "site_b::MULTI_site_b_20240201"
    )
    session$flushReact()
    stopifnot(nrow(regional_anchor_links()) == 0L)
    session$setInputs(
      event_tabs = "maps",
      regional_map_event = "site_a::MULTI_site_a_20240101",
      regional_generate = 1L
    )
    session$flushReact()
    fixed_scale_payload <- regional_surface_payload(
      regional_surface(), "Combined", "regional_surface_map",
      tceq_dashboard_regional_frame_labels(
        regional_frame_sequence()[[regional_frame_index()]], input$regional_metric
      )
    )
    stopifnot(
      identical(rv$regional_animation$key, regional_surface_key()),
      length(rv$regional_animation$frames) == 2L,
      fixed_scale_payload$upper == 30,
      identical(fixed_scale_payload$palette, "concentration"),
      identical(fixed_scale_payload$legend$high, "30+"),
      identical(fixed_scale_payload$legend$frame, "Date: 2024-01-01")
    )
    disagreement_payload <- regional_surface_payload(
      regional_surface(), "Disagreement", "regional_surface_map",
      "Date: 2024-01-01"
    )
    stopifnot(identical(disagreement_payload$palette, "disagreement"))
    download <- session$.__enclos_env__$private$file_generators$get(
      session$ns("download_regional_grid")
    )
    download_path <- session$.__enclos_env__$private$renderFile(
      "download_regional_grid", download
    )
    downloaded_grid <- readr::read_csv(download_path, show_col_types = FALSE)
    stopifnot(
      basename(download_path) ==
        "dfw_pm25_grid_Combined_2024-01-01.csv",
      nrow(downloaded_grid) == 1L,
      downloaded_grid$inside_region,
      downloaded_grid$metric == "daily_avg",
      downloaded_grid$surface_view == "Combined"
    )
    session$setInputs(download_regional_grid_request = 1L)
    session$flushReact()

    session$setInputs(
      dashboard_tabs = "spatial", spatial_measurement = "temperature",
      spatial_metric = "daily_avg", spatial_map_view = "Combined",
      spatial_adaptive = FALSE,
      spatial_compare = FALSE, spatial_speed = "1000",
      spatial_temperature_unit = "C",
      spatial_dates = as.Date(c("2024-01-01", "2024-01-01"))
    )
    session$flushReact()
    spatial_payload <- spatial_surface_payload(
      spatial_surface(), "Combined", "spatial_surface_map", "Date: 2024-01-01"
    )
    stopifnot(
      spatial_frame_index() == 1L,
      spatial_payload$lower == -10,
      spatial_payload$upper == 45,
      identical(spatial_payload$legend$title, "Temperature (°C)")
    )
    session$setInputs(spatial_temperature_unit = "F")
    session$flushReact()
    spatial_payload_f <- spatial_surface_payload(
      spatial_surface(), "Combined", "spatial_surface_map", "Date: 2024-01-01"
    )
    stopifnot(
      spatial_payload_f$lower == 14,
      spatial_payload_f$upper == 113,
      identical(spatial_payload_f$legend$title, "Temperature (°F)"),
      identical(spatial_payload_f$palette, "concentration")
    )
    spatial_disagreement_payload <- spatial_surface_payload(
      spatial_surface(), "Disagreement", "spatial_surface_map",
      "Date: 2024-01-01"
    )
    stopifnot(identical(
      spatial_disagreement_payload$palette, "disagreement"
    ))
  }
)
