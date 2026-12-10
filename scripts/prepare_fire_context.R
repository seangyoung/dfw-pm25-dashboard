#!/usr/bin/env Rscript

script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
root <- dirname(dirname(normalizePath(script)))
source(file.path(root, "R", "fire_wind.R"))
source(file.path(root, "R", "utils.R"))
require_packages(c("curl", "digest", "jsonlite", "readr"))

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 3L) {
  stop("Usage: Rscript --vanilla scripts/prepare_fire_context.R FIRMS_DIR NOAA_CACHE_DIR OUTPUT_RDS")
}
viirs_dir <- normalizePath(args[1], mustWork = TRUE)
dir.create(args[2], recursive = TRUE, showWarnings = FALSE)
wind_dir <- normalizePath(args[2], mustWork = TRUE)
output <- args[3]
years <- 2023:2024
airport <- fire_context_airport()

fire_files <- file.path(viirs_dir, sprintf("VIIRS_SNPP_SP_Texas_%d.csv.gz", years))
if (!all(file.exists(c(fire_files, paste0(fire_files, ".metadata.json"))))) {
  stop("2023 and 2024 FIRMS files and their metadata are required.")
}
read_fires <- function(path, year) {
  meta <- jsonlite::read_json(paste0(path, ".metadata.json"), simplifyVector = TRUE)
  raw <- readr::read_csv(path, show_col_types = FALSE, progress = FALSE)
  if (!identical(meta$source, "VIIRS_SNPP_SP") || meta$year != year ||
      nrow(raw) != meta$row_count || any(format(raw$acq_date, "%Y") != year)) {
    stop("FIRMS file does not match archive metadata: ", basename(path))
  }
  list(raw = raw, metadata = meta)
}
archive <- Map(read_fires, fire_files, years)
firms <- fire_context_clean_detections(
  do.call(rbind, lapply(archive, function(x) x$raw))
)
groups <- fire_context_group_detections(firms$detections)
stopifnot(nrow(groups) > 0L, sum(groups$detections) == nrow(firms$detections))

wind_urls <- sprintf(
  "https://noaa-global-hourly-pds.s3.amazonaws.com/%d/%s.csv", years, airport$station
)
wind_files <- file.path(wind_dir, sprintf("%s_%d.csv", airport$station, years))
read_wind <- function(path, url, year) {
  read_raw <- function(file) {
    raw <- readr::read_csv(
      file, col_types = readr::cols(.default = readr::col_character()),
      col_select = c("STATION", "DATE", "REPORT_TYPE", "WND"), progress = FALSE
    )
    if (!nrow(raw) || !identical(unique(raw$STATION), airport$station) ||
        !identical(unique(substr(raw$DATE, 1, 4)), as.character(year))) {
      stop("Unexpected NOAA station or year in ", basename(file))
    }
    raw
  }
  if (file.exists(path)) return(read_raw(path))
  staging <- tempfile(tmpdir = dirname(path), fileext = ".csv")
  on.exit(unlink(staging), add = TRUE)
  curl::curl_download(url, staging, handle = curl::new_handle(timeout = 90))
  raw <- read_raw(staging)
  if (!file.rename(staging, path)) stop("Could not archive NOAA input: ", path)
  raw
}
wind <- fire_context_clean_wind(
  do.call(rbind, Map(read_wind, wind_files, wind_urls, years))
)
stopifnot(length(unique(format(wind$timestamp, "%Y"))) == length(years))

cache <- list(
  schema_version = 1L,
  # End before the last Central date whose final hours fall in the next UTC year.
  coverage = as.Date(c("2023-01-01", "2024-12-30")),
  groups = groups,
  wind = wind,
  provenance = list(
    fire_source = "NASA FIRMS VIIRS S-NPP standard processing",
    fire_archive = "https://firms.modaps.eosdis.nasa.gov/download/",
    fire_files = stats::setNames(vapply(fire_files, sha256_file, character(1)), basename(fire_files)),
    fire_input_metadata = lapply(archive, function(x) x$metadata),
    screened_input_rows = firms$eligible_rows,
    exact_duplicates_removed = firms$duplicates,
    detection_count = nrow(firms$detections),
    group_count = nrow(groups),
    extent_radius_km = 300,
    grouping_km = 1,
    grouping_minutes = 90,
    wind_source = "NOAA NCEI Global Hourly (ISD), routine METAR (FM-15)",
    wind_documentation = "https://www.ncei.noaa.gov/products/land-based-station/integrated-surface-database",
    wind_urls = wind_urls,
    wind_files = stats::setNames(vapply(wind_files, sha256_file, character(1)), basename(wind_files)),
    generated_at_utc = format(Sys.time(), tz = "UTC", usetz = TRUE)
  )
)
dir.create(dirname(output), recursive = TRUE, showWarnings = FALSE)
staging <- tempfile(tmpdir = dirname(output), fileext = ".rds")
saveRDS(cache, staging, version = 3, compress = "xz")
stopifnot(identical(readRDS(staging), cache))
if (!file.rename(staging, output)) stop("Could not publish the prepared fire context cache.")
message(sprintf(
  "Prepared %s detections, %s groups, and %s wind reports in %s (%s bytes).",
  nrow(firms$detections), nrow(groups), nrow(wind), output, file.info(output)$size
))
