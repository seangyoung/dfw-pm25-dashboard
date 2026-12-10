#!/usr/bin/env Rscript

script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
root <- dirname(dirname(normalizePath(script)))
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L) {
  stop("Usage: Rscript --vanilla scripts/prepare_aqmesh_portal_snapshot.R APPROVED_EXPORT.xlsx OUTPUT.rds")
}
for (name in c("utils", "tceq_pm25_dashboard", "dallas_aqmesh", "aqmesh_portal")) {
  source(file.path(root, "R", paste0(name, ".R")))
}
require_packages(c("xml2", "digest", "dplyr", "tibble", "tidyr", "purrr"))
bundle <- aqmesh_portal_bundle(args[1], source_label = "AQMeshData scaled hourly UTC export")
stopifnot(nrow(bundle$metadata) == 1L, bundle$metadata$valid_hours > 0L)
staged <- tempfile(tmpdir = dirname(args[2]))
tryCatch({
  saveRDS(bundle, staged, version = 3, compress = "xz")
  stopifnot(identical(bundle, readRDS(staged)))
  if (!file.rename(staged, args[2])) stop("Could not save approved snapshot.")
}, finally = unlink(staged))
message(sprintf("Prepared %d reported hours for pod %s.",
  nrow(bundle$raw_hourly), bundle$metadata$pod_serial_number))
