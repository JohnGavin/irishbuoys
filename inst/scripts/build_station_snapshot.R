#!/usr/bin/env Rscript
# Rebuild inst/extdata/station_snapshot.csv: the one home for the positions,
# water depths and location names of buoys M2-M6.
#
#   * positions: live ERDDAP (the Marine Institute's own server), distinct()
#   * depths and location descriptors: the NDBC station pages for the same
#     call signs (owned by the Irish Department of Transport, maintained by the
#     Marine Institute); the page also gives a position, which is compared with
#     the ERDDAP one and stored as depth_source_offset_km
#
# Nothing is typed by hand: coordinates and depths are written by this script,
# with the fetch date and source URLs on every row. A depth the source does not
# publish is written as empty with depth_status "not_published".
#
# Run from the repository root:
#   Rscript inst/scripts/build_station_snapshot.R

if (!file.exists("DESCRIPTION")) {
  cli::cli_abort("Run this script from the repository root (no DESCRIPTION found).")
}
pkgload::load_all(".", quiet = TRUE)
write_station_snapshot(file.path("inst", "extdata", "station_snapshot.csv"))
