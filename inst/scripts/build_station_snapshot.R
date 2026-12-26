#!/usr/bin/env Rscript
# Rebuild inst/extdata/station_snapshot.csv: the one home for the positions,
# water depths and place names of buoys M2-M6.
#
#   * positions: live ERDDAP (the Marine Institute's own server), distinct()
#   * depth_m: the EMODnet Bathymetry digital terrain model (depth_sample
#     service) read at the ERDDAP position. A modelled seabed depth in metres
#     below Lowest Astronomical Tide, not a measurement by the buoy. The URL
#     of each query is stored in depth_source.
#   * cross-check: the NDBC station page for the same call sign (owned by the
#     Irish Department of Transport, maintained by the Marine Institute) gives
#     its own depth, position and place name. They are stored beside the
#     EMODnet depth (depth_ndbc_m, ndbc_lat, ndbc_lon, location_ndbc); the
#     offset between the two positions and the depth status are derived when
#     the snapshot is read.
#
#   * station_paths.csv: for every pair of stations, EMODnet elevations sampled
#     along the great-circle line, and whether any sample is land (so swell has
#     no direct path). Source URL and fetch date on every row.
#
# Nothing is typed by hand: coordinates and depths are written by this script,
# with the fetch date and source URLs on every row.
#
# Run from the repository root:
#   Rscript inst/scripts/build_station_snapshot.R

if (!file.exists("DESCRIPTION")) {
  cli::cli_abort("Run this script from the repository root (no DESCRIPTION found).")
}
pkgload::load_all(".", quiet = TRUE)
write_station_snapshot(file.path("inst", "extdata", "station_snapshot.csv"))
