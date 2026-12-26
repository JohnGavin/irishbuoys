#!/usr/bin/env Rscript
# Rebuild inst/extdata/wave_record_periods.csv: when each buoy reported the
# older and the newer type of wave record (see ?wave_record_type).
#
# Nothing is typed by hand: derive_wave_record_periods() works the periods out
# from the peak periods in the data. The last period of a station is open (no
# end) and holds for later readings; the pipeline target
# wave_record_type_check warns when recent readings no longer fit it. Then run
# this script again on a database that holds them.
#
# Run from the repository root, with a Parquet file or a DuckDB database of
# buoy readings (default: the local database that the pipeline fills):
#   Rscript inst/scripts/build_wave_record_periods.R [FILE]

if (!file.exists("DESCRIPTION")) {
  cli::cli_abort("Run this script from the repository root (no DESCRIPTION found).")
}
pkgload::load_all(".", quiet = TRUE)

args <- commandArgs(trailingOnly = TRUE)
source_file <- if (length(args) > 0L) args[1] else file.path("inst", "extdata", "irish_buoys.duckdb")
if (!file.exists(source_file)) {
  cli::cli_abort("File not found: {.file {source_file}}.")
}
columns <- c("station_id", "time", "wave_height", "tp", "sprtp", "qc_flag")
readings <- if (grepl("[.]parquet$", source_file)) {
  arrow::read_parquet(source_file, col_select = dplyr::all_of(columns)) |>
    qc_filter_usable()
} else {
  con <- DBI::dbConnect(duckdb::duckdb(), source_file, read_only = TRUE)
  buoy_tbl(con) |>
    qc_filter_usable() |>
    dplyr::select(dplyr::all_of(columns)) |>
    dplyr::collect()
}
readings <- as.data.frame(readings)
readings$time <- as.POSIXct(readings$time, tz = "UTC")

periods <- derive_wave_record_periods(readings)
periods$start <- .utc_text(periods$start)
periods$end <- .utc_text(periods$end)
out <- file.path("inst", "extdata", "wave_record_periods.csv")
utils::write.csv(periods, out, row.names = FALSE, na = "", quote = FALSE)
cli::cli_alert_success(
  "Wrote {nrow(periods)} periods to {.file {out}}, from readings up to {format(max(readings$time), '%Y-%m-%d %H:%M')} UTC"
)
print(periods)
