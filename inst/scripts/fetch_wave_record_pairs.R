#!/usr/bin/env Rscript
# Rebuild inst/extdata/wave_record_pairs.csv: the hours for which the data
# provider holds two wave records of one buoy, one of each type (see
# ?wave_record_type). At M2 to M6 they exist only at M6, 21 to 23 November
# 2022, where the change of type overlapped.
#
# Fetched from the public ERDDAP server (read-only GET); nothing is sent.
#
# The two records of an hour are told apart by their directional spread: the
# older type reports 20 to 47 degrees in these hours, the newer 63 to 172. The
# script then checks the result against the test that ?wave_record_type
# describes, which does not use the spread's size: no record called newer may
# have a peak period outside the newer type's values. Hmax plays no part.
#
# Run from the repository root:
#   Rscript inst/scripts/fetch_wave_record_pairs.R

if (!file.exists("DESCRIPTION")) {
  cli::cli_abort("Run this script from the repository root (no DESCRIPTION found).")
}
pkgload::load_all(".", quiet = TRUE)

raw <- download_buoy_data(
  start_date = "2022-11-20", end_date = "2022-11-25", stations = "M6",
  variables = c("time", "station_id", "WaveHeight", "Hmax", "WavePeriod", "Tp",
                "SprTp", "WindSpeed")
)
records <- data.frame(
  station_id = raw$station_id, time = raw$time,
  wave_height = raw$WaveHeight, hmax = raw$Hmax, wave_period = raw$WavePeriod,
  tp = raw$Tp, sprtp = raw$SprTp, wind_speed = raw$WindSpeed
)
pairs <- records |>
  dplyr::filter(dplyr::n() == 2L, .by = c("station_id", "time")) |>
  dplyr::arrange(.data$station_id, .data$time, .data$sprtp) |>
  dplyr::mutate(record_type = c("older", "newer"), .by = c("station_id", "time"), .after = "time")

same_wind <- dplyr::summarise(
  pairs, same = dplyr::n_distinct(.data$wind_speed) == 1L, .by = c("station_id", "time")
)
between <- .wave_record_between(pairs)
if (nrow(pairs) == 0L || anyNA(pairs[c("wave_height", "hmax", "sprtp")]) ||
    !all(same_wind$same) || any(between[pairs$record_type == "newer"], na.rm = TRUE)) {
  cli::cli_abort(c(
    "x" = "The records are not pairs of one older and one newer record with the same wind.",
    "i" = "The provider may have changed them. {.file wave_record_pairs.csv} was not written."
  ))
}
pairs$time <- .utc_text(pairs$time)
out <- file.path("inst", "extdata", "wave_record_pairs.csv")
utils::write.csv(pairs, out, row.names = FALSE, na = "", quote = FALSE)
cli::cli_alert_success("Wrote {nrow(pairs) / 2} hours to {.file {out}}")
utils::str(summarise_wave_record_pairs(read_wave_record_pairs(out)))
