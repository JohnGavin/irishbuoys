# Fixtures shared by the wave-fault, weekly-email and freshness tests.
# Everything is built in temporary databases; nothing touches the real one.

# Fill the columns of `buoy_data` that a test does not care about.
fill_obs_columns <- function(rows) {
  defaults <- list(
    call_sign = NA_character_, longitude = NA_real_, latitude = NA_real_,
    atmospheric_pressure = 1010, air_temperature = 10, dew_point = NA_real_,
    wind_direction = 180, wind_speed = 15, gust = 20,
    relative_humidity = NA_real_, sea_temperature = 12, salinity = NA_real_,
    wave_height = 2, wave_period = 8, mean_wave_direction = NA_real_,
    hmax = 3, tp = NA_real_, thtp = NA_real_, sprtp = NA_real_, qc_flag = 1L
  )
  for (nm in names(defaults)) {
    if (!nm %in% names(rows)) rows[[nm]] <- defaults[[nm]]
  }
  rows[, c("time", "station_id", names(defaults))]
}

# A temporary DuckDB holding `rows` (needs time and station_id; the rest is
# filled). Returns the path; the file is removed when the test ends.
make_obs_db <- function(rows, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  db <- file.path(dir, "fixture.duckdb")
  con <- connect_duckdb(db_path = db, create_new = TRUE)
  DBI::dbWriteTable(con, "buoy_data", fill_obs_columns(rows), append = TRUE)
  DBI::dbDisconnect(con)
  db
}

# Hourly times inside the last full week: the last one is 12:00 UTC yesterday,
# so every row is before the midnight that ends the report window and none is
# older than 96 hours.
week_times <- function(days = 5) {
  end <- as.POSIXct(Sys.Date() - 1, tz = "UTC") + 12 * 3600
  seq(end - days * 24 * 3600, end, by = "hour")
}

# The small M2 fixture of the October 2026 sensor fault (see
# tests/testthat/fixtures/README.md for its source).
read_m2_fault_fixture <- function() {
  path <- testthat::test_path("fixtures", "m2_2026-10_fault.csv")
  x <- utils::read.csv(path, stringsAsFactors = FALSE)
  x$time <- as.POSIXct(x$time, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  x
}
