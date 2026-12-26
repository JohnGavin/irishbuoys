# The Parquet's own newest observation is published in status.json
# (data.parquet_newest), because the live Parquet's HTTP Last-Modified is the
# time of the last deploy, not the age of the data: a June file served by a
# December deploy looked fresh.

mock_dashboard_stats <- function() {
  list(
    station = tibble::tibble(
      station_id = c("M2", "M3"),
      n_records = c(1000L, 2000L),
      first_date = as.POSIXct(c("2017-01-01", "2016-01-01"), tz = "UTC"),
      last_date = as.POSIXct(c("2024-12-31", "2024-12-31"), tz = "UTC"),
      mean_wave_height = c(1.5, 2.0),
      max_wave_height = c(8.0, 12.0),
      mean_wind_speed = c(15.0, 18.0),
      max_wind_speed = c(50.0, 60.0)
    ),
    overall = list(
      total_records = 3000L,
      date_range = as.POSIXct(c("2016-01-01", "2024-12-31"), tz = "UTC"),
      stations = c("M2", "M3")
    )
  )
}

write_bulk_parquet <- function(times, dir = withr::local_tempdir(.local_envir = parent.frame())) {
  path <- file.path(dir, "buoy_data.parquet")
  arrow::write_parquet(
    data.frame(
      station_id = "M3",
      time = as.POSIXct(times, tz = "UTC"),
      wave_height = 2, wind_speed = 10
    ),
    path
  )
  path
}

test_that("parquet_newest_time is the MAXIMUM time, as ISO 8601 UTC with Z", {
  df <- data.frame(time = as.POSIXct(
    c("2026-06-22 12:00", "2026-06-20 00:00", "2026-06-21 06:30"), tz = "UTC"
  ))
  expect_equal(parquet_newest_time(df), "2026-06-22T12:00:00Z")
  # order of the rows does not matter (a min() or first() would fail this)
  expect_equal(parquet_newest_time(df[3:1, , drop = FALSE]), "2026-06-22T12:00:00Z")
})

test_that("parquet_newest_time says NA, not a date, when there is nothing to read", {
  expect_true(is.na(parquet_newest_time(data.frame(time = as.POSIXct(character())))))
  expect_true(is.na(parquet_newest_time(data.frame(time = as.POSIXct(NA)))))
  expect_true(is.na(parquet_newest_time(data.frame(x = 1))))
})

test_that("validate_bulk_parquet reports the file's newest observation", {
  path <- write_bulk_parquet(c("2026-06-22 12:00", "2026-06-01 00:00"))
  res <- validate_bulk_parquet(path)
  expect_equal(res$newest_time, "2026-06-22T12:00:00Z")
  expect_equal(res$n_rows, 2L)
  expect_true(all(c("n_rows", "n_stations", "n_cols", "size_kb", "validated_at") %in% names(res)))
})

test_that("validate_bulk_parquet still refuses a file with missing columns or no rows", {
  dir <- withr::local_tempdir()
  bad <- file.path(dir, "bad.parquet")
  arrow::write_parquet(data.frame(station_id = "M3"), bad)
  expect_error(validate_bulk_parquet(bad), "missing required columns")
  empty <- file.path(dir, "empty.parquet")
  arrow::write_parquet(
    data.frame(
      station_id = character(), time = as.POSIXct(character()),
      wave_height = numeric(), wind_speed = numeric()
    ),
    empty
  )
  expect_error(validate_bulk_parquet(empty), "zero rows")
})

test_that("status.json carries parquet_newest, and null when it is not known", {
  with <- generate_api_status(mock_dashboard_stats(), parquet_newest = "2026-06-22T12:00:00Z")
  expect_equal(with$data$parquet_newest, "2026-06-22T12:00:00Z")
  without <- generate_api_status(mock_dashboard_stats())
  expect_true(is.na(without$data$parquet_newest))
  json <- jsonlite::toJSON(without, auto_unbox = TRUE, na = "null", pretty = TRUE)
  expect_match(paste(json, collapse = "\n"), '"parquet_newest": null', fixed = TRUE)
})

test_that("api_status is built from the validated Parquet in the pipeline", {
  skip_on_cran()
  skip_if_not_installed("targets")
  root <- project_root()
  skip_if(is.null(root), "_targets.R is not in this checkout")
  graph <- pipeline_graph(root)
  expect_true("api_bulk_validate" %in% graph$edges$from[graph$edges$to == "api_status"])
  # the manifest command passes the value through, not a constant
  cmd <- graph$manifest$command[graph$manifest$name == "api_status"]
  expect_match(cmd, "parquet_newest", fixed = TRUE)
})
