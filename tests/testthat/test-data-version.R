# data_version: a value derived from the database CONTENT, so that targets that
# read the database rebuild when data arrive and only then.

make_version_db <- function(dir, times = c("2026-12-01 00:00", "2026-12-01 01:00")) {
  db <- file.path(dir, "inst", "extdata", "irish_buoys.duckdb")
  dir.create(dirname(db), recursive = TRUE, showWarnings = FALSE)
  con <- connect_duckdb(db_path = db, create_new = TRUE)
  data <- data.frame(
    time = as.POSIXct(times, tz = "UTC"),
    station_id = rep(c("M2", "M3"), length.out = length(times)),
    wave_height = seq_along(times) + 0.5,
    qc_flag = 0L,
    stringsAsFactors = FALSE
  )
  load_to_duckdb(data, con, update_metadata = FALSE)
  DBI::dbDisconnect(con, shutdown = TRUE)
  db
}

add_rows <- function(db, times) {
  con <- connect_duckdb(db_path = db)
  data <- data.frame(
    time = as.POSIXct(times, tz = "UTC"),
    station_id = rep("M2", length(times)),
    wave_height = 9,
    qc_flag = 0L,
    stringsAsFactors = FALSE
  )
  load_to_duckdb(data, con, update_metadata = FALSE)
  DBI::dbDisconnect(con, shutdown = TRUE)
}

test_that("compute_data_version summarises rows and newest time per station", {
  dir <- withr::local_tempdir()
  db <- make_version_db(dir)
  v <- compute_data_version(db)
  expect_s3_class(v, "data.frame")
  expect_named(v, c("station_id", "n_rows", "newest"))
  expect_equal(v$station_id, c("M2", "M3"))
  expect_equal(v$n_rows, c(1L, 1L))
  expect_equal(v$newest, c("2026-12-01T00:00:00Z", "2026-12-01T01:00:00Z"))
})

test_that("compute_data_version is identical for an unchanged database", {
  dir <- withr::local_tempdir()
  db <- make_version_db(dir)
  expect_identical(compute_data_version(db), compute_data_version(db))
})

test_that("compute_data_version changes when rows are added", {
  dir <- withr::local_tempdir()
  db <- make_version_db(dir)
  before <- compute_data_version(db)
  add_rows(db, "2026-12-01 02:00")
  after <- compute_data_version(db)
  expect_false(identical(before, after))
  expect_equal(after$n_rows[after$station_id == "M2"], 2L)
  expect_equal(after$newest[after$station_id == "M2"], "2026-12-01T02:00:00Z")
})

test_that("compute_data_version refuses a missing database instead of returning an empty version", {
  dir <- withr::local_tempdir()
  expect_error(
    compute_data_version(file.path(dir, "nope.duckdb")),
    "does not exist"
  )
  expect_false(file.exists(file.path(dir, "nope.duckdb"))) # and creates nothing
})

# ---- Fixture pipeline: do adding rows rebuild a reader, and not otherwise? ---

fixture_script <- function(root) {
  paste(
    "library(targets)",
    sprintf('suppressMessages(pkgload::load_all("%s", quiet = TRUE))', root),
    sprintf('source("%s")', file.path(root, "R", "tar_plans", "plan_data_acquisition.R")),
    'tar_option_set(packages = c("DBI", "duckdb", "dplyr"), memory = "transient")',
    'version <- Filter(function(t) identical(t$settings$name, "data_version"), plan_data_acquisition)',
    "list(",
    # data_update is stubbed: the real one calls ERDDAP
    '  tar_target(data_update, "stub", cue = tar_cue(mode = "always")),',
    "  version[[1]],",
    "  tar_target(reader, { force(data_version); Sys.time() }),",
    # the bug: reads the same database but has no dependency on the data
    '  tar_target(reader_blind, { con <- connect_duckdb(); on.exit(DBI::dbDisconnect(con)); nrow(dplyr::collect(buoy_tbl(con))) })',
    ")",
    sep = "\n"
  )
}

run_fixture <- function(dir, root) {
  withr::with_dir(dir, {
    targets::tar_make(
      script = file.path(dir, "_targets.R"), store = file.path(dir, "_store"),
      reporter = "silent"
    )
    targets::tar_progress(store = file.path(dir, "_store"))
  })
}

progress_of <- function(progress, name) {
  progress$progress[progress$name == name]
}

test_that("adding rows rebuilds the reader; an unchanged database does not", {
  skip_on_cran()
  skip_if_not_installed("targets")
  root <- project_root()
  skip_if(is.null(root), "_targets.R is not in this checkout")

  dir <- withr::local_tempdir()
  db <- make_version_db(dir)
  writeLines(fixture_script(root), file.path(dir, "_targets.R"))

  p1 <- run_fixture(dir, root)
  expect_equal(progress_of(p1, "reader"), "completed") # first build

  # Second run, nothing changed: data_version re-runs (always) but the reader
  # is skipped, because data_version's VALUE is the same.
  p2 <- run_fixture(dir, root)
  expect_equal(progress_of(p2, "data_version"), "completed")
  expect_equal(progress_of(p2, "reader"), "skipped")

  # Third run after new rows: the reader rebuilds.
  add_rows(db, "2026-12-01 05:00")
  p3 <- run_fixture(dir, root)
  expect_equal(progress_of(p3, "reader"), "completed")
  # Control, the original bug: a target that reads the database without the
  # dependency is NOT rebuilt although rows were added (it keeps the old count).
  expect_equal(progress_of(p3, "reader_blind"), "skipped")
  expect_equal(targets::tar_read(reader_blind, store = file.path(dir, "_store")), 2L)

  # Fourth run, unchanged again: skipped again (the rebuild was not a fluke).
  p4 <- run_fixture(dir, root)
  expect_equal(progress_of(p4, "reader"), "skipped")
})
