#' Targets Plan: Data Acquisition
#'
#' This plan handles downloading and storing data from the Irish Weather Buoy Network

plan_data_acquisition <- list(
  # Check for latest available data on ERDDAP.
  # Outside source: always re-asked, otherwise the first answer is kept forever.
  targets::tar_target(
    latest_erddap_timestamp,
    get_latest_timestamp(),
    cue = targets::tar_cue(mode = "always")
  ),

  # Get current database statistics
  targets::tar_target(
    current_db_stats,
    {
      force(data_version) # explicit: reads the database
      get_database_stats()
    }
  ),

  # Single source of truth for data updates.

  # CI controls lookback via LOOKBACK_HOURS env var (e.g., storm-alert sets 72).
  # tar_make() is the ONLY caller — no explicit incremental_update() in CI.
  targets::tar_target(
    data_update,
    {
      lookback <- as.integer(Sys.getenv("LOOKBACK_HOURS", unset = "48"))
      incremental_update(
        db_path = "inst/extdata/irish_buoys.duckdb",
        lookback_hours = lookback
      )
    },
    cue = targets::tar_cue(mode = "always")
  ),

  # What the database now holds (rows and newest time per station).
  #
  # Targets that read the database inside their body have no dependency on the
  # data, so targets would build them once and then skip them for ever (the
  # public API and Parquet stayed at 2026-06-22 for that reason). Every target
  # that reads the database calls force(data_version). This target always
  # runs, after data_update, but its VALUE only changes when data change, so
  # the readers rebuild when rows arrive and not otherwise.
  # tests/testthat/test-pipeline-data-version.R fails for a reader without it.
  targets::tar_target(
    data_version,
    {
      force(data_update) # order only: read the database after it was updated
      compute_data_version("inst/extdata/irish_buoys.duckdb")
    },
    cue = targets::tar_cue(mode = "always")
  ),

  # Download a 30-day window for analysis. Outside source with a moving window
  # (Sys.Date()), so it is refreshed at most once a day instead of never.
  targets::tar_target(
    recent_data,
    download_buoy_data(
      start_date = Sys.Date() - 30,
      end_date = Sys.Date()
    ),
    cue = tarchetypes::tar_cue_age(
      name = recent_data,
      age = as.difftime(1, units = "days")
    )
  ),

  # Get station metadata (outside source; refreshed daily)
  targets::tar_target(
    stations,
    get_stations(),
    cue = targets::tar_cue(mode = "always")
  )
)
