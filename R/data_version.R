#' Version of the Database Content
#'
#' @description
#' Summarises what is in the DuckDB database as one small table: for each
#' station the number of rows and the newest observation time. The `data_version`
#' target stores this table. Because targets decides whether a target is
#' out of date from the VALUE of its dependencies, every target that reads the
#' database and depends on `data_version` is rebuilt when rows are added, and
#' skipped when the database is unchanged.
#'
#' Targets that read the database inside their body (`connect_duckdb()`) have
#' no other dependency on the data, so without this they are built once and
#' never again. That is why the public `latest.json` and Parquet download
#' stayed at 2026-06-22.
#'
#' @details
#' Known limit: the version is the row count and newest time per station, so
#' it does not change when an existing row is revised in place (for example a
#' quality-control flag corrected later). `incremental_update()` inserts new
#' rows and ignores rows it already has, so the pipeline does not revise rows.
#'
#' @param db_path Path to the DuckDB database file.
#'
#' @return A data frame with one row per station and columns `station_id`,
#'   `n_rows` (integer) and `newest` (newest observation time as an ISO 8601
#'   UTC string, `NA` when a station has no time). Rows are sorted by station.
#'   A database without rows gives a data frame without rows.
#'
#' @export
#' @examples
#' \dontrun{
#' compute_data_version()
#' }
compute_data_version <- function(db_path = "inst/extdata/irish_buoys.duckdb") {
  if (!file.exists(db_path)) {
    cli::cli_abort(c(
      "x" = "Database {.path {db_path}} does not exist.",
      "i" = "A missing database must stop the pipeline; an empty version would look like \"no change\"."
    ))
  }

  con <- connect_duckdb(db_path = db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  per_station <- buoy_tbl(con) |>
    dplyr::group_by(.data$station_id) |>
    dplyr::summarise(
      n_rows = dplyr::n(),
      newest = max(.data$time, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::arrange(.data$station_id) |>
    dplyr::collect()

  data.frame(
    station_id = as.character(per_station$station_id),
    n_rows = as.integer(per_station$n_rows),
    newest = format(
      as.POSIXct(per_station$newest, tz = "UTC"),
      "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"
    ),
    stringsAsFactors = FALSE
  )
}
