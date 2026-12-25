# Checks on the public API files, run before they are uploaded.

#' Files the static API must contain
#'
#' One home for the list: `index.json` plus every endpoint that
#' [generate_api_index()] advertises.
#'
#' @return Character vector of file names.
#' @noRd
api_expected_files <- function() {
  endpoints <- vapply(generate_api_index()$endpoints, function(e) e$endpoint, character(1))
  c("index.json", endpoints)
}

#' Describe written API files
#'
#' @param paths Character vector of file paths.
#' @return A tibble with `file`, `path`, `size_bytes` and `size_kb`.
#' @noRd
api_file_summary <- function(paths) {
  size <- file.info(paths)$size
  tibble::tibble(
    file = basename(paths),
    path = paths,
    size_bytes = size,
    size_kb = round(size / 1024, 1)
  )
}

#' Newest observation time in a table, as ISO 8601 UTC text
#'
#' The one definition of "how new is this Parquet": the maximum of its `time`
#' column, never the file's modification time (a deploy changes that without
#' changing the data).
#'
#' @param df A data frame (for example a read Parquet) with a `time` column.
#' @return Text such as `"2026-06-22T12:00:00Z"`, or `NA_character_` when there
#'   is no `time` column or no non-missing time.
#' @noRd
parquet_newest_time <- function(df) {
  if (!is.data.frame(df) || !"time" %in% names(df)) {
    return(NA_character_)
  }
  times <- df$time[!is.na(df$time)]
  if (length(times) == 0L) {
    return(NA_character_)
  }
  format(as.POSIXct(max(times), tz = "UTC"), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}

#' Validate the exported bulk Parquet
#'
#' Stops when required columns are missing or the file has no rows; otherwise
#' describes the file, including its newest observation (`newest_time`), which
#' `status.json` publishes as `data.parquet_newest` for the freshness monitor.
#'
#' @param path Path to the Parquet file.
#' @return A list: `n_rows`, `n_stations`, `n_cols`, `size_kb`, `newest_time`
#'   and `validated_at`.
#' @noRd
validate_bulk_parquet <- function(path) {
  df <- arrow::read_parquet(path)
  required_cols <- c("station_id", "time", "wave_height", "wind_speed")
  missing_cols <- setdiff(required_cols, names(df))
  if (length(missing_cols) > 0) {
    cli::cli_abort("Parquet missing required columns: {missing_cols}")
  }
  if (nrow(df) == 0) {
    cli::cli_abort("Parquet file has zero rows")
  }
  list(
    n_rows = nrow(df),
    n_stations = dplyr::n_distinct(df$station_id),
    n_cols = ncol(df),
    size_kb = round(file.info(path)$size / 1024, 1),
    newest_time = parquet_newest_time(df),
    validated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  )
}

# ISO 8601 text from the JSON writer ("2026-12-01T06:00:00", optional "Z")
.parse_api_time <- function(x) {
  as.POSIXct(sub("Z$", "", x), format = "%Y-%m-%dT%H:%M:%S", tz = "UTC")
}

#' Check the API files before they are uploaded
#'
#' @description
#' Looks at the files the pipeline wrote for the public site and answers one of
#' three ways, so that "could not check" is never reported as "pass":
#'
#' * `"fail"`: a file is missing, empty or not valid JSON, or `latest.json` or
#'   the bulk Parquet holds an older newest observation than the database does;
#' * `"pass"`: every file is there and both are at least as new as the database;
#' * `"indeterminate"`: no problem was found with the files, but the database
#'   could not be read, so freshness could not be compared.
#'
#' "Newest observation of the database" means the newest usable row
#' ([qc_is_usable()]), because that is what `latest.json` and the Parquet hold.
#'
#' @param api_dir Folder with the JSON files.
#' @param parquet_path Bulk Parquet file.
#' @param db_path DuckDB database (opened read-only; never created).
#'
#' @return A list with `status`, `problems` (character), `reason` (why the
#'   answer is `"indeterminate"`, else `NA`) and `newest`, the newest
#'   observation time found in the `database`, `latest_json` and `parquet`.
#'
#' @export
#' @examples
#' \dontrun{
#' check_api_outputs()
#' }
check_api_outputs <- function(api_dir = "docs/api/v1",
                              parquet_path = "docs/vignettes/data/buoy_data.parquet",
                              db_path = "inst/extdata/irish_buoys.duckdb") {
  problems <- character()
  na_time <- as.POSIXct(NA, tz = "UTC")
  newest <- list(database = na_time, latest_json = na_time, parquet = na_time)

  # 1. Every expected file is there, non-empty and valid JSON
  for (f in api_expected_files()) {
    path <- file.path(api_dir, f)
    if (!file.exists(path)) {
      problems <- c(problems, sprintf("%s is missing from %s", f, api_dir))
    } else {
      text <- paste(readLines(path, warn = FALSE), collapse = "\n")
      if (!nzchar(trimws(text)) || !isTRUE(jsonlite::validate(text))) {
        problems <- c(problems, sprintf("%s is empty or not valid JSON", f))
      }
    }
  }

  # 2. Newest observation of what we publish
  latest_path <- file.path(api_dir, "latest.json")
  if (file.exists(latest_path) && !any(grepl("^latest.json is", problems))) {
    obs <- jsonlite::read_json(latest_path, simplifyVector = TRUE)$data$observations
    times <- if (is.data.frame(obs)) .parse_api_time(obs$time) else na_time
    if (all(is.na(times))) {
      problems <- c(problems, "latest.json holds no readable observation time")
    } else {
      newest$latest_json <- max(times, na.rm = TRUE)
    }
  }
  if (!file.exists(parquet_path)) {
    problems <- c(problems, sprintf("Parquet is missing: %s", parquet_path))
  } else {
    pq_time <- tryCatch(
      max(arrow::read_parquet(parquet_path, col_select = "time")$time, na.rm = TRUE),
      error = function(e) {
        problems <<- c(problems, sprintf("Parquet cannot be read: %s", conditionMessage(e)))
        na_time
      }
    )
    newest$parquet <- as.POSIXct(pq_time, tz = "UTC")
  }

  # 3. Newest usable observation of the database
  reason <- NA_character_
  if (!file.exists(db_path)) {
    reason <- sprintf("the database %s does not exist", db_path)
  } else {
    db_time <- tryCatch(
      {
        con <- DBI::dbConnect(duckdb::duckdb(), dbdir = db_path, read_only = TRUE)
        on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
        res <- buoy_tbl(con) |>
          qc_filter_usable() |>
          dplyr::summarise(newest = max(.data$time, na.rm = TRUE)) |>
          dplyr::collect()
        as.POSIXct(res$newest, tz = "UTC")
      },
      error = function(e) {
        reason <<- sprintf("the database could not be read: %s", conditionMessage(e))
        na_time
      }
    )
    if (is.na(reason) && (length(db_time) != 1L || is.na(db_time))) {
      reason <- "the database has no usable observation to compare with"
    }
    if (is.na(reason)) newest$database <- db_time
  }

  # 4. Freshness against the database, only when the database was readable
  if (is.na(reason)) {
    stale <- function(what, t) {
      !is.na(t) && t < newest$database
    }
    if (stale("latest.json", newest$latest_json)) {
      problems <- c(problems, sprintf(
        "latest.json is older than the database: newest observation %s, database %s",
        format(newest$latest_json, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
        format(newest$database, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
      ))
    }
    if (stale("Parquet", newest$parquet)) {
      problems <- c(problems, sprintf(
        "Parquet is older than the database: newest observation %s, database %s",
        format(newest$parquet, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
        format(newest$database, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
      ))
    }
  }

  status <- if (length(problems) > 0L) {
    "fail"
  } else if (!is.na(reason)) {
    "indeterminate"
  } else {
    "pass"
  }
  list(status = status, problems = problems, reason = reason, newest = newest)
}
