# ---- Weekly email: single homes for thresholds, units, caps and links ------
# Every number or URL used in the email text is derived from these objects;
# the event queries in generate_weekly_summary() use the same thresholds.

# Event rules. Units: Hs and Hmax in metres ("m"), wind speed in knots ("kn");
# these agree with get_data_dictionary() (checked in tests). The rogue-wave
# limits are not here: they come from rogue_wave_rule().
.email_rules <- list(
  high_waves = list(event_type = "High Waves", threshold = 8, unit = "m"),
  storm_winds = list(event_type = "Storm Winds", threshold = 48, unit = "kn"),
  rogue_wave = list(event_type = "Rogue Wave", unit = "m")
)

# Maximum events shown per event table (the email says when rows are cut).
.email_max_events_per_table <- 20L

# Days in the period of a summary, first and last day included
email_period_days <- function(period) as.integer(period$end - period$start) + 1L

# Subject line. The number of days is that of the report, which is not always 7.
email_subject <- function(period) {
  paste0(
    "Irish Buoy Network Report: ", email_period_days(period), " days to ",
    format(period$end, "%B %d, %Y")
  )
}

# Dashboard base URL and the page/anchor each email section links to.
.dashboard_base_url <- "https://johngavin.github.io/irishbuoys/"
.dashboard_targets <- list(
  # Page-level anchors of the Irish Buoys Explorer dashboard.
  high_waves = list(page = "dashboard_static", anchor = "signif-wave-m"),
  storm_winds = list(page = "dashboard_static", anchor = "wind-speed-kn"),
  rogue_wave = list(page = "dashboard_static", anchor = "data"),
  station_stats = list(page = "dashboard_static", anchor = "max-wave-m"),
  definitions = list(page = "dashboard_static", anchor = "reference"),
  # Pipeline-metrics page sections (full history, not only the report period).
  ingestion = list(page = "telemetry", anchor = "key-metrics"),
  coverage = list(page = "telemetry", anchor = "data-coverage")
)

#' Build a dashboard URL for an email section
#'
#' @param key Name in `.dashboard_targets`.
#' @return A single URL string.
#' @noRd
email_dashboard_url <- function(key) {
  target <- .dashboard_targets[[key]]
  if (is.null(target)) {
    cli::cli_abort(c(
      "x" = "Unknown dashboard target {.val {key}}.",
      "i" = "Known targets: {.val {names(.dashboard_targets)}}."
    ))
  }
  paste0(
    .dashboard_base_url, "articles/", target$page, ".html#", target$anchor
  )
}

#' HTML anchor to a dashboard target
#' @noRd
email_link <- function(text, key) {
  paste0("<a href='", email_dashboard_url(key), "'>", text, "</a>")
}

#' Coerce event times to POSIXct (UTC); unparsable values become NA
#' @noRd
email_parse_time <- function(x) {
  if (inherits(x, "POSIXt")) {
    as.POSIXct(x)
  } else if (inherits(x, "Date")) {
    as.POSIXct(x)
  } else if (is.character(x)) {
    as.POSIXct(x, tz = "UTC", optional = TRUE)
  } else {
    as.POSIXct(rep(NA_real_, length(x)), tz = "UTC")
  }
}

#' Full timestamp with timezone, e.g. "2026-10-22 00:00:00 UTC"
#' @noRd
email_format_time <- function(t) {
  out <- paste(format(t, "%Y-%m-%d %H:%M:%S", tz = "UTC"), "UTC")
  out[is.na(t)] <- "time unknown"
  out
}

#' Format a numeric column to fixed decimals; non-finite becomes "n/a"
#' @noRd
email_format_num <- function(x, digits = 1L) {
  if (!is.numeric(x)) {
    return(rep("n/a", length(x)))
  }
  out <- formatC(x, format = "f", digits = digits)
  out[!is.finite(x)] <- "n/a"
  out
}

#' HTML table of one event type (newest first, capped, never silent)
#'
#' @param evt Events data frame with station_id, time, event_type, value, hs.
#' @param type_key Name in `.email_rules`.
#' @param n_days Days in the report period.
#' @return HTML string: heading, rule text, count line, table.
#' @noRd
email_event_table <- function(evt, type_key, n_days, max_rows = .email_max_events_per_table) {
  rule <- .email_rules[[type_key]]
  defs <- "definitions"
  th <- function(text) paste0("<th>", email_link(text, defs), "</th>")

  for (col in c("station_id", "time", "event_type", "value", "hs")) {
    if (!col %in% names(evt)) {
      evt[[col]] <- if (col %in% c("value", "hs")) NA_real_ else NA_character_
    }
  }
  sub <- evt[!is.na(evt$event_type) & evt$event_type == rule$event_type, ,
             drop = FALSE]
  sub$time_utc <- email_parse_time(sub$time)
  sub <- sub[order(sub$time_utc, decreasing = TRUE, na.last = TRUE), ,
             drop = FALSE]
  n_total <- nrow(sub)
  shown <- utils::head(sub, max_rows)
  n_shown <- nrow(shown)

  time_txt <- email_format_time(shown$time_utc)
  val_txt <- email_format_num(shown$value)
  hs_txt <- email_format_num(shown$hs)

  heading_label <- switch(
    type_key,
    high_waves = "High Waves",
    storm_winds = "Storm Winds",
    rogue_wave = "Rogue Waves"
  )
  rule_text <- switch(
    type_key,
    high_waves = paste0(
      "Rule: significant wave height (Hs, the mean height of the highest ",
      "third of waves) above ", rule$threshold, " ", rule$unit, "."
    ),
    storm_winds = paste0(
      "Rule: wind speed above ", rule$threshold, " ", rule$unit,
      " (kn = knots, nautical miles per hour)."
    ),
    rogue_wave = paste0(
      "Rule: maximum wave height (Hmax, the single highest wave in the ",
      "measurement period) more than ", rogue_wave_rule()$ratio,
      " times the Hs, and Hs at least ", rogue_wave_rule()$min_hs, " ",
      rule$unit, "."
    )
  )

  count_txt <- if (n_total == 0L) {
    paste0("None in these ", n_days, " days.")
  } else if (n_total > n_shown) {
    paste0(
      "Showing the newest ", n_shown, " of ", n_total,
      " events (each event is one hourly observation); ",
      email_link("see the dashboard section", type_key),
      " (it covers the full history, not only these ", n_days, " days)."
    )
  } else {
    paste0("Showing all ", n_total, " events (newest first).")
  }

  header <- switch(
    type_key,
    high_waves = paste0(
      "<tr><th>Station</th><th>Time (UTC)</th>",
      th(paste0("Significant wave height Hs (", rule$unit, ")")), "</tr>"
    ),
    storm_winds = paste0(
      "<tr><th>Station</th><th>Time (UTC)</th>",
      th(paste0("Wind speed (", rule$unit, ")")), "</tr>"
    ),
    rogue_wave = paste0(
      "<tr><th>Station</th><th>Time (UTC)</th>",
      th(paste0("Maximum wave height Hmax (", rule$unit, ")")),
      th(paste0("Significant wave height Hs (", rule$unit, ")")),
      th("Ratio Hmax/Hs"), "</tr>"
    )
  )

  body <- if (n_shown == 0L) {
    ""
  } else {
    ratio_txt <- if (is.numeric(shown$value) && is.numeric(shown$hs)) {
      email_format_num(shown$value / shown$hs)
    } else {
      rep("n/a", n_shown)
    }
    paste(vapply(seq_len(n_shown), function(i) {
      cells <- switch(
        type_key,
        rogue_wave = paste0(
          "<td>", val_txt[i], "</td><td>", hs_txt[i], "</td><td>",
          ratio_txt[i], "</td>"
        ),
        paste0("<td>", val_txt[i], "</td>")
      )
      paste0(
        "<tr><td>", shown$station_id[i], "</td><td>", time_txt[i], "</td>",
        cells, "</tr>"
      )
    }, character(1)), collapse = "")
  }

  paste0(
    "<h4>", email_link(heading_label, type_key), "</h4>",
    "<p><small>", rule_text, "</small></p>",
    "<p>", count_txt, "</p>",
    if (n_shown > 0L) {
      paste0(
        "<table border='1' style='border-collapse: collapse;'>",
        header, body, "</table>"
      )
    } else {
      ""
    }
  )
}

#' Compute Data Coverage and Gaps
#'
#' @description
#' Computes temporal coverage and gap analysis for buoy stations.
#' Uses dplyr only (no raw SQL).
#'
#' @param con DBI connection to DuckDB database
#' @param start_date Start date for analysis
#' @param end_date End date for analysis
#'
#' @return List with `coverage` tibble (one row per station; 0% for a silent one)
#'   and `gaps` tibble: 6 hours or more without a reading, counting from the start
#'   and to the end of the window
#'
#' @export
compute_data_coverage <- function(con, start_date, end_date) {
  expected_hours <- as.integer(
    difftime(as.POSIXct(end_date), as.POSIXct(start_date), units = "hours")
  )
  if (is.na(expected_hours) || expected_hours < 1L) {
    cli::cli_abort(c(
      "x" = "Invalid coverage window: expected_hours = {expected_hours}",
      "i" = "start_date = {start_date}, end_date = {end_date}"
    ))
  }

  # Hourly coverage per station
  # Collect first, then truncate to hour in R (clock/lubridate not available on DuckDB)
  coverage <- buoy_tbl(con) |>
    dplyr::filter(
      .data$time >= !!as.POSIXct(start_date, tz = "UTC"),
      .data$time < !!as.POSIXct(end_date, tz = "UTC")
    ) |>
    dplyr::collect() |>
    dplyr::mutate(
      hour = as.POSIXct(format(.data$time, "%Y-%m-%d %H:00:00"), tz = "UTC")
    ) |>
    dplyr::group_by(.data$station_id) |>
    dplyr::summarise(
      actual_hours = dplyr::n_distinct(.data$hour),
      n_records = dplyr::n(),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      expected_hours = !!expected_hours,
      coverage_pct = round(100 * .data$actual_hours / !!expected_hours, 1),
      missing_hours = !!expected_hours - .data$actual_hours
    )

  # Include ALL canonical stations (offline stations show 0% coverage).
  # After the join `expected_hours` is also a column, NA for a station with no
  # reading; `!!` takes the number and not that column.
  all_stations <- get_station_info()
  coverage <- all_stations |>
    dplyr::select("station_id") |>
    dplyr::left_join(coverage, by = "station_id") |>
    dplyr::mutate(
      actual_hours = tidyr::replace_na(.data$actual_hours, 0L),
      n_records = tidyr::replace_na(.data$n_records, 0L),
      expected_hours = !!expected_hours,
      coverage_pct = round(100 * .data$actual_hours / !!expected_hours, 1),
      missing_hours = !!expected_hours - .data$actual_hours
    )

  # Gap detection: gaps >= 6 hours
  # Collect first, then truncate to hour in R. Both ends of the window are added
  # for every station, so a station that was silent all week, or fell silent
  # during it, has a gap that runs to the edge.
  window_edges <- tibble::tibble(
    station_id = rep(all_stations$station_id, times = 2),
    hour = rep(
      c(as.POSIXct(start_date, tz = "UTC"), as.POSIXct(end_date, tz = "UTC")),
      each = nrow(all_stations)
    )
  )
  all_obs <- buoy_tbl(con) |>
    dplyr::filter(
      .data$time >= !!as.POSIXct(start_date, tz = "UTC"),
      .data$time < !!as.POSIXct(end_date, tz = "UTC")
    ) |>
    dplyr::collect() |>
    dplyr::mutate(
      hour = as.POSIXct(format(.data$time, "%Y-%m-%d %H:00:00"), tz = "UTC")
    ) |>
    dplyr::select("station_id", "hour") |>
    dplyr::bind_rows(window_edges) |>
    dplyr::distinct(.data$station_id, .data$hour) |>
    dplyr::arrange(.data$station_id, .data$hour) |>
    dplyr::group_by(.data$station_id) |>
    dplyr::mutate(
      prev_hour = dplyr::lag(.data$hour),
      gap_hours = as.numeric(difftime(.data$hour, .data$prev_hour, units = "hours"))
    ) |>
    dplyr::ungroup()

  gaps <- all_obs |>
    dplyr::filter(.data$gap_hours >= 6) |>
    dplyr::transmute(
      .data$station_id,
      gap_start = .data$prev_hour,
      gap_end = .data$hour,
      gap_hours = .data$gap_hours
    )

  list(coverage = coverage, gaps = gaps)
}

#' How Stale Is the Weekly Email's Data?
#'
#' The one rule for "too stale to send": more than half of the stations are
#' stale. [validate_email_freshness()] refuses on it, and data-update.yml logs it
#' (`scripts/check_email_freshness.R`).
#'
#' @inheritParams validate_email_freshness
#' @return List: `verdict` (`"fresh"`, `"some_stale"`, `"most_stale"`,
#'   `"all_stale"` or `"no_data"`), `refused` (would the email be refused?),
#'   `text` (one line for a log), `age_hours`, `is_stale`, `no_obs`, `n_stale`,
#'   `n_total` and `stale_ids`.
#' @noRd
email_freshness <- function(ingestion_stats, max_stale_hours = 96) {
  if (is.null(ingestion_stats) || nrow(ingestion_stats) == 0) {
    return(list(
      verdict = "no_data", refused = TRUE, n_stale = 0L, n_total = 0L,
      text = "no ingestion statistics: the age of the data is unknown"
    ))
  }
  age_hours <- as.numeric(difftime(Sys.time(), ingestion_stats$latest, units = "hours"))
  no_obs <- is.na(age_hours)
  is_stale <- no_obs | age_hours > max_stale_hours
  n_stale <- sum(is_stale)
  n_total <- nrow(ingestion_stats)
  stale_ids <- ingestion_stats$station_id[is_stale]
  verdict <- if (n_stale == 0) {
    "fresh"
  } else if (n_stale == n_total) {
    "all_stale"
  } else if (n_stale > n_total / 2) {
    "most_stale"
  } else {
    "some_stale"
  }
  text <- if (n_stale == 0) {
    paste0("all ", n_total, " stations have data from the last ", max_stale_hours, " hours")
  } else {
    paste0(
      if (n_stale == n_total) paste("all", n_total) else paste(n_stale, "of", n_total),
      " stations have no data from the last ", max_stale_hours, " hours (",
      paste(stale_ids, collapse = ", "), ")"
    )
  }
  list(
    verdict = verdict, refused = verdict %in% c("most_stale", "all_stale"), text = text,
    age_hours = age_hours, is_stale = is_stale, no_obs = no_obs,
    n_stale = n_stale, n_total = n_total, stale_ids = stale_ids
  )
}

#' What Happened to the Weekly Email in This Run?
#'
#' Reads the value of the pipeline target `email_sent`. The result goes into a
#' public issue, so the mail server's own message, which can name the account,
#' is not repeated.
#'
#' @param result Value of `email_sent`, or anything else if it could not be read.
#' @return List with `status`, `reason` (one line) and `sent_on` (the UTC day of
#'   the send, to be recorded; empty unless the status is `"sent"`). Two statuses
#'   are good: `"sent"`, and `"not_due"` (the last email is less than a week
#'   old), which is also given when the pipeline did not get as far as the email
#'   in such a week. The others are `"held_unknown"` (the day of the last email
#'   could not be read), `"held_period"` (the report no longer covers the right
#'   days), `"blocked_stale"`, `"error"` (the send failed),
#'   `"preview"` (no credentials), `"not_run"` (the result is from an earlier
#'   run) and `"unknown"`.
#' @noRd
email_delivery_status <- function(result) {
  known <- c("sent", "not_due", "held_unknown", "held_period", "blocked_stale", "error", "preview")
  status <- if (is.list(result)) result$status
  if (!is.character(status) || length(status) != 1L || !status %in% known) {
    status <- "unknown"
  } else if (!identical(result$run, weekly_email_run_id())) {
    status <- "not_run"
  }
  sent_on <- ""
  if (status == "sent") {
    time <- result$time
    if (inherits(time, "POSIXct") && length(time) == 1L && !is.na(time)) {
      sent_on <- format(time, "%Y-%m-%d", tz = "UTC")
    } else {
      status <- "unknown"
    }
  }
  # No result of this run: if no email was due, none was missed
  due <- weekly_email_due()
  if (status %in% c("not_run", "unknown") && due$verdict == "not_due") {
    return(list(status = "not_due", reason = due$reason, sent_on = ""))
  }
  reason <- switch(
    status,
    sent = "sent",
    not_due = ,
    held_unknown = ,
    held_period = ,
    blocked_stale = as.character(result$reason),
    error = "the mail server refused the message or could not be reached; the run log has the error",
    preview = "no mail credentials were available, so only a preview was saved",
    not_run = "the pipeline did not get as far as the email in this run",
    unknown = "the email status could not be read"
  )
  reason <- trimws(gsub("[[:space:]]+", " ", paste(cli::ansi_strip(reason), collapse = " ")))
  list(status = status, reason = reason, sent_on = sent_on)
}

#' Validate Email Data Freshness
#'
#' Checks that the newest observation of each station is recent enough to
#' send the weekly email. The age of a station is the age of its newest
#' observation over all time (not just inside the report window). A station
#' with no observation at all has no age and counts as stale.
#'
#' The email is refused (an error) when more than half of the stations are
#' stale; fewer stale stations give a warning that names them. The guard
#' stops the email only: callers decide what else happens.
#'
#' @param ingestion_stats Tibble with `station_id` and `latest` columns,
#'   where `latest` is the newest observation of the station (`NA` if none)
#' @param max_stale_hours Maximum acceptable age of data in hours (default: 96)
#'
#' @return ingestion_stats (invisibly), or aborts if more than half of the
#'   stations are stale
#' @examples
#' stats <- tibble::tibble(
#'   station_id = c("M2", "M3"),
#'   latest = Sys.time() - c(1, 2) * 3600
#' )
#' validate_email_freshness(stats)
#' @export
validate_email_freshness <- function(ingestion_stats, max_stale_hours = 96) {
  fresh <- email_freshness(ingestion_stats, max_stale_hours)
  if (fresh$verdict == "no_data") {
    cli::cli_abort(c(
      "x" = "No ingestion statistics available.",
      "i" = "The database may be empty or the lookback window too narrow."
    ))
  }

  age_hours <- fresh$age_hours
  no_obs <- fresh$no_obs
  n_stale <- fresh$n_stale
  n_total <- fresh$n_total
  stale_ids <- fresh$stale_ids
  detail <- c(
    "i" = "Stale stations: {paste(stale_ids, collapse = ', ')}",
    if (any(no_obs)) {
      c("i" = "No observation at all: {paste(ingestion_stats$station_id[no_obs], collapse = ', ')}")
    }
  )

  if (fresh$refused) {
    headline <- if (fresh$verdict == "all_stale") {
      "ALL stations have stale data (> {max_stale_hours}h old, or no observation)."
    } else {
      "{n_stale} of {n_total} stations have stale data (> {max_stale_hours}h old, or no observation): more than half."
    }
    cli::cli_abort(c(
      "x" = headline,
      if (any(!no_obs)) {
        c("i" = "Oldest: {round(max(age_hours, na.rm = TRUE), 1)} hours.")
      },
      detail,
      "i" = "Check that data_update target ran successfully before email generation."
    ))
  }

  if (n_stale > 0) {
    cli::cli_warn(c(
      "!" = "{n_stale}/{n_total} stations have data > {max_stale_hours}h old.",
      detail
    ))
  }

  invisible(ingestion_stats)
}

#' HTML note naming stations that have stopped reporting
#'
#' Computed from the newest observation of each station, never typed: it
#' lists every station older than `max_stale_hours` (or with no observation)
#' with the date of its last observation and how long ago that was.
#'
#' @param ing `ingestion_stats` from [generate_weekly_summary()].
#' @param max_stale_hours Age in hours above which a station is an outage.
#' @return A string of HTML, empty when no station is an outage.
#' @noRd
email_outage_note <- function(ing, max_stale_hours = formals(validate_email_freshness)$max_stale_hours) {
  if (is.null(ing) || nrow(ing) == 0) {
    return("")
  }
  age_h <- as.numeric(difftime(ing$report_composed[1], ing$latest, units = "hours"))
  out <- is.na(age_h) | age_h > max_stale_hours
  if (!any(out)) {
    return("")
  }
  items <- vapply(which(out), function(i) {
    if (is.na(age_h[i])) {
      paste0("<li><strong>", ing$station_id[i], "</strong>: no observation in the database.</li>")
    } else {
      paste0(
        "<li><strong>No observation from ", ing$station_id[i], " since ",
        format(ing$latest[i], "%Y-%m-%d"), "</strong> (",
        floor(age_h[i] / 24), " days ago).</li>"
      )
    }
  }, character(1))
  paste0(
    "<p style='color:#dc3545;'><strong>Outage:</strong> ",
    "stations whose newest observation is more than ", max_stale_hours,
    " hours old.</p><ul>", paste(items, collapse = ""), "</ul>"
  )
}

#' Generate Weekly Summary Statistics
#'
#' @description
#' Compares recent data against historical averages to identify trends
#' and anomalies. Optionally includes data ingestion statistics. The report ends
#' with yesterday (UTC) and is compared with the same number of days before it;
#' the names `current_week`, `previous_week` and `week_over_week` are kept
#' whatever that number is.
#'
#' @param db_path Path to DuckDB database
#' @param lookback_days Number of days to analyze (default: 7)
#' @param qc_filter QC flag filter: `1` = flag 1 (good) only, `0` = flag 0 (not
#'   checked) only, `NULL` (default) = usable rows, i.e. flag 0 or 1 ([qc_is_usable()]).
#' @param update_result Optional result from incremental_update() containing ingestion stats
#'
#' @return List containing summary statistics and comparisons
#'
#' @export
generate_weekly_summary <- function(
    db_path = "inst/extdata/irish_buoys.duckdb",
    lookback_days = 7,
    qc_filter = NULL,
    update_result = NULL
) {

  con <- connect_duckdb(db_path = db_path)

  on.exit(DBI::dbDisconnect(con))

  current_date <- utc_today()
  start_date <- current_date - lookback_days

  # Helper: apply QC filter to a lazy table reference
  apply_qc <- function(tbl_ref, qc = qc_filter) {
    if (!is.null(qc)) {
      tbl_ref |> dplyr::filter(.data$qc_flag == !!qc)
    } else {
      qc_filter_usable(tbl_ref)
    }
  }

  # All rows up to the end of the period, with suspected sensor faults left out
  # (R/wave_faults.R): Hmax is NA in a fault episode, Hs is NA in a repeated
  # record and where no sea can have it. The whole wave record is read (the periods, directions and spread
  # too), because without it a repeated record is found only after 24 rows, and
  # all weeks are flagged together so that an episode is seen from its start.
  # Rows are only marked, never dropped.
  start_time <- as.POSIXct(start_date, tz = "UTC")
  end_time <- as.POSIXct(current_date, tz = "UTC")
  obs <- buoy_tbl(con) |>
    dplyr::filter(.data$time < !!end_time) |>
    apply_qc() |>
    dplyr::select(
      "station_id", "time", "wave_height", "wave_period", "hmax", "tp",
      "mean_wave_direction", "thtp", "sprtp", "wind_speed", "air_temperature",
      "sea_temperature"
    ) |>
    dplyr::collect()
  obs$time <- as.POSIXct(obs$time, tz = "UTC")
  obs <- mask_wave_faults(obs)
  week_obs <- dplyr::filter(obs, .data$time >= !!start_time)

  # Mean and highest of the readings there are; NA when there is none
  avg <- function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
  peak <- function(x) if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE)

  # Current week statistics.
  # MANDATORY: start from canonical station list, left-join data.
  # Stations with zero recent observations must appear as NA / "offline".
  # See rule: never-drop-missing-stations.
  all_stations <- get_station_info()

  current_week_data <- week_obs |>
    dplyr::group_by(.data$station_id) |>
    dplyr::summarise(
      avg_wave_height = avg(.data$wave_height),
      # Peak of the hourly significant wave height (Hs), NOT the highest
      # single wave; that is `max_hmax`.
      max_wave_height = peak(.data$wave_height),
      avg_wind_speed = avg(.data$wind_speed),
      max_wind_speed = peak(.data$wind_speed),
      avg_air_temp = avg(.data$air_temperature),
      avg_sea_temp = avg(.data$sea_temperature),
      n_observations = dplyr::n(),
      max_hmax = peak(.data$hmax),
      .groups = "drop"
    )

  current_week <- all_stations |>
    dplyr::select("station_id") |>
    dplyr::left_join(current_week_data, by = "station_id") |>
    dplyr::mutate(
      n_observations = tidyr::replace_na(n_observations, 0L),
      status = dplyr::if_else(n_observations == 0L, "offline", "reporting")
    )

  # The same number of days just before
  prev_week <- obs |>
    dplyr::filter(
      .data$time >= !!as.POSIXct(start_date - lookback_days, tz = "UTC"),
      .data$time < !!start_time
    ) |>
    dplyr::group_by(.data$station_id) |>
    dplyr::summarise(
      avg_wave_height = avg(.data$wave_height),
      max_wave_height = peak(.data$wave_height),
      avg_wind_speed = avg(.data$wind_speed),
      max_wind_speed = peak(.data$wind_speed),
      avg_air_temp = avg(.data$air_temperature),
      .groups = "drop"
    )

  # Historical averages for this time of year
  current_week_num <- as.integer(format(current_date, "%W"))
  historical <- obs |>
    dplyr::filter(.data$time < !!start_time) |>
    dplyr::mutate(week_num = as.integer(format(.data$time, "%W"))) |>
    dplyr::filter(.data$week_num == !!current_week_num) |>
    dplyr::group_by(.data$station_id) |>
    dplyr::summarise(
      hist_avg_wave_height = mean(.data$wave_height, na.rm = TRUE),
      p95_wave_height = stats::quantile(.data$wave_height, 0.95, na.rm = TRUE),
      hist_avg_wind_speed = mean(.data$wind_speed, na.rm = TRUE),
      p95_wind_speed = stats::quantile(.data$wind_speed, 0.95, na.rm = TRUE),
      hist_avg_air_temp = mean(.data$air_temperature, na.rm = TRUE),
      hist_avg_sea_temp = mean(.data$sea_temperature, na.rm = TRUE),
      .groups = "drop"
    )

  # Check for extreme events — three separate dplyr queries bound together
  # Thresholds and event labels come from `.email_rules` (one home); the
  # email text is built from the same constants. The rogue-wave limits are
  # those of rogue_wave_rule(). `value` is the single
  # measure of the event type; `hs` is the significant wave height each
  # event was judged against (rogue waves need it to be interpretable).
  hw_threshold <- .email_rules$high_waves$threshold
  sw_threshold <- .email_rules$storm_winds$threshold

  high_waves <- week_obs |>
    dplyr::filter(.data$wave_height > !!hw_threshold) |>
    dplyr::transmute(
      station_id = .data$station_id,
      time = .data$time,
      event_type = .email_rules$high_waves$event_type,
      value = .data$wave_height,
      hs = .data$wave_height
    )

  storm_winds <- week_obs |>
    dplyr::filter(.data$wind_speed > !!sw_threshold) |>
    dplyr::transmute(
      station_id = .data$station_id,
      time = .data$time,
      event_type = .email_rules$storm_winds$event_type,
      value = .data$wind_speed,
      hs = .data$wave_height
    )

  # Rogue waves: the one rule of the package. Hmax is already NA in a
  # sensor-fault episode, so such a row is counted as left out, never listed.
  rogue_waves <- week_obs |>
    dplyr::filter(is_rogue_wave(.data$hmax, .data$wave_height, .data$wave_fault)) |>
    dplyr::transmute(
      station_id = .data$station_id,
      time = .data$time,
      event_type = .email_rules$rogue_wave$event_type,
      value = .data$hmax,
      hs = .data$wave_height
    )

  # Readings left out, per station: Hmax readings in an episode, those among
  # them that met the rogue-wave rule, and Hs readings.
  left_out <- summarise_wave_faults(week_obs)
  left_out <- left_out[match(all_stations$station_id, left_out$station_id), ]
  suspect_readings <- data.frame(
    station_id = all_stations$station_id,
    n_flagged = dplyr::coalesce(left_out$n_hmax_left_out, 0L),
    n_rogue_excluded = dplyr::coalesce(left_out$n_rogue_left_out, 0L),
    n_hs_left_out = dplyr::coalesce(left_out$n_hs_left_out, 0L),
    stringsAsFactors = FALSE, row.names = NULL
  )

  extremes <- dplyr::bind_rows(high_waves, storm_winds, rogue_waves) |>
    dplyr::arrange(dplyr::desc(.data$time))

  # Ingestion stats: new records per station in the period.
  # MANDATORY: canonical station list first, left-join data.
  report_composed <- Sys.time()
  ingestion_data <- buoy_tbl(con) |>
    dplyr::filter(
      .data$time >= !!as.POSIXct(start_date, tz = "UTC"),
      .data$time < !!as.POSIXct(current_date, tz = "UTC")
    ) |>
    dplyr::group_by(.data$station_id) |>
    dplyr::summarise(
      new_records = dplyr::n(),
      earliest = min(.data$time, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::collect()

  # Newest observation of each station over ALL time (irishbuoys#113): a
  # station silent for months must show as an outage, not as "no data in the
  # window". A station with no observation at all stays NA.
  newest_data <- buoy_tbl(con) |>
    dplyr::group_by(.data$station_id) |>
    dplyr::summarise(latest = max(.data$time, na.rm = TRUE), .groups = "drop") |>
    dplyr::collect()

  ingestion_stats <- all_stations |>
    dplyr::select("station_id") |>
    dplyr::left_join(ingestion_data, by = "station_id") |>
    dplyr::left_join(newest_data, by = "station_id") |>
    dplyr::mutate(
      new_records = tidyr::replace_na(new_records, 0L),
      report_composed = report_composed,
      staleness_hours = dplyr::if_else(
        is.na(.data$latest),
        Inf,  # no data = infinitely stale
        round(as.numeric(difftime(report_composed, .data$latest, units = "hours")), 1)
      ),
      staleness_alert = .data$staleness_hours > 18,
      status = dplyr::if_else(new_records == 0L, "offline", "reporting")
    ) |>
    dplyr::arrange(.data$station_id)

  # The freshness guard (validate_email_freshness) runs where the email is
  # sent (plan_email_report.R, generate_and_send_summary(), email_preview.R),
  # so a refused email never stops this summary, the pipeline or the site. The
  # email itself names every station that has stopped reporting.
  if (nrow(ingestion_stats) == 0) {
    cli::cli_warn(c(
      "!" = "No ingestion data found in lookback window.",
      "i" = "Email may contain stale data. Check that the database has recent records."
    ))
  }

  # Database totals
  db_stats <- tryCatch(
    get_database_stats(con),
    error = function(e) NULL
  )

  # Data coverage analysis
  data_coverage <- tryCatch(
    compute_data_coverage(con, start_date, current_date),
    error = function(e) {
      cli::cli_warn("Failed to compute data coverage: {e$message}")
      NULL
    }
  )

  # Combine results
  summary <- list(
    current_week = current_week,
    previous_week = prev_week,
    historical = historical,
    extreme_events = extremes,
    suspect_readings = suspect_readings,
    ingestion_stats = ingestion_stats,
    data_coverage = data_coverage,
    db_stats = db_stats,
    update_result = update_result,
    report_date = current_date,
    period = list(start = start_date, end = current_date - 1)
  )

  # Calculate changes
  if (nrow(current_week) > 0 && nrow(prev_week) > 0) {
    comparison <- merge(current_week, prev_week,
                       by = "station_id", suffixes = c("_current", "_prev"))

    comparison$wave_change_pct <- round(
      100 * (comparison$avg_wave_height_current - comparison$avg_wave_height_prev) /
        comparison$avg_wave_height_prev, 1)

    comparison$wind_change_pct <- round(
      100 * (comparison$avg_wind_speed_current - comparison$avg_wind_speed_prev) /
        comparison$avg_wind_speed_prev, 1)

    summary$week_over_week <- comparison
  }

  return(summary)
}

#' Create HTML Email Summary
#'
#' @description
#' Formats the weekly summary as an HTML email using blastula. The email is
#' `r weekly_email_rule_text()`.
#'
#' @param summary Summary object from generate_weekly_summary()
#'
#' @return blastula email object
#'
#' @export
create_email_summary <- function(summary) {

  n_days <- email_period_days(summary$period)
  last_days <- paste0("the last ", n_days, " days")
  left_out <- summary$days_left_out
  left_out_note <- if (is.null(left_out)) {
    ""
  } else {
    paste0(
      "<p style='color:#dc3545;'><strong>Days in no email:</strong> the last email was sent on ",
      left_out$start, ". A report covers at most ", n_days, " days, so ", left_out$start,
      " to ", left_out$end, " are left out.</p>"
    )
  }

  # Readings left out as suspected sensor faults: stated wherever a figure that
  # depends on them appears (rogue-wave table, highest-Hmax line).
  suspect <- summary$suspect_readings
  rogue_left_out <- if (is.null(suspect)) 0L else sum(suspect$n_rogue_excluded)
  rogue_note <- wave_fault_note(rogue_left_out, "the rogue-wave table")
  rogue_note <- if (nzchar(rogue_note)) {
    paste0("<p><small>", rogue_note, "</small></p>")
  } else {
    ""
  }
  suspect_n <- if (is.null(suspect)) {
    stats::setNames(integer(), character())
  } else {
    stats::setNames(suspect$n_flagged, suspect$station_id)
  }
  hs_out_n <- if (is.null(suspect$n_hs_left_out)) {
    stats::setNames(integer(), character())
  } else {
    stats::setNames(suspect$n_hs_left_out, suspect$station_id)
  }

  # Extreme events: one table per event type, each column a single measure
  # with its unit in the header. Newest first, capped at
  # .email_max_events_per_table per table with an explicit "N of M" line.
  extreme_text <- if (nrow(summary$extreme_events) > 0) {
    evt <- summary$extreme_events
    known <- vapply(.email_rules, function(r) r$event_type, character(1))
    n_other <- sum(is.na(evt$event_type) | !evt$event_type %in% known)
    other_note <- if (n_other > 0) {
      paste0(
        "<p><small>", n_other, " event(s) of an unrecognised type are not ",
        "shown.</small></p>"
      )
    } else {
      ""
    }
    paste0(
      "<p>Events from ", last_days, ", newest first. Times are in UTC ",
      "(Coordinated Universal Time). Column headings link to their ",
      "definitions on the dashboard.</p>",
      email_event_table(evt, "high_waves", n_days),
      email_event_table(evt, "storm_winds", n_days),
      email_event_table(evt, "rogue_wave", n_days),
      rogue_note,
      other_note
    )
  } else {
    paste0(
      "<p>No extreme events detected in ", last_days, " (High Waves: significant ",
      "wave height, Hs, above ", .email_rules$high_waves$threshold, " ",
      .email_rules$high_waves$unit, "; Storm Winds: wind speed above ",
      .email_rules$storm_winds$threshold, " ", .email_rules$storm_winds$unit,
      " (kn = knots); Rogue Wave: maximum wave height, Hmax, more than ",
      rogue_wave_rule()$ratio, " times Hs and Hs at least ",
      rogue_wave_rule()$min_hs, " ", .email_rules$rogue_wave$unit,
      ").</p>", rogue_note
    )
  }

  # Format station statistics — join with coverage for missing_hours, sort desc
  stats_df <- summary$current_week
  if (!is.null(summary$data_coverage) &&
      "coverage" %in% names(summary$data_coverage)) {
    cov_df <- summary$data_coverage$coverage[, c("station_id", "missing_hours")]
    stats_df <- merge(stats_df, cov_df, by = "station_id", all.x = TRUE)
    # Offline stations first, then by missing_hours descending
    is_offline <- is.na(stats_df$n_observations) | stats_df$n_observations == 0L
    stats_df <- stats_df[order(!is_offline, -stats_df$missing_hours, -stats_df$max_wave_height), ]
  } else if (nrow(stats_df) > 0) {
    stats_df$missing_hours <- NA_real_
  }

  station_stats <- if (nrow(stats_df) == 0) {
    paste0("<p>No station data available for ", last_days, ".</p>")
  } else {
    paste(apply(stats_df, 1, function(row) {
    n_obs <- as.integer(row["n_observations"])
    is_offline <- is.na(n_obs) || n_obs == 0L

    # Offline stations get a prominent red banner, not NA metrics
    if (is_offline) {
      return(paste0(
        "<h3 style='color:#dc3545;'>Station ", row["station_id"],
        " — OFFLINE</h3>",
        "<p style='color:#dc3545;font-weight:bold;'>",
        "No observations received in ", last_days, ". ",
        "Station may be offline or ERDDAP data unavailable.</p>"
      ))
    }

    missing_li <- if (!is.na(row["missing_hours"])) {
      # hours per 7 days, so that the colours mean the same for a longer period
      mh <- as.numeric(row["missing_hours"]) * 7 / n_days
      mh_style <- if (is.na(mh) || mh > 150) {
        "color:#dc3545;font-size:1.4em;font-weight:bold;"
      } else if (mh > 100) {
        "color:#dc3545;font-size:1.2em;font-weight:bold;"
      } else if (mh > 50) {
        "color:#ff8800;font-size:1.1em;font-weight:bold;"
      } else if (mh > 0) {
        "color:#ffc107;font-weight:bold;"
      } else {
        "color:#28a745;"
      }
      paste0("<li style='", mh_style, "'>Missing Hours: ", row["missing_hours"], "</li>")
    } else {
      ""
    }

    fmt <- function(x, digits = 2) {
      v <- suppressWarnings(as.numeric(x))
      if (is.na(v)) return("N/A")
      round(v, digits)
    }

    n_susp <- suspect_n[trimws(as.character(row["station_id"]))]
    susp_li <- if (length(n_susp) == 1L && !is.na(n_susp) && n_susp > 0L) {
      paste0(
        "<li>", wave_fault_note(n_susp, "the highest-Hmax figure"), "</li>"
      )
    } else {
      ""
    }
    n_hs <- hs_out_n[trimws(as.character(row["station_id"]))]
    hs_li <- if (length(n_hs) == 1L && !is.na(n_hs) && n_hs > 0L) {
      paste0(
        "<li>", n_hs, " Hs ", if (n_hs == 1L) "reading" else "readings",
        " left out of the Hs figures (an unchanged repeat of the whole wave ",
        "record, an Hs of 0, or one too steep for any sea).</li>"
      )
    } else {
      ""
    }

    paste0(
      "<h3>Station ", row["station_id"], "</h3>",
      "<ul>",
      missing_li,
      "<li>Observations: ", n_obs, "</li>",
      "<li>Peak significant wave height (Hs): ", fmt(row["max_wave_height"]), " m</li>",
      "<li>Highest single wave (Hmax): ", fmt(row["max_hmax"]), " m</li>",
      susp_li,
      "<li>Average Wave Height: ", fmt(row["avg_wave_height"]), " m</li>",
      hs_li,
      "<li>Average Wind Speed: ", fmt(row["avg_wind_speed"], 1), " knots</li>",
      "<li>Air Temperature: ", fmt(row["avg_air_temp"], 1), " C</li>",
      "<li>Sea Temperature: ", fmt(row["avg_sea_temp"], 1), " C</li>",
      "</ul>"
    )
  }), collapse = "")
  }

  # Format ingestion stats table with staleness
  ingestion_text <- if (!is.null(summary$ingestion_stats) && nrow(summary$ingestion_stats) > 0) {
    ing <- summary$ingestion_stats
    ing_rows <- paste(vapply(seq_len(nrow(ing)), function(i) {
      row <- ing[i, ]
      stale_color <- if (isTRUE(row$staleness_alert)) "#dc3545" else "#28a745"
      stale_label <- if (isTRUE(row$staleness_alert)) {
        paste0("<strong style='color:", stale_color, "'>", row$staleness_hours, "h STALE</strong>")
      } else {
        paste0("<span style='color:", stale_color, "'>", row$staleness_hours, "h</span>")
      }
      paste0(
        "<tr><td>", row$station_id, "</td>",
        "<td>", format(row$new_records, big.mark = ","), "</td>",
        "<td>", if (is.na(row$earliest)) "-" else format(row$earliest, "%Y-%m-%d %H:%M"), "</td>",
        "<td>", if (is.na(row$latest)) "none" else format(row$latest, "%Y-%m-%d %H:%M"), "</td>",
        "<td>", stale_label, "</td></tr>"
      )
    }, character(1)), collapse = "")

    composed_ts <- format(ing$report_composed[1], "%Y-%m-%d %H:%M:%S %Z")
    paste0(
      "<p><small>Report composed: <strong>", composed_ts, "</strong>. ",
      "Latest = the station's newest observation ever; Staleness = hours since then. ",
      "<span style='color:#dc3545'>Alert</span> if &gt; 18h.</small></p>",
      email_outage_note(ing),
      "<table border='1' style='border-collapse: collapse;'>",
      "<tr><th>Station</th><th>New Records</th><th>Earliest</th>",
      "<th>Latest</th><th>Staleness</th></tr>",
      ing_rows,
      "</table>"
    )
  } else {
    "<p>No new records ingested.</p>"
  }

  # Format database totals
  db_totals_text <- if (!is.null(summary$db_stats)) {
    stats <- summary$db_stats
    paste0(
      "<p><strong>Dataset Totals:</strong> ",
      format(stats$total_records, big.mark = ","), " records, ",
      round(stats$db_size_mb, 1), " MB</p>"
    )
  } else {
    ""
  }

  # Format data coverage section
  coverage_text <- if (!is.null(summary$data_coverage)) {
    cov <- summary$data_coverage$coverage
    gaps <- summary$data_coverage$gaps

    # Coverage table with color coding
    cov_rows <- paste(vapply(seq_len(nrow(cov)), function(i) {
      row <- cov[i, ]
      pct <- row$coverage_pct
      color <- if (isTRUE(pct >= 90)) "#28a745"
               else if (isTRUE(pct >= 80)) "#ffc107"
               else "#dc3545"
      paste0(
        "<tr><td>", row$station_id, "</td>",
        "<td>", row$expected_hours, "</td>",
        "<td>", row$actual_hours, "</td>",
        "<td style='color:", color, "; font-weight:bold'>", row$coverage_pct, "%</td>",
        "<td>", row$missing_hours, "</td></tr>"
      )
    }, character(1)), collapse = "")

    cov_table <- paste0(
      "<p><small>Coverage = distinct hours with observations / expected ",
      "<a href='https://en.wikipedia.org/wiki/Hourly'>hourly</a> observations. ",
      "Source: <a href='https://erddap.marine.ie/'>Marine Institute ERDDAP</a></small></p>",
      "<table border='1' style='border-collapse: collapse;'>",
      "<tr><th>Station</th><th>Expected Hours</th><th>Actual Hours</th>",
      "<th>Coverage</th><th>Missing Hours</th></tr>",
      cov_rows,
      "</table>"
    )

    # Gaps sub-table
    gaps_table <- if (nrow(gaps) > 0) {
      gap_rows <- paste(vapply(seq_len(nrow(gaps)), function(i) {
        row <- gaps[i, ]
        paste0(
          "<tr><td>", row$station_id, "</td>",
          "<td>", format(row$gap_start, "%Y-%m-%d %H:%M"), "</td>",
          "<td>", format(row$gap_end, "%Y-%m-%d %H:%M"), "</td>",
          "<td>", row$gap_hours, "h</td></tr>"
        )
      }, character(1)), collapse = "")

      paste0(
        "<h3>Significant Gaps (&ge; 6 hours)</h3>",
        "<p><small>Within the report period; a gap that touches its start or ",
        "end may be longer.</small></p>",
        "<table border='1' style='border-collapse: collapse;'>",
        "<tr><th>Station</th><th>Gap Start</th><th>Gap End</th><th>Duration</th></tr>",
        gap_rows,
        "</table>"
      )
    } else {
      "<p>No significant gaps (&ge; 6 hours) detected.</p>"
    }

    paste0(cov_table, gaps_table)
  } else {
    ""
  }

  # Create email body
  email_body <- paste0(
    "<div style='font-size:18px;'>",
    "<h1>Irish Weather Buoy Network - Summary of ", n_days, " Days</h1>",
    "<p><strong>Report Period:</strong> ",
    summary$period$start, " to ", summary$period$end, " (", n_days, " days)</p>",
    left_out_note,
    "<p><small>This email is ", weekly_email_rule_text(), ".</small></p>",

    "<details open>",
    "<summary style='cursor:pointer;font-size:1.3em;font-weight:bold;'>", email_link(paste("Data Ingestion in the Last", n_days, "Days"), "ingestion"), "</summary>",
    ingestion_text,
    db_totals_text,
    "</details>",

    "<details>",
    "<summary style='cursor:pointer;font-size:1.3em;font-weight:bold;'>", email_link("Data Coverage &amp; Gaps", "coverage"), "</summary>",
    coverage_text,
    "</details>",

    "<details>",
    "<summary style='cursor:pointer;font-size:1.3em;font-weight:bold;'>Changes from the Previous ", n_days, " Days</summary>",
    "<p><small>Averages of ", last_days, " against those of the ", n_days, " days before. ",
    "No dashboard section shows this, so the heading has no link.</small></p>",
    if (!is.null(summary$week_over_week) && nrow(summary$week_over_week) > 0) {
      paste0(
        "<table border='1' style='border-collapse: collapse;'>",
        "<tr><th>Station</th><th>Wave Height Change</th><th>Wind Speed Change</th></tr>",
        paste(apply(summary$week_over_week[, c("station_id", "wave_change_pct", "wind_change_pct")], 1,
          function(row) {
            wv <- suppressWarnings(as.numeric(row[2]))
            wn <- suppressWarnings(as.numeric(row[3]))
            if (is.na(wv) || is.na(wn)) {
              return(paste0(
                "<tr><td>", row[1], "</td>",
                "<td style='color:#999;'>N/A</td>",
                "<td style='color:#999;'>N/A</td></tr>"
              ))
            }
            wave_color <- if (wv > 0) "red" else "green"
            wind_color <- if (wn > 0) "red" else "green"
            paste0(
              "<tr><td>", row[1], "</td>",
              "<td style='color:", wave_color, "'>", row[2], "%</td>",
              "<td style='color:", wind_color, "'>", row[3], "%</td></tr>"
            )
          }), collapse = ""),
        "</table>"
      )
    } else {
      paste0("<p>No data from the ", n_days, " days before to compare with.</p>")
    },

    "</details>",

    "<details>",
    "<summary style='cursor:pointer;font-size:1.3em;font-weight:bold;'>", email_link("Rogue &amp; High Waves", "rogue_wave"), "</summary>",
    extreme_text,
    "</details>",

    "<details>",
    "<summary style='cursor:pointer;font-size:1.3em;font-weight:bold;'>", email_link("Station Statistics", "station_stats"), "</summary>",
    station_stats,
    "</details>",

    "</div>",
    "<hr>",
    "<p><small>Generated on ", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), " by the ",
    "<a href='", .dashboard_base_url, "'>irishbuoys</a> R package ",
    "(<a href='https://github.com/JohnGavin/irishbuoys'>source on GitHub</a>).</small></p>",
    "<p><small>Data source: <a href='https://erddap.marine.ie/'>Marine Institute ERDDAP Server</a></small></p>",
    "<p><small><em>Disclaimer: irishbuoys is an independent open-source project. ",
    "It is not affiliated with, endorsed by, or part of the Marine Institute ",
    "or the Irish Weather Buoy Network.</em></small></p>"
  )

  # Create email using blastula
  email <- blastula::compose_email(
    body = blastula::md(email_body),
    footer = blastula::md(paste0(
      "Automated report from the ",
      "[irishbuoys](", .dashboard_base_url, ") R package ",
      "([GitHub](https://github.com/JohnGavin/irishbuoys)). ",
      "This is an independent open-source project, not affiliated with the Marine Institute ",
      "or the Irish Weather Buoy Network."
    ))
  )

  return(email)
}

#' Generate and Send Summary Email
#'
#' @description
#' Main function to generate summary and send via email.
#' Requires GMAIL_USERNAME and GMAIL_APP_PASSWORD environment variables.
#' Stops with an error, and sends nothing, when the data is too old
#' (see [validate_email_freshness()]). It sends at every call and covers the last
#' `r .weekly_email_days` days: the limit of one email a week, and the days since the
#' last one, are applied by the pipeline (`data-update.yml`), not here.
#'
#' @param recipient Email recipient (default from GMAIL_USERNAME env var)
#' @param sender Email sender (default from GMAIL_USERNAME env var)
#'
#' @export
generate_and_send_summary <- function(
    recipient = Sys.getenv("GMAIL_USERNAME"),
    sender = Sys.getenv("GMAIL_USERNAME")
) {

  cli::cli_h1("Generating Weekly Summary")

  # Generate summary
  summary <- generate_weekly_summary()

  # Refuse stale data before anything is composed or sent
  validate_email_freshness(summary$ingestion_stats)

  # Create email
  email <- create_email_summary(summary)

  # Add subject line
  subject <- email_subject(summary$period)

  # Check if we have Gmail credentials
  gmail_user <- Sys.getenv("GMAIL_USERNAME")
  gmail_pass <- Sys.getenv("GMAIL_APP_PASSWORD")

  if (nzchar(gmail_user) && nzchar(gmail_pass)) {
    cli::cli_alert_info("Sending email to {recipient}")

    # Create SMTP credentials for Gmail
    creds <- blastula::creds_envvar(
      user = gmail_user,
      pass_envvar = "GMAIL_APP_PASSWORD",
      host = "smtp.gmail.com",
      port = 465,
      use_ssl = TRUE
    )

    # Send email
    tryCatch({
      blastula::smtp_send(
        email = email,
        to = recipient,
        from = sender,
        subject = subject,
        credentials = creds
      )
      cli::cli_alert_success("Email sent successfully")
    }, error = function(e) {
      cli::cli_alert_danger("Failed to send email: {e$message}")
      # Save email to file as backup
      html_file <- file.path(tempdir(), paste0("email_summary_", Sys.Date(), ".html"))
      writeLines(as.character(email), html_file)
      cli::cli_alert_info("Email saved to {html_file}")
    })
  } else {
    cli::cli_alert_warning("Gmail credentials not configured (set GMAIL_USERNAME and GMAIL_APP_PASSWORD)")
    # Save to file instead
    html_file <- file.path(tempdir(), paste0("email_summary_", Sys.Date(), ".html"))
    writeLines(as.character(email), html_file)
    cli::cli_alert_info("Summary saved to {html_file}")
  }

  return(invisible(summary))
}