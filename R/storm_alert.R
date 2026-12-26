#' Storm Alert Functions
#'
#' @description
#' Functions for fetching wind forecasts from Open-Meteo, detecting storm events,
#' and sending email alerts when storm-force sustained wind (Beaufort 10 or more,
#' 48 knots or more by default) is forecast. Gusts never trigger the alert.
#'
#' @name storm_alert
#' @keywords internal
NULL

# The one home of the Beaufort scale. Lower edge, in knots, of Beaufort force
# 1 to 12 (force 0 is everything below the first edge). Buoy wind speed and
# gust are in knots (ERDDAP metadata; get_data_dictionary()). Every
# classification of a wind speed, the Beaufort table on the analysis page
# and the storm-alert wording derive from this vector.
.ib_beaufort_edges_kn <- c(1, 4, 7, 11, 17, 22, 28, 34, 41, 48, 56, 64)

# Beaufort force names, force 0 to 12
.ib_beaufort_names <- c(
  "Calm", "Light Air", "Light Breeze", "Gentle Breeze",
  "Moderate Breeze", "Fresh Breeze", "Strong Breeze",
  "Near Gale", "Gale", "Strong Gale", "Storm",
  "Violent Storm", "Hurricane Force"
)

# The one home of the storm-alert threshold, in knots of sustained wind
# (Beaufort 10, "Storm", is 48 kn and above). Change this one number to change
# the alert: the email wording, the heading and the Hours column are derived
# from it, and the workflow carries no copy of it.
.storm_alert_default_threshold_kn <- 48

#' Storm-Alert Threshold in Knots
#'
#' Resolved in order: `threshold_knots`, the `STORM_ALERT_THRESHOLD_KNOTS`
#' environment variable, then the package default
#' (`.storm_alert_default_threshold_kn`). Only a single positive, finite number
#' is a threshold: anything else (0 would raise an alarm for every hour) gives a
#' warning and the package default.
#'
#' @param threshold_knots Numeric threshold in knots, or `NULL`.
#' @return A single number (knots).
#' @noRd
storm_alert_threshold <- function(threshold_knots = NULL) {
  default <- .storm_alert_default_threshold_kn
  usable <- function(x) {
    is.numeric(x) && length(x) == 1L && is.finite(x) && x > 0
  }
  if (!is.null(threshold_knots)) {
    if (usable(threshold_knots)) {
      return(threshold_knots)
    }
    cli::cli_warn(
      "Invalid storm threshold {.val {threshold_knots}}: it must be one positive number. Using the default {default} knots."
    )
    return(default)
  }
  env_val <- Sys.getenv("STORM_ALERT_THRESHOLD_KNOTS", unset = "")
  if (!nzchar(env_val)) {
    return(default)
  }
  looks_numeric <- grepl("^[0-9]+([.][0-9]+)?$", trimws(env_val))
  value <- if (looks_numeric) as.numeric(trimws(env_val)) else NA_real_
  if (!usable(value)) {
    cli::cli_warn(
      "Invalid STORM_ALERT_THRESHOLD_KNOTS={.val {env_val}}, using default {default} knots"
    )
    return(default)
  }
  value
}

# How often the buoy data is refreshed, for the email text. The home of the
# schedule is the cron line of .github/workflows/data-update.yml ('0 6 */2 * *');
# tests/testthat/test-storm-forecast.R fails when the two part.
.buoy_update_text <- "updates every second day"

# A forecast fetched longer ago than this is not mailed: it could be a value
# that the pipeline kept from an earlier run.
.storm_forecast_max_age_hours <- 6

#' Stations With No Usable Wind Forecast
#'
#' @param forecasts Tibble from [fetch_all_forecasts()].
#' @param station_info Data frame with the `station_id` of every station.
#' @return Character vector of the stations with no wind value at all, because
#'   the request failed or came back empty.
#' @noRd
stations_without_forecast <- function(forecasts, station_info = get_station_info()) {
  answered <- forecasts$station_id[!is.na(forecasts$wind_speed_kn)]
  setdiff(station_info$station_id, answered)
}

#' Is Any Part of a Forecast Too Old to Mail as New?
#'
#' @inheritParams stations_without_forecast
#' @return `TRUE` when a row was fetched more than
#'   `.storm_forecast_max_age_hours` ago, or has no fetch time.
#' @noRd
storm_forecast_is_stale <- function(forecasts) {
  fetched <- forecasts$forecast_fetched_at
  if (is.null(fetched) || anyNA(fetched)) {
    return(TRUE)
  }
  age <- as.numeric(difftime(Sys.time(), fetched, units = "hours"))
  any(age > .storm_forecast_max_age_hours)
}

#' Convert Wind Speed in Knots to Beaufort Scale
#'
#' @description
#' Vectorized conversion from wind speed in knots to the Beaufort scale (0-12).
#' This is the one definition of the Beaufort classes in the package; the
#' class edges are in knots, the unit of the buoy wind speed and gust
#' (see [get_data_dictionary()]).
#'
#' @param wind_speed_kn Numeric vector of wind speeds in knots. A missing
#'   speed gives a missing Beaufort number.
#'
#' @return Integer vector of Beaufort numbers (0-12); `NA` where the speed is
#'   missing.
#' @export
#' @family storm-alert
#' @examples
#' knots_to_beaufort(c(0, 5, 20, 34, 48, 64))
#' knots_to_beaufort(NA)
knots_to_beaufort <- function(wind_speed_kn) {
  if (is.logical(wind_speed_kn) && all(is.na(wind_speed_kn))) {
    wind_speed_kn <- as.numeric(wind_speed_kn)
  }
  if (!is.numeric(wind_speed_kn)) {
    cli::cli_abort(c(
      "x" = "{.arg wind_speed_kn} must be numeric, not {.cls {class(wind_speed_kn)}}.",
      "i" = "Wind speed is in knots."
    ))
  }
  # findInterval() counts the edges at or below each speed: that is the force.
  # A missing (or NaN) speed stays missing.
  as.integer(findInterval(wind_speed_kn, .ib_beaufort_edges_kn))
}

#' Beaufort number of a buoy wind speed or gust
#'
#' Classifies buoy wind speed (or gust) after checking that the data
#' dictionary gives the unit as knots, the unit the Beaufort edges are in.
#'
#' @param wind_speed_kn Numeric vector of buoy wind speeds or gusts.
#' @param dict Data dictionary, default [get_data_dictionary()].
#' @param variable Dictionary variable the values come from: `"WindSpeed"`
#'   (default) or `"Gust"`.
#' @return Integer vector as [knots_to_beaufort()].
#' @noRd
buoy_wind_beaufort <- function(wind_speed_kn, dict = get_data_dictionary(),
                               variable = "WindSpeed") {
  unit <- dict$units[dict$variable == variable]
  if (length(unit) != 1L || is.na(unit)) {
    cli::cli_abort(c(
      "x" = "The data dictionary has no unit for {.val {variable}}.",
      "i" = "Beaufort classes are in knots; the unit must be confirmed first."
    ))
  }
  if (!identical(unit, "knots")) {
    cli::cli_abort(c(
      "x" = "The data dictionary gives {.val {variable}} in {.val {unit}}, not knots.",
      "i" = "The Beaufort class edges are in knots; convert the values first."
    ))
  }
  knots_to_beaufort(wind_speed_kn)
}

# Text of the knot range of Beaufort forces `first` to `last`
.ib_beaufort_range_text <- function(first, last) {
  lower <- if (first == 0L) NA_real_ else .ib_beaufort_edges_kn[first]
  upper <- if (last >= 12L) NA_real_ else .ib_beaufort_edges_kn[last + 1L]
  if (is.na(lower)) {
    paste0("under ", upper)
  } else if (is.na(upper)) {
    paste0(lower, " or more")
  } else {
    paste0(lower, " to under ", upper)
  }
}

# First and last Beaufort force of each plot group in `.ib_beaufort_levels`
.ib_beaufort_group_forces <- list(
  c(0L, 5L), c(6L, 7L), c(8L, 9L), c(10L, 10L), c(11L, 11L), c(12L, 12L)
)

# Plot group (factor, levels `.ib_beaufort_levels`) of Beaufort numbers
beaufort_group <- function(beaufort) {
  upper <- vapply(.ib_beaufort_group_forces, `[`, integer(1), 2L)
  cut(
    beaufort,
    breaks = c(-Inf, upper[-length(upper)], Inf),
    labels = .ib_beaufort_levels,
    right = TRUE
  )
}

# Wind-speed bands (Beaufort force ranges) of the rogue-wave conditions
.ib_wind_band_forces <- list(
  c(0L, 3L), c(4L, 5L), c(6L, 7L), c(8L, 9L), c(10L, 12L)
)

#' Wind-speed band of a wind speed in knots
#'
#' @param wind_speed_kn Numeric vector in knots.
#' @return Character vector like `"Beaufort 4-5 (11 to under 22 kn)"`; `NA`
#'   where the speed is missing.
#' @noRd
wind_category_kn <- function(wind_speed_kn) {
  labels <- vapply(.ib_wind_band_forces, function(f) {
    paste0(
      "Beaufort ", f[1], "-", f[2],
      " (", .ib_beaufort_range_text(f[1], f[2]), " kn)"
    )
  }, character(1))
  upper <- vapply(.ib_wind_band_forces, `[`, integer(1), 2L)
  bf <- knots_to_beaufort(wind_speed_kn)
  as.character(cut(
    bf,
    breaks = c(-Inf, upper[-length(upper)], Inf),
    labels = labels,
    right = TRUE
  ))
}

#' Beaufort Scale Table
#'
#' @description
#' The Beaufort scale as a table in knots, built from the same class edges
#' as [knots_to_beaufort()], grouped as on the analysis page.
#'
#' @return Data frame with columns `Beaufort`, `Description`,
#'   `Wind speed (kn)` and `Sea state`.
#' @export
#' @family storm-alert
#' @examples
#' beaufort_scale_table()
beaufort_scale_table <- function() {
  sea_state <- c(
    "Ripples to moderate waves", "Large waves, whitecaps",
    "High waves, spray", "Very high waves",
    "Exceptionally high waves", "Air filled with foam"
  )
  data.frame(
    Beaufort = vapply(.ib_beaufort_group_forces, function(f) {
      if (f[1] == f[2]) as.character(f[1]) else paste0(f[1], "-", f[2])
    }, character(1)),
    Description = vapply(.ib_beaufort_group_forces, function(f) {
      first <- .ib_beaufort_names[f[1] + 1L]
      last <- .ib_beaufort_names[f[2] + 1L]
      if (f[1] == f[2]) first else paste(first, "to", last)
    }, character(1)),
    `Wind speed (kn)` = vapply(.ib_beaufort_group_forces, function(f) {
      .ib_beaufort_range_text(f[1], f[2])
    }, character(1)),
    `Sea state` = sea_state,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

#' Convert Beaufort Number to Description
#'
#' @description
#' Maps Beaufort scale integers (0-12) to standard descriptions.
#'
#' @param beaufort Integer vector of Beaufort numbers (0-12).
#'
#' @return Character vector of Beaufort descriptions.
#' @export
#' @family storm-alert
#' @examples
#' beaufort_to_description(0:12)
beaufort_to_description <- function(beaufort) {
  # Clamp to valid range and index (1-based)
  idx <- pmin(pmax(as.integer(beaufort), 0L), 12L) + 1L
  .ib_beaufort_names[idx]
}

#' Fetch Wind Forecast from Open-Meteo for a Single Station
#'
#' @description
#' Queries the Open-Meteo API for hourly wind speed and gust forecasts
#' at a given latitude/longitude. Returns an empty tibble on error.
#'
#' @param lat Latitude in decimal degrees.
#' @param lon Longitude in decimal degrees.
#' @param station_id Character station identifier (e.g. "M2").
#' @param forecast_days Integer number of forecast days (1-16, default 7).
#' @param timeout Numeric request timeout in seconds (default 30).
#'
#' @return Tibble with columns: station_id, time, wind_speed_kn, wind_gust_kn,
#'   forecast_fetched_at. Empty tibble on error.
#' @export
#' @family storm-alert
#' @examples
#' \dontrun{
#' m2 <- get_station_info()[1, ]
#' fetch_open_meteo_forecast(m2$lat, m2$lon, m2$station_id, forecast_days = 1)
#' }
fetch_open_meteo_forecast <- function(lat, lon, station_id,
                                      forecast_days = 7, timeout = 30) {
  empty_result <- tibble::tibble(
    station_id = character(),
    time = as.POSIXct(character()),
    wind_speed_kn = numeric(),
    wind_gust_kn = numeric(),
    forecast_fetched_at = as.POSIXct(character())
  )

  tryCatch({
    resp <- httr2::request("https://api.open-meteo.com/v1/forecast") |>
      httr2::req_url_query(
        latitude = lat,
        longitude = lon,
        hourly = "wind_speed_10m,wind_gusts_10m",
        wind_speed_unit = "kn",
        forecast_days = forecast_days,
        timezone = "UTC"
      ) |>
      httr2::req_timeout(timeout) |>
      httr2::req_retry(max_tries = 3, backoff = ~ 5) |>
      httr2::req_perform()

    body <- httr2::resp_body_json(resp)

    if (is.null(body$hourly) || is.null(body$hourly$time)) {
      cli::cli_warn("No hourly data returned for station {station_id}")
      return(empty_result)
    }

    times <- as.POSIXct(unlist(body$hourly$time), format = "%Y-%m-%dT%H:%M", tz = "UTC")
    wind_speed <- as.numeric(unlist(body$hourly$wind_speed_10m))
    wind_gust <- as.numeric(unlist(body$hourly$wind_gusts_10m))

    tibble::tibble(
      station_id = station_id,
      time = times,
      wind_speed_kn = wind_speed,
      wind_gust_kn = wind_gust,
      forecast_fetched_at = Sys.time()
    )
  }, error = function(e) {
    cli::cli_warn("Failed to fetch forecast for station {station_id}: {e$message}")
    empty_result
  })
}

#' Fetch Forecasts for All Buoy Stations
#'
#' @description
#' Loops over all stations from [get_station_info()] and fetches wind forecasts.
#'
#' @param station_info Data frame with station_id, lat, lon columns
#'   (default from [get_station_info()]).
#' @param forecast_days Integer number of forecast days (default 7).
#' @param timeout Numeric request timeout in seconds (default 30).
#'
#' @return Combined tibble of all station forecasts.
#' @export
#' @family storm-alert
#' @examples
#' \dontrun{
#' fetch_all_forecasts()
#' }
fetch_all_forecasts <- function(station_info = get_station_info(),
                                forecast_days = 7, timeout = 30) {
  results <- lapply(seq_len(nrow(station_info)), function(i) {
    row <- station_info[i, ]
    cli::cli_alert_info("Fetching forecast for {row$station_id} ({row$lat}, {row$lon})")
    fetch_open_meteo_forecast(
      lat = row$lat,
      lon = row$lon,
      station_id = row$station_id,
      forecast_days = forecast_days,
      timeout = timeout
    )
  })
  dplyr::bind_rows(results)
}

#' Fetch Marine Wave Forecast from Open-Meteo for a Single Station
#'
#' @description
#' Queries the Open-Meteo Marine Weather API for hourly significant wave height,
#' wave period, wind-wave and swell components at a given lat/lon. Returns an
#' empty tibble on error (soft dependency — never aborts the pipeline).
#'
#' Source: <https://open-meteo.com/en/docs/marine-weather-api>. Underlying models
#' are DWD EWAM (European) and GWAM (global), ~25 km grid.
#'
#' @param lat Latitude in decimal degrees.
#' @param lon Longitude in decimal degrees.
#' @param station_id Character station identifier (e.g. "M2").
#' @param forecast_days Integer number of forecast days (1-8 for marine, default 7).
#' @param timeout Numeric request timeout in seconds (default 30).
#'
#' @return Tibble with columns: station_id, time, wave_height_m, wave_period_s,
#'   wind_wave_height_m, swell_wave_height_m, forecast_fetched_at.
#'   Empty tibble on error.
#' @export
#' @family storm-alert
#' @examples
#' \dontrun{
#' m2 <- get_station_info()[1, ]
#' fetch_open_meteo_marine(m2$lat, m2$lon, m2$station_id, forecast_days = 1)
#' }
fetch_open_meteo_marine <- function(lat, lon, station_id,
                                    forecast_days = 7, timeout = 30) {
  empty_result <- tibble::tibble(
    station_id = character(),
    time = as.POSIXct(character()),
    wave_height_m = numeric(),
    wave_period_s = numeric(),
    wind_wave_height_m = numeric(),
    swell_wave_height_m = numeric(),
    forecast_fetched_at = as.POSIXct(character())
  )

  tryCatch({
    resp <- httr2::request("https://marine-api.open-meteo.com/v1/marine") |>
      httr2::req_url_query(
        latitude = lat,
        longitude = lon,
        hourly = "wave_height,wave_period,wind_wave_height,swell_wave_height",
        forecast_days = forecast_days,
        timezone = "UTC"
      ) |>
      httr2::req_timeout(timeout) |>
      httr2::req_retry(max_tries = 3, backoff = ~ 5) |>
      httr2::req_perform()

    body <- httr2::resp_body_json(resp)

    if (is.null(body$hourly) || is.null(body$hourly$time)) {
      cli::cli_warn("No hourly marine data returned for station {station_id}")
      return(empty_result)
    }

    times <- as.POSIXct(unlist(body$hourly$time), format = "%Y-%m-%dT%H:%M", tz = "UTC")
    # Open-Meteo returns NULLs for missing values; convert to NA via list-handling
    pull_num <- function(x) {
      if (is.null(x)) return(rep(NA_real_, length(times)))
      vapply(x, function(v) if (is.null(v)) NA_real_ else as.numeric(v), numeric(1))
    }

    tibble::tibble(
      station_id = station_id,
      time = times,
      wave_height_m = pull_num(body$hourly$wave_height),
      wave_period_s = pull_num(body$hourly$wave_period),
      wind_wave_height_m = pull_num(body$hourly$wind_wave_height),
      swell_wave_height_m = pull_num(body$hourly$swell_wave_height),
      forecast_fetched_at = Sys.time()
    )
  }, error = function(e) {
    cli::cli_warn("Failed to fetch marine forecast for station {station_id}: {e$message}")
    empty_result
  })
}

#' Fetch Marine Wave Forecasts for All Buoy Stations
#'
#' @description
#' Loops over all stations from [get_station_info()] and fetches Open-Meteo
#' Marine API forecasts. Soft dependency: any per-station failure is logged
#' and skipped, never aborts.
#'
#' @param station_info Data frame with station_id, lat, lon columns.
#' @param forecast_days Integer number of forecast days (default 7).
#' @param timeout Numeric request timeout in seconds (default 30).
#'
#' @return Combined tibble of all station marine forecasts. Empty tibble if
#'   every station failed.
#' @export
#' @family storm-alert
#' @examples
#' \dontrun{
#' fetch_all_marine_forecasts()
#' }
fetch_all_marine_forecasts <- function(station_info = get_station_info(),
                                       forecast_days = 7, timeout = 30) {
  results <- lapply(seq_len(nrow(station_info)), function(i) {
    row <- station_info[i, ]
    cli::cli_alert_info("Fetching marine forecast for {row$station_id} ({row$lat}, {row$lon})")
    fetch_open_meteo_marine(
      lat = row$lat,
      lon = row$lon,
      station_id = row$station_id,
      forecast_days = forecast_days,
      timeout = timeout
    )
  })
  dplyr::bind_rows(results)
}

#' Short-Term Probability of Maximum Wave Height Exceedance (Forristall)
#'
#' @description
#' Computes P(H_max > h | H_s, T_z, D) for a stationary sea state of significant
#' wave height H_s, mean zero-crossing period T_z, lasting duration D, using the
#' Forristall (1978) Weibull short-term distribution for individual wave heights.
#'
#' Forristall (1978) gives P(H > h | H_s) = exp(-(h / (alpha * H_s))^beta) with
#' alpha = 0.681 and beta = 2.126 (calibrated on Gulf of Mexico storm data).
#' For N independent waves in the window, P(H_max <= h) = (1 - P(H > h))^N, so
#' P(H_max > h) = 1 - (1 - exp(-(h/(alpha*H_s))^beta))^N, with N = D / T_z.
#' It is evaluated as `-expm1(N * log1p(-p1))` (p1 = P(H > h)), which stays
#' accurate and positive far into the tail: a ratio H_max / H_s of 8.1 gives a
#' tiny positive probability, where the naive form `1 - (1 - p1)^N` returns
#' exactly 0 once p1 drops below machine precision.
#'
#' The Rayleigh distribution is the special case `alpha = 1 / sqrt(2)`,
#' `beta = 2`.
#'
#' Reference: Forristall, G. Z. (1978). On the statistical distribution of wave
#' heights in a storm. *Journal of Geophysical Research*, 83(C5), 2353-2358.
#'
#' @param h Numeric vector of wave heights to evaluate (m).
#' @param hs Numeric significant wave height (m), length 1 or length(h).
#' @param tz Numeric mean zero-crossing period (s), length 1 or length(h).
#' @param duration_s Numeric window duration in seconds. The default, 3600
#'   (1 hour), is for forecast hours only. For observed buoy records pass
#'   [ib_record_duration_s()], the 17.5-minute record length.
#' @param alpha Forristall scale parameter (default 0.681).
#' @param beta Forristall shape parameter (default 2.126).
#'
#' @return Numeric vector of P(H_max > h) values in `[0, 1]`. Returns NA where
#'   `hs <= 0`, `tz <= 0`, or any input is NA.
#' @export
#' @family storm-alert
#' @examples
#' # Probability of a 20 m wave during a 1-hour window with Hs = 10 m, Tz = 9 s
#' p_hmax_exceedance(20, hs = 10, tz = 9, duration_s = 3600)
p_hmax_exceedance <- function(h, hs, tz, duration_s = 3600,
                              alpha = 0.681, beta = 2.126) {
  n <- max(length(h), length(hs), length(tz))
  if (n == 0L) return(numeric(0))
  h_v <- rep_len(h, n)
  hs_v <- rep_len(hs, n)
  tz_v <- rep_len(tz, n)
  out <- rep(NA_real_, n)
  ok <- !is.na(h_v) & !is.na(hs_v) & !is.na(tz_v) & hs_v > 0 & tz_v > 0
  if (!any(ok)) return(out)
  out[ok] <- .ib_hmax_exceed(
    h_v[ok], hs_v[ok], tz_v[ok], duration_s, alpha, beta
  )$p
  out
}

#' Summarise Forecast Rogue-Wave Risk per Station
#'
#' @description
#' Given an Open-Meteo marine forecast tibble, computes per-station summaries:
#' the peak forecast hour, peak H_s, peak P(H_max > 20 m), peak P(H_max > 25 m).
#' Uses [p_hmax_exceedance()] applied independently per forecast hour, then
#' takes the maximum across the forecast horizon.
#'
#' This is a *forecast-derived* risk surrogate — it should always be presented
#' alongside the deterministic-NWP caveat (lead-time skill drops sharply after
#' day 2-3, no ensemble spread).
#'
#' @param marine_forecasts Tibble from [fetch_all_marine_forecasts()].
#' @param thresholds Numeric vector of H_max thresholds in metres
#'   (default `c(20, 25)`).
#' @param duration_s Window duration in seconds for each forecast hour
#'   (default 3600).
#'
#' @return Tibble with one row per station: station_id, peak_time, peak_hs_m,
#'   peak_period_s, p_hmax_gt_10, p_hmax_gt_15, p_hmax_gt_20, p_hmax_gt_25,
#'   n_forecast_hours. Empty tibble if `marine_forecasts` is empty.
#' @export
#' @family storm-alert
summarise_forecast_rogue_risk <- function(marine_forecasts,
                                          thresholds = c(10, 15, 20, 25),
                                          duration_s = 3600) {
  empty <- tibble::tibble(
    station_id = character(),
    peak_time = as.POSIXct(character()),
    peak_hs_m = numeric(),
    peak_period_s = numeric(),
    p_hmax_gt_10 = numeric(),
    p_hmax_gt_15 = numeric(),
    p_hmax_gt_20 = numeric(),
    p_hmax_gt_25 = numeric(),
    n_forecast_hours = integer()
  )
  if (is.null(marine_forecasts) || nrow(marine_forecasts) == 0) return(empty)

  marine_forecasts |>
    dplyr::filter(!is.na(.data$wave_height_m), !is.na(.data$wave_period_s)) |>
    dplyr::mutate(
      p10 = p_hmax_exceedance(10, .data$wave_height_m, .data$wave_period_s, duration_s),
      p15 = p_hmax_exceedance(15, .data$wave_height_m, .data$wave_period_s, duration_s),
      p20 = p_hmax_exceedance(20, .data$wave_height_m, .data$wave_period_s, duration_s),
      p25 = p_hmax_exceedance(25, .data$wave_height_m, .data$wave_period_s, duration_s)
    ) |>
    dplyr::group_by(.data$station_id) |>
    dplyr::summarise(
      peak_idx = which.max(.data$wave_height_m),
      peak_time = .data$time[peak_idx],
      peak_hs_m = .data$wave_height_m[peak_idx],
      peak_period_s = .data$wave_period_s[peak_idx],
      p_hmax_gt_10 = max(.data$p10, na.rm = TRUE),
      p_hmax_gt_15 = max(.data$p15, na.rm = TRUE),
      p_hmax_gt_20 = max(.data$p20, na.rm = TRUE),
      p_hmax_gt_25 = max(.data$p25, na.rm = TRUE),
      n_forecast_hours = dplyr::n(),
      .groups = "drop"
    ) |>
    dplyr::select(-"peak_idx") |>
    dplyr::arrange(dplyr::desc(.data$peak_hs_m))
}

#' Detect Storm Events from Forecast Data
#'
#' @description
#' Filters forecast data for sustained wind speeds at or above the storm
#' threshold. Threshold is resolved in order: `threshold_knots` parameter, then
#' `STORM_ALERT_THRESHOLD_KNOTS` env var, then the package default of 48 knots
#' (Beaufort 10, Storm).
#'
#' @param forecasts Tibble from [fetch_all_forecasts()] or [fetch_open_meteo_forecast()].
#' @param threshold_knots Numeric threshold in knots (default NULL, uses the env
#'   var or the package default, 48).
#' @param use_gusts Logical; if TRUE, also flag rows where gusts reach the
#'   threshold. Default FALSE: only sustained wind speed triggers alerts, and
#'   the alert email says so.
#'
#' @return Tibble with columns: station_id, time, wind_speed_kn, wind_gust_kn,
#'   beaufort, description, is_gust_driven. Empty tibble if no storms detected.
#' @export
#' @family storm-alert
#' @examples
#' forecasts <- tibble::tibble(
#'   station_id = "M2",
#'   time = Sys.time() + 3600 * 1:3,
#'   wind_speed_kn = c(20, 38, 50),
#'   wind_gust_kn = c(25, 45, 60)
#' )
#' detect_storm_events(forecasts)
detect_storm_events <- function(forecasts, threshold_knots = NULL,
                                use_gusts = FALSE) {
  empty_result <- tibble::tibble(
    station_id = character(),
    time = as.POSIXct(character()),
    wind_speed_kn = numeric(),
    wind_gust_kn = numeric(),
    beaufort = integer(),
    description = character(),
    is_gust_driven = logical()
  )

  if (nrow(forecasts) == 0) return(empty_result)

  threshold_knots <- storm_alert_threshold(threshold_knots)

  # Filter for storm conditions
  storms <- forecasts |>
    dplyr::mutate(
      wind_exceeds = .data$wind_speed_kn >= threshold_knots,
      gust_exceeds = if (use_gusts) .data$wind_gust_kn >= threshold_knots else FALSE,
      is_storm = .data$wind_exceeds | .data$gust_exceeds
    ) |>
    dplyr::filter(.data$is_storm) |>
    dplyr::mutate(
      beaufort = knots_to_beaufort(.data$wind_speed_kn),
      description = beaufort_to_description(.data$beaufort),
      is_gust_driven = !.data$wind_exceeds & .data$gust_exceeds
    ) |>
    dplyr::select(
      "station_id", "time", "wind_speed_kn", "wind_gust_kn",
      "beaufort", "description", "is_gust_driven"
    )

  storms
}

#' Fetch Met Eireann Marine Warnings
#'
#' @description
#' Fetches the latest marine forecast/warning text from Met Eireann's open data.
#' Returns NULL on any error (best-effort supplementary info).
#'
#' @param timeout Numeric request timeout in seconds (default 10).
#'
#' @return Character vector of warning lines, or NULL if unavailable.
#' @export
#' @family storm-alert
#' @examples
#' \dontrun{
#' fetch_met_eireann_warnings()
#' }
fetch_met_eireann_warnings <- function(timeout = 10) {
  tryCatch({
    resp <- httr2::request("https://www.met.ie/Open_Data/xml/fcom.xml") |>
      httr2::req_timeout(timeout) |>
      httr2::req_retry(max_tries = 2, backoff = ~ 3) |>
      httr2::req_perform()

    text <- httr2::resp_body_string(resp)
    lines <- strsplit(text, "\n")[[1]]
    warning_lines <- grep("(gale|storm|warning|severe|wind)", lines,
                          ignore.case = TRUE, value = TRUE)
    warning_lines <- trimws(gsub("<[^>]+>", "", warning_lines))
    warning_lines <- warning_lines[nzchar(warning_lines)]

    if (length(warning_lines) == 0) return(NULL)
    warning_lines
  }, error = function(e) {
    cli::cli_warn("Failed to fetch Met Eireann warnings: {e$message}")
    NULL
  })
}

#' Create Storm Alert Email
#'
#' @description
#' Composes an HTML email showing forecasts for ALL stations, with
#' storm stations highlighted. Stations sorted by max Beaufort descending. A
#' station that `all_forecasts` has no wind for is named as having no forecast.
#'
#' @param storm_events Tibble from [detect_storm_events()] (above-threshold events).
#' @param station_info Data frame from [get_station_info()] (default).
#' @param all_forecasts Full forecast tibble from [fetch_all_forecasts()] for all
#'   stations (used to show context for calm stations). If NULL, only storm stations shown.
#' @param threshold_knots Numeric threshold used for triggering (default NULL:
#'   the same resolution as [detect_storm_events()]).
#' @param met_warnings Character vector from [fetch_met_eireann_warnings()], or NULL.
#'
#' @return A blastula email object.
#' @export
#' @family storm-alert
#' @examples
#' \dontrun{
#' events <- tibble::tibble(
#'   station_id = "M2", time = Sys.time(),
#'   wind_speed_kn = 40, wind_gust_kn = 55,
#'   beaufort = 8L, description = "Gale", is_gust_driven = FALSE
#' )
#' create_storm_alert_email(events)
#' }
create_storm_alert_email <- function(storm_events,
                                     station_info = get_station_info(),
                                     all_forecasts = NULL,
                                     threshold_knots = NULL,
                                     met_warnings = NULL,
                                     forecast_rogue_summary = NULL) {
  rlang::check_installed("blastula", reason = "to compose storm alert emails")

  threshold_knots <- storm_alert_threshold(threshold_knots)
  threshold_beaufort <- knots_to_beaufort(threshold_knots)
  threshold_desc <- beaufort_to_description(threshold_beaufort)

  # Build ALL-station summary from full forecasts (or fall back to storm_events only)
  forecast_data <- if (!is.null(all_forecasts) && nrow(all_forecasts) > 0) {
    all_forecasts
  } else {
    storm_events
  }

  # Stations the forecast service gave nothing for: the email says so, or their
  # absence from the table would read as calm.
  no_forecast <- if (!is.null(all_forecasts)) {
    stations_without_forecast(forecast_data, station_info)
  } else {
    character()
  }
  no_forecast_note <- if (length(no_forecast) > 0) {
    paste0(
      "<p style='background:#fff3cd;padding:12px;border-left:4px solid #d32f2f;'>",
      "<strong>No forecast for ", paste(no_forecast, collapse = ", "), ".</strong> ",
      "The request to Open-Meteo failed or returned no wind, so a storm there ",
      "would not show in this email.</p>"
    )
  } else {
    ""
  }

  station_summary <- forecast_data |>
    dplyr::filter(!is.na(.data$wind_speed_kn)) |>
    dplyr::mutate(
      beaufort = knots_to_beaufort(.data$wind_speed_kn)
    ) |>
    dplyr::group_by(.data$station_id) |>
    dplyr::summarise(
      max_wind_kn = max(.data$wind_speed_kn, na.rm = TRUE),
      max_gust_kn = max(.data$wind_gust_kn, na.rm = TRUE),
      max_beaufort = max(.data$beaufort, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::left_join(
      station_info[, c("station_id", "location")],
      by = "station_id"
    ) |>
    dplyr::arrange(dplyr::desc(.data$max_beaufort), dplyr::desc(.data$max_gust_kn))

  # Mark which stations exceed the threshold
  storm_station_ids <- unique(storm_events$station_id)
  station_summary$exceeds_threshold <- station_summary$station_id %in% storm_station_ids

  # Add storm-specific columns (first storm time, hours) for stations above threshold
  storm_detail <- storm_events |>
    dplyr::group_by(.data$station_id) |>
    dplyr::summarise(
      first_storm = min(.data$time),
      hours_affected = dplyr::n(),
      .groups = "drop"
    )
  station_summary <- dplyr::left_join(station_summary, storm_detail, by = "station_id")

  # Station table rows — ALL stations, storm rows highlighted
  table_rows <- paste(vapply(seq_len(nrow(station_summary)), function(i) {
    r <- station_summary[i, ]
    is_storm <- isTRUE(r$exceeds_threshold)
    row_bg <- if (is_storm) "background:#fff3cd;" else ""
    name_style <- if (is_storm) "font-weight:bold;color:#d32f2f;" else ""
    bf_color <- if (r$max_beaufort >= threshold_beaufort) {
      "color:darkred;font-weight:bold;"
    } else if (r$max_beaufort >= threshold_beaufort - 1L) {
      "color:darkorange;font-weight:bold;"
    } else {
      "color:#666;"
    }
    first_storm_text <- if (is_storm && !is.na(r$first_storm)) {
      format(r$first_storm, "%a %d %b %H:%M UTC")
    } else {
      "<span style='color:#999;'>—</span>"
    }
    hours_text <- if (is_storm && !is.na(r$hours_affected)) {
      as.character(r$hours_affected)
    } else {
      "<span style='color:#999;'>0</span>"
    }
    paste0(
      "<tr style='", row_bg, "'>",
      "<td style='padding:6px;border:1px solid #ddd;", name_style, "'>", r$station_id, "</td>",
      "<td style='padding:6px;border:1px solid #ddd;'>", r$location, "</td>",
      "<td style='padding:6px;border:1px solid #ddd;'>", first_storm_text, "</td>",
      "<td style='padding:6px;border:1px solid #ddd;text-align:center;'>",
      round(r$max_wind_kn, 1), "</td>",
      "<td style='padding:6px;border:1px solid #ddd;text-align:center;'>",
      round(r$max_gust_kn, 1), "</td>",
      "<td style='padding:6px;border:1px solid #ddd;text-align:center;",
      bf_color,
      "'>", r$max_beaufort, " (", beaufort_to_description(r$max_beaufort), ")</td>",
      "<td style='padding:6px;border:1px solid #ddd;text-align:center;'>", hours_text, "</td>",
      "</tr>"
    )
  }, character(1)), collapse = "")

  # Forecast Wave Conditions section (Option C — Open-Meteo Marine API)
  # Soft dependency: only rendered if a non-empty summary was passed AND at
  # least one storm-flagged station has a forecast row.
  storm_station_ids_for_waves <- unique(storm_events$station_id)
  wave_section <- if (!is.null(forecast_rogue_summary) &&
                       nrow(forecast_rogue_summary) > 0) {
    wave_rows_df <- forecast_rogue_summary |>
      dplyr::filter(.data$station_id %in% storm_station_ids_for_waves) |>
      dplyr::arrange(dplyr::desc(.data$peak_hs_m))

    if (nrow(wave_rows_df) == 0) {
      ""
    } else {
      wave_rows <- paste(vapply(seq_len(nrow(wave_rows_df)), function(i) {
        r <- wave_rows_df[i, ]
        peak_time_text <- if (!is.na(r$peak_time)) {
          format(r$peak_time, "%a %d %b %H:%M UTC")
        } else "<span style='color:#999;'>—</span>"
        fmt_pct <- function(p) {
          if (is.na(p) || !is.finite(p)) return("<span style='color:#999;'>—</span>")
          if (p >= 0.01) sprintf("%.1f%%", 100 * p)
          else if (p >= 1e-4) sprintf("%.2f%%", 100 * p)
          else sprintf("%.1e", p)
        }
        p_color <- function(p) {
          if (is.na(p)) return("color:#666;")
          if (p >= 0.05) "color:darkred;font-weight:bold;"
          else if (p >= 0.005) "color:darkorange;font-weight:bold;"
          else "color:#666;"
        }
        paste0(
          "<tr>",
          "<td style='padding:6px;border:1px solid #ddd;font-weight:bold;'>",
          r$station_id, "</td>",
          "<td style='padding:6px;border:1px solid #ddd;text-align:center;'>",
          sprintf("%.1f", r$peak_hs_m), "</td>",
          "<td style='padding:6px;border:1px solid #ddd;text-align:center;'>",
          sprintf("%.1f", r$peak_period_s), "</td>",
          "<td style='padding:6px;border:1px solid #ddd;'>", peak_time_text, "</td>",
          "<td style='padding:6px;border:1px solid #ddd;text-align:center;",
          p_color(r$p_hmax_gt_10), "'>", fmt_pct(r$p_hmax_gt_10), "</td>",
          "<td style='padding:6px;border:1px solid #ddd;text-align:center;",
          p_color(r$p_hmax_gt_15), "'>", fmt_pct(r$p_hmax_gt_15), "</td>",
          "<td style='padding:6px;border:1px solid #ddd;text-align:center;",
          p_color(r$p_hmax_gt_20), "'>", fmt_pct(r$p_hmax_gt_20), "</td>",
          "<td style='padding:6px;border:1px solid #ddd;text-align:center;",
          p_color(r$p_hmax_gt_25), "'>", fmt_pct(r$p_hmax_gt_25), "</td>",
          "</tr>"
        )
      }, character(1)), collapse = "")

      paste0(
        "<details open style='margin-top:20px;'>",
        "<summary style='cursor:pointer;font-size:1.3em;font-weight:bold;color:#333;'>",
        "Forecast Wave Conditions (storm stations)</summary>",
        "<p style='color:#555;font-size:0.9em;margin-bottom:8px;'>",
        "Forecast significant wave height (Hs) and probability of an individual ",
        "wave exceeding 10 m, 15 m, 20 m or 25 m during the peak forecast hour.<br>\n",
        "Source: <a href='https://open-meteo.com/en/docs/marine-weather-api'>",
        "Open-Meteo Marine API</a> (DWD EWAM/GWAM, ~25 km grid). ",
        "P(Hmax &gt; h) computed via the ",
        "<a href='https://doi.org/10.1029/JC083iC05p02353'>Forristall (1978)</a> ",
        "Weibull short-term distribution applied to each forecast hour ",
        "(alpha=0.681, beta=2.126, window=3600 s).<br>\n",
        "<strong>Forecast-derived</strong> — see lead-time caveat in footer.",
        "</p>",
        "<table style='border-collapse:collapse;width:100%;'>",
        "<tr style='background:#f5f5f5;'>",
        "<th style='padding:8px;border:1px solid #ddd;'>Station</th>",
        "<th style='padding:8px;border:1px solid #ddd;'>Peak Hs (m)</th>",
        "<th style='padding:8px;border:1px solid #ddd;'>Peak T (s)</th>",
        "<th style='padding:8px;border:1px solid #ddd;'>Peak time</th>",
        "<th style='padding:8px;border:1px solid #ddd;'>P(Hmax &gt; 10 m)</th>",
        "<th style='padding:8px;border:1px solid #ddd;'>P(Hmax &gt; 15 m)</th>",
        "<th style='padding:8px;border:1px solid #ddd;'>P(Hmax &gt; 20 m)</th>",
        "<th style='padding:8px;border:1px solid #ddd;'>P(Hmax &gt; 25 m)</th>",
        "</tr>",
        wave_rows,
        "</table>",
        "</details>"
      )
    }
  } else {
    ""
  }

  # Met Eireann section
  met_section <- if (!is.null(met_warnings) && length(met_warnings) > 0) {
    paste0(
      "<details style='margin-top:20px;'>",
      "<summary style='cursor:pointer;font-size:1.3em;font-weight:bold;color:#333;'>Met Eireann Marine Warnings</summary>",
      "<div style='background:#fff3cd;padding:12px;border-left:4px solid #ffc107;'>",
      paste0("<p>", met_warnings, "</p>", collapse = ""),
      "</div>",
      "</details>"
    )
  } else {
    ""
  }

  n_storm_stations <- sum(station_summary$exceeds_threshold)
  n_stations <- nrow(station_summary)
  max_beaufort <- max(station_summary$max_beaufort)

  email_body <- paste0(
    "<div style='font-family:Arial,sans-serif;max-width:780px;margin:auto;font-size:18px;line-height:1.5;'>",
    "<div style='background:#d32f2f;color:white;padding:16px;text-align:center;'>",
    "<h1 style='margin:0;'>Storm Alert: ", threshold_desc, " Force Winds Forecast</h1>",
    "<p style='margin:4px 0 0;font-size:1.2em;'>",
    "<a href='https://johngavin.github.io/irishbuoys/articles/dashboard_static.html' style='color:#ffcdd2;font-weight:bold;'>Dashboard</a>",
    " | <a href='https://johngavin.github.io/irishbuoys/articles/wave_analysis.html#rogue-waves' style='color:#ffcdd2;font-weight:bold;'>Rogue Waves</a>",
    " | <a href='https://johngavin.github.io/irishbuoys/' style='color:#ffcdd2;'>Website</a>",
    " | <a href='https://github.com/JohnGavin/irishbuoys' style='color:#ffcdd2;'>GitHub</a>",
    "</p>",
    "<p style='margin:4px 0 0;font-size:1.1em;'>",
    n_storm_stations, " of ", n_stations, " station",
    if (n_stations > 1) "s", " above threshold | ",
    "Max Beaufort ", max_beaufort, " (",
    beaufort_to_description(max_beaufort), ")</p>",
    "</div>",

    no_forecast_note,

    "<details open style='margin-top:20px;'>",
    "<summary style='cursor:pointer;font-size:1.3em;font-weight:bold;color:#333;'>Station Summary</summary>",
    "<p style='color:#555;font-size:0.9em;margin-bottom:8px;'>",
    "Forecast wind conditions at ",
    "<a href='https://www.marine.ie/site-area/data-services/real-time-observations/irish-weather-buoy-network'>Irish Weather Buoy Network</a> ",
    "station coordinates.<br>\n",
    "Max Wind and Max Gust are in ",
    "<a href='https://en.wikipedia.org/wiki/Knot_(unit)'>knots</a> (1 kn = 0.514 m/s); ",
    "<a href='https://en.wikipedia.org/wiki/Beaufort_scale'>Beaufort</a> ",
    "classifies sea state (8 = Gale, 10 = Storm, 12 = Hurricane Force).<br>\n",
    "Wind is the forecast sustained wind speed 10 m above the surface: one ",
    "instantaneous value for each hour, not an average over the hour. ",
    "Gust is the maximum of the preceding hour.<br>\n",
    "This alert triggers when sustained wind reaches ",
    "<strong>Beaufort ", threshold_beaufort, " (", threshold_knots, " knots)</strong> or above. ",
    "Gusts are shown for information and do not trigger it. ",
    "Stations exceeding the threshold are highlighted.<br>\n",
    "Hours = forecast hours at or above ", threshold_knots, " kn of sustained wind in the next 7 days.<br>\n",
    "Source: <a href='https://open-meteo.com/'>Open-Meteo</a> hourly forecasts.<br>\n",
    "Storm alerts run daily at 08:00 UTC; ",
    "buoy observation data ", .buoy_update_text, ".",
    "</p>",
    "<table style='border-collapse:collapse;width:100%;'>",
    "<tr style='background:#f5f5f5;'>",
    "<th style='padding:8px;border:1px solid #ddd;'>Station</th>",
    "<th style='padding:8px;border:1px solid #ddd;'>Area (seen from Ireland)</th>",
    "<th style='padding:8px;border:1px solid #ddd;'>First Storm</th>",
    "<th style='padding:8px;border:1px solid #ddd;'>Max Wind (kn)</th>",
    "<th style='padding:8px;border:1px solid #ddd;'>Max Gust (kn, information only)</th>",
    "<th style='padding:8px;border:1px solid #ddd;'>Max Beaufort</th>",
    "<th style='padding:8px;border:1px solid #ddd;'>Hours at or above ", threshold_knots, " kn</th>",
    "</tr>",
    table_rows,
    "</table>",
    "</details>",

    wave_section,

    met_section,

    "<hr style='margin-top:20px;'>",
    "<p style='color:#666;font-size:0.85em;'>",
    "Generated on ", format(Sys.time(), "%Y-%m-%d %H:%M UTC"), " by the ",
    "<a href='https://johngavin.github.io/irishbuoys/'>irishbuoys</a> R package ",
    "(<a href='https://github.com/JohnGavin/irishbuoys'>source on GitHub</a>).<br>",
    "Forecast data: <a href='https://open-meteo.com/'>Open-Meteo</a> | ",
    "Buoy observations: <a href='https://erddap.marine.ie/'>Marine Institute ERDDAP</a><br>",
    "Schedule: storm alerts daily at 08:00 UTC (Beaufort ", threshold_beaufort, "+ threshold) | buoy data ", .buoy_update_text,
    "</p>",
    "<p style='color:#999;font-size:0.8em;font-style:italic;'>",
    "Disclaimer: irishbuoys is an independent open-source project. ",
    "It is not affiliated with, endorsed by, or part of the ",
    "Marine Institute or the Irish Weather Buoy Network. ",
    "Forecast data is provided by Open-Meteo and should not be used as a substitute ",
    "for official marine weather warnings from ",
    "<a href='https://www.met.ie/warnings'>Met Eireann</a>.",
    "</p>",
    "<p style='color:#999;font-size:0.85em;font-style:italic;margin-top:8px;'>",
    "<sup>1</sup> Forecast source: <a href='https://open-meteo.com/'>Open-Meteo</a> ",
    "<code>/v1/forecast</code> endpoint, queried per buoy lat/lon for hourly ",
    "<code>wind_speed_10m</code> and <code>wind_gusts_10m</code> ",
    "(deterministic run, no ensemble spread). ",
    "Open-Meteo blends global NWP models — primarily ",
    "<a href='https://www.ecmwf.int/en/forecasts/datasets/set-i'>ECMWF IFS</a>, ",
    "with DWD ICON, NOAA GFS and Meteo-France ARPEGE/AROME. ",
    "<strong>Lead-time skill:</strong> day 1-2 timing typically within +/- 3-6 h and peak ",
    "wind speed within ~10-15%; by day 5+, timing errors of 12-24 h are normal and ",
    "Beaufort class can shift by +/- 1. Treat near-term entries as actionable signals ",
    "and longer-lead entries as provisional — re-check daily.",
    "</p>",
    "</div>"
  )

  blastula::compose_email(
    body = blastula::md(email_body),
    footer = blastula::md(paste0(
      "Automated alert from the ",
      "[irishbuoys](https://johngavin.github.io/irishbuoys/) R package ",
      "([GitHub](https://github.com/JohnGavin/irishbuoys)). ",
      "This is an independent open-source project, not affiliated with the Marine Institute ",
      "or the Irish Weather Buoy Network. ",
      "Always consult [Met Eireann](https://www.met.ie/warnings) for official marine warnings."
    ))
  )
}

#' Send Storm Alert Email
#'
#' @description
#' Main orchestrator: fetches forecasts, detects storms, and sends an email alert
#' if the sustained wind forecast reaches the storm threshold (Beaufort 10, 48
#' knots, by default; gusts do not count). If no storms are detected, no email
#' is sent.
#' Uses the same Gmail SMTP pattern as the weekly email report.
#'
#' @param threshold_knots Numeric threshold in knots (default NULL, uses the env
#'   var or the package default, 48).
#' @param recipient Email recipient (default from `GMAIL_USERNAME` env var).
#' @param sender Email sender (default from `GMAIL_USERNAME` env var).
#' @param dry_run Logical; if TRUE, saves HTML preview to tempdir instead of sending.
#'
#' @return List with: status ("sent", "no_storms", "incomplete", "preview",
#'   "error"), n_storms, stations_affected, stations_missing (stations with no
#'   forecast), preview_file (if dry_run), error (if failed). "incomplete" means
#'   that no storm was found but at least one station had no forecast, so a storm
#'   there cannot be ruled out.
#' @export
#' @family storm-alert
#' @examples
#' \dontrun{
#' # Check with very high threshold (likely no storms)
#' send_storm_alert(threshold_knots = 999)
#'
#' # Dry run with low threshold (likely produces alert)
#' send_storm_alert(threshold_knots = 20, dry_run = TRUE)
#' }
send_storm_alert <- function(threshold_knots = NULL,
                             recipient = Sys.getenv("GMAIL_USERNAME"),
                             sender = Sys.getenv("GMAIL_USERNAME"),
                             dry_run = FALSE) {
  cli::cli_h1("Storm Alert Check")

  # Resolve threshold once: param > env var > package default
  threshold_knots <- storm_alert_threshold(threshold_knots)
  cli::cli_alert_info("Threshold: {threshold_knots} knots (Beaufort {knots_to_beaufort(threshold_knots)})")

  # Step 1: Fetch forecasts
  cli::cli_alert_info("Fetching forecasts for all stations...")
  forecasts <- fetch_all_forecasts()

  if (nrow(forecasts) == 0) {
    cli::cli_alert_warning("No forecast data retrieved")
    return(list(
      status = "error", n_storms = 0, error = "No forecast data",
      stations_missing = get_station_info()$station_id
    ))
  }
  cli::cli_alert_success("Retrieved {nrow(forecasts)} forecast hours across {length(unique(forecasts$station_id))} stations")

  stations_missing <- stations_without_forecast(forecasts)
  if (length(stations_missing) > 0) {
    cli::cli_alert_danger("No forecast for: {paste(stations_missing, collapse = ', ')}")
  }

  # Step 2: Detect storms (threshold already resolved)
  storm_events <- detect_storm_events(forecasts, threshold_knots = threshold_knots)

  if (nrow(storm_events) == 0) {
    status <- if (length(stations_missing) > 0) "incomplete" else "no_storms"
    cli::cli_alert_info("No storms detected ({status}) - no alert sent")
    return(list(
      status = status, n_storms = 0, stations_affected = character(),
      stations_missing = stations_missing
    ))
  }

  n_storms <- nrow(storm_events)
  stations_affected <- unique(storm_events$station_id)
  cli::cli_alert_warning(
    "{n_storms} storm hours detected at {length(stations_affected)} station(s): {paste(stations_affected, collapse = ', ')}"
  )

  # Step 3: Fetch Met Eireann warnings (best-effort)
  met_warnings <- fetch_met_eireann_warnings()

  # Step 4: Create email (pass all forecasts for full station context)
  rlang::check_installed("blastula", reason = "to send storm alert emails")
  email <- create_storm_alert_email(
    storm_events,
    all_forecasts = forecasts,
    threshold_knots = threshold_knots,
    met_warnings = met_warnings
  )

  subject <- paste0(
    "STORM ALERT: Beaufort ", max(storm_events$beaufort),
    " forecast at ", paste(stations_affected, collapse = "/"),
    " - ", format(Sys.Date(), "%d %b %Y")
  )

  # Step 5: Send or preview
  if (dry_run) {
    preview_file <- file.path(tempdir(), paste0("storm_alert_", Sys.Date(), ".html"))
    writeLines(as.character(email), preview_file)
    cli::cli_alert_success("Preview saved to {preview_file}")
    return(list(
      status = "preview",
      n_storms = n_storms,
      stations_affected = stations_affected,
      stations_missing = stations_missing,
      preview_file = preview_file
    ))
  }

  if (!nzchar(recipient) || !nzchar(sender)) {
    cli::cli_alert_warning("No Gmail credentials - saving preview")
    preview_file <- file.path(tempdir(), paste0("storm_alert_", Sys.Date(), ".html"))
    writeLines(as.character(email), preview_file)
    return(list(
      status = "preview",
      n_storms = n_storms,
      stations_affected = stations_affected,
      stations_missing = stations_missing,
      preview_file = preview_file
    ))
  }

  tryCatch({
    creds <- blastula::creds_envvar(
      user = sender,
      pass_envvar = "GMAIL_APP_PASSWORD",
      host = "smtp.gmail.com",
      port = 465,
      use_ssl = TRUE
    )

    blastula::smtp_send(
      email = email,
      to = recipient,
      from = sender,
      subject = subject,
      credentials = creds
    )

    cli::cli_alert_success("Storm alert sent to {recipient}")
    list(
      status = "sent",
      n_storms = n_storms,
      stations_affected = stations_affected,
      stations_missing = stations_missing
    )
  }, error = function(e) {
    cli::cli_alert_danger("Failed to send storm alert: {e$message}")
    preview_file <- file.path(tempdir(), paste0("storm_alert_", Sys.Date(), ".html"))
    writeLines(as.character(email), preview_file)
    list(
      status = "error",
      n_storms = n_storms,
      stations_affected = stations_affected,
      stations_missing = stations_missing,
      error = e$message,
      preview_file = preview_file
    )
  })
}
