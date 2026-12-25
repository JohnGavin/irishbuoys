#' Joint Distribution Analysis Functions
#'
#' @description
#' Functions for analyzing joint distributions and dependencies between buoys,
#' including cross-correlations, time-lagged predictions, and copula-based
#' extreme value analysis.
#'
#' @name joint_analysis
#' @keywords internal
NULL

#' Station Information with Coordinates
#'
#' @description
#' Returns a data frame with station metadata including coordinates and depths.
#' The values are read from the committed snapshot
#' `inst/extdata/station_snapshot.csv` (see [get_station_reference()] for the
#' sources, fetch date and depth status of each value). Reading it needs no
#' network, so storm alerts work during an ERDDAP outage.
#'
#' @return Data frame with columns: station_id, location, lat, lon, depth_m,
#'   distance_km. `location` is the compass area of the ERDDAP position from
#'   [station_area()], for example `"North-west of Ireland"`; the source's own
#'   place names are in [get_station_reference()]. `depth_m` is the EMODnet
#'   modelled seabed depth at the ERDDAP position (metres below Lowest
#'   Astronomical Tide), not a buoy measurement: see [station_depth_caveat()].
#'   `distance_km` (distance from shore) is always `NA`: no published source
#'   gives it, and the values it held before were unsourced. Use
#'   [station_depth_category()] for depth classes.
#' @export
#' @examples
#' get_station_info()
get_station_info <- function() {
  ref <- read_station_snapshot()
  data.frame(
    station_id = ref$station_id,
    location = ref$location,
    lat = ref$lat,
    lon = ref$lon,
    depth_m = ref$depth_m,
    distance_km = NA_real_,
    stringsAsFactors = FALSE
  )
}

#' Calculate Distance Between Two Stations
#'
#' @description
#' Calculates the great-circle distance between two points using the Haversine formula.
#'
#' @param lat1,lon1 Coordinates of first point (degrees)
#' @param lat2,lon2 Coordinates of second point (degrees)
#'
#' @return Distance in kilometers
#' @export
#' @examples
#' # Distance from M6 to M2, from the station positions
#' info <- get_station_info()
#' m6 <- info[info$station_id == "M6", ]
#' m2 <- info[info$station_id == "M2", ]
#' haversine_distance(m6$lat, m6$lon, m2$lat, m2$lon)
haversine_distance <- function(lat1, lon1, lat2, lon2) {
  # Earth's radius in km

R <- 6371

  # Convert to radians
  lat1_rad <- lat1 * pi / 180
  lat2_rad <- lat2 * pi / 180
  delta_lat <- (lat2 - lat1) * pi / 180
  delta_lon <- (lon2 - lon1) * pi / 180

  # Haversine formula
  a <- sin(delta_lat / 2)^2 +
    cos(lat1_rad) * cos(lat2_rad) * sin(delta_lon / 2)^2
  c <- 2 * atan2(sqrt(a), sqrt(1 - a))

  R * c
}

#' Calculate Distance Matrix Between All Stations
#'
#' @description
#' Creates a matrix of distances between all station pairs.
#'
#' @param station_info Data frame from get_station_info() or NULL to use default
#'
#' @return Named matrix of distances in km
#' @export
#' @examples
#' station_distance_matrix()
station_distance_matrix <- function(station_info = NULL) {
  if (is.null(station_info)) {
    station_info <- get_station_info()
  }

  n <- nrow(station_info)
  dist_matrix <- matrix(0, nrow = n, ncol = n)
  rownames(dist_matrix) <- station_info$station_id
  colnames(dist_matrix) <- station_info$station_id

  for (i in seq_len(n)) {
    for (j in seq_len(n)) {
      if (i != j) {
        dist_matrix[i, j] <- haversine_distance(
          station_info$lat[i], station_info$lon[i],
          station_info$lat[j], station_info$lon[j]
        )
      }
    }
  }

  round(dist_matrix, 1)
}

#' Deep-Water Group Velocity of Swell
#'
#' The speed at which swell energy travels in deep water: `g * T / (4 * pi)`
#' for a wave of period `T`. (The phase speed, `g * T / (2 * pi)`, is twice it.)
#'
#' @param period_s Wave period in seconds.
#' @return Velocity in metres per second.
#' @noRd
swell_group_velocity <- function(period_s) {
  9.80665 * period_s / (4 * pi)
}

#' Expected Swell Lags From Distances and Path Status
#'
#' @param dist Straight-line distances (km).
#' @param status Path status of each (`"clear"`, `"land"`, `"unknown"`).
#' @param periods_s Swell periods in seconds.
#' @return Numeric matrix, one row per distance and one column per period, in
#'   hours; `NA` unless the status is `"clear"`.
#' @noRd
expected_lag_values <- function(dist, status, periods_s = swell_periods_s) {
  out <- vapply(periods_s, function(period) {
    lag <- dist / (swell_group_velocity(period) * 3.6)
    ifelse(status == "clear", lag, NA_real_)
  }, numeric(length(dist)))
  matrix(out, nrow = length(dist), ncol = length(periods_s))
}

#' Text for One Expected Lag
#' @param lag Lag in hours (`NA` when none can be given).
#' @param status Path status.
#' @return Character vector: the lag to one decimal, or why there is none.
#' @noRd
format_expected_lag <- function(lag, status) {
  ifelse(
    status == "clear" & !is.na(lag), sprintf("%.1f", lag),
    ifelse(status == "land", lag_text_land, lag_text_unknown)
  )
}

#' Expected Travel Time of Swell From One Station to the Others
#'
#' @description
#' For each other station, the straight-line distance from `from` (taken from the
#' distance matrix) and the time swell of each period takes to cover it at its
#' deep-water group velocity (`swell_group_velocity()`). A pair whose line crosses
#' land gets no lag ("no direct path (land between)"), and a pair whose line could
#' not be checked gets none either; see `read_station_paths()`. Rows run from the
#' nearest station to the farthest, so the order and the lags both follow from
#' the data; nothing in a document needs typing.
#'
#' @param dist_matrix Matrix from [station_distance_matrix()].
#' @param from Station the swell starts at (default `"M6"`).
#' @param periods_s Swell periods in seconds.
#' @param paths Data frame from `read_station_paths()`.
#' @return Data frame with `Target`, `Straight-line distance (km)` and one
#'   `Lag (T=<period> s, h)` column per period (character: hours, or the reason
#'   there is none).
#' @noRd
expected_lag_table <- function(dist_matrix, from = "M6", periods_s = swell_periods_s,
                               paths = read_station_paths()) {
  if (!from %in% rownames(dist_matrix)) {
    cli::cli_abort(c("x" = "Station {.val {from}} is not in the distance matrix."))
  }
  dist <- dist_matrix[from, setdiff(colnames(dist_matrix), from)]
  dist <- sort(dist)
  status <- station_path_status(paths, rep(from, length(dist)), names(dist))
  lags <- expected_lag_values(unname(dist), status, periods_s)
  out <- data.frame(
    Target = names(dist),
    `Straight-line distance (km)` = round(unname(dist), 0),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  for (k in seq_along(periods_s)) {
    out[[sprintf("Lag (T=%g s, h)", periods_s[k])]] <- format_expected_lag(lags[, k], status)
  }
  out
}

#' Sentence Summarising the Expected Lags From One Station
#'
#' @description
#' The range of the lags in `expected_lag_table()`, and which stations have none,
#' derived from the same data.
#'
#' @inheritParams expected_lag_table
#' @return Character string.
#' @noRd
expected_lag_summary <- function(dist_matrix, from = "M6", periods_s = swell_periods_s,
                                 paths = read_station_paths()) {
  dist <- sort(dist_matrix[from, setdiff(colnames(dist_matrix), from)])
  status <- station_path_status(paths, rep(from, length(dist)), names(dist))
  lags <- expected_lag_values(unname(dist), status, periods_s)
  parts <- character()
  if (any(status == "clear")) {
    parts <- c(parts, sprintf(
      "Where the straight line from %s to a station stays over water (%s), swell of the periods above needs between %.1f and %.1f hours to cover it.",
      from, paste(names(dist)[status == "clear"], collapse = ", "),
      min(lags, na.rm = TRUE), max(lags, na.rm = TRUE)
    ))
  } else {
    parts <- c(parts, sprintf("No straight line from %s stays over water, so no travel time is given.", from))
  }
  if (any(status == "land")) {
    parts <- c(parts, sprintf(
      "For %s the line crosses land, so there is no direct path and no travel time is given.",
      paste(names(dist)[status == "land"], collapse = ", ")
    ))
  }
  if (any(status == "unknown")) {
    parts <- c(parts, sprintf(
      "For %s the line could not be checked, so no travel time is given.",
      paste(names(dist)[status == "unknown"], collapse = ", ")
    ))
  }
  paste(parts, collapse = " ")
}

#' Sentence Stating the Group Velocities Used for Expected Lags
#'
#' @param periods_s Swell periods in seconds.
#' @param paths Data frame from `read_station_paths()`, or `NULL` to leave out the
#'   sentence about the land check.
#' @return Character string, built from `swell_group_velocity()` (and, with
#'   `paths`, the source and fetch date of the land check).
#' @noRd
expected_lag_note <- function(periods_s = swell_periods_s, paths = NULL) {
  v <- swell_group_velocity(periods_s)
  note <- paste0(
    "Deep-water group velocity g \u00d7 T / (4\u03c0): ",
    paste0("T = ", periods_s, " s: ", sprintf("%.1f", v), " m/s (",
           sprintf("%.1f", v * 3.6), " km/h)", collapse = "; "),
    ". Distances are straight lines."
  )
  if (!is.null(paths)) {
    fetched <- sort(unique(stats::na.omit(paths$fetched)))
    note <- paste0(
      note, " Whether a line crosses land is read from EMODnet Bathymetry elevations ",
      "sampled along it",
      if (length(fetched) > 0) paste0(" (fetched ", paste(fetched, collapse = ", "), ")") else "",
      "; a pair whose line crosses land has no direct path, so no lag is given."
    )
  }
  note
}

# Fewest hour pairs a lag needs before its correlation is reported: 30 days of
# hourly readings. Neighbouring hours are nearly copies of each other, so 720
# pairs hold far fewer than 720 independent sea states.
lag_min_pairs <- 720L

# The one sign convention for a lag between two stations, as shown on the page
# and in the API.
lag_sign_note <- paste(
  "A positive lag means the first station leads: its reading now goes with the",
  "second station's reading that many hours later. A negative lag means the",
  "second station leads."
)

#' Put Two Stations on One Full Hourly Grid
#'
#' Every hour from the first to the last reading of either station gets a
#' position, and an hour without a reading is `NA`. A shift of k positions is
#' then always k hours, however long the gaps are.
#'
#' @param data Data frame with `time`, `station_id` and `variable`.
#' @param station1,station2 Station IDs.
#' @param variable Variable name.
#' @return List with `value1` and `value2`, numeric vectors of equal length.
#' @noRd
station_hour_grid <- function(data, station1, station2, variable) {
  one <- function(station) {
    d <- data[data$station_id == station & !is.na(data[[variable]]), ]
    hour <- as.numeric(d$time) / 3600
    off <- hour != round(hour)
    if (any(off)) {
      cli::cli_alert_info(
        "{station}: {sum(off)} reading{?s} off the hour left out of the lag estimate"
      )
    }
    if (anyDuplicated(hour[!off]) > 0) {
      cli::cli_abort(c(
        "x" = "Station {.val {station}} has more than one reading in the same hour.",
        "i" = "Lags need one {.field {variable}} value per station and hour."
      ))
    }
    list(hour = hour[!off], value = d[[variable]][!off])
  }
  s1 <- one(station1)
  s2 <- one(station2)
  hours <- c(s1$hour, s2$hour)
  if (length(hours) == 0) return(list(value1 = numeric(), value2 = numeric()))
  first <- min(hours)
  size <- max(hours) - first + 1
  fill <- function(s) replace(rep(NA_real_, size), s$hour - first + 1, s$value)
  list(value1 = fill(s1), value2 = fill(s2))
}

#' Calculate Cross-Correlation Between Two Stations
#'
#' @description
#' Correlation between two stations at each lag from `-max_lag` to `max_lag`
#' hours, and the lag at which it is strongest.
#'
#' Both series are put on a full hourly grid, with `NA` where there is no
#' reading, so a lag is a number of hours even where the record has gaps. The
#' value at a lag is the Pearson correlation over the hour pairs in which both
#' stations have a reading. A lag with fewer than `min_pairs` pairs is refused:
#' its correlation is `NA` and it cannot be the optimal lag.
#'
#' **Sign of a lag.** A positive lag means `station1` leads: its reading at hour
#' t is paired with the reading of `station2` at hour t + lag. Every lag in this
#' package has this sign.
#'
#' @param data Data frame with columns: time, station_id, and the variable
#' @param station1,station2 Station IDs to compare
#' @param variable Variable to analyze (default: "wave_height")
#' @param max_lag Maximum lag in hours to test (default: 48)
#' @param min_pairs Fewest hour pairs a lag needs (default: 720, 30 days of
#'   hourly readings)
#'
#' @return List with:
#'   - ccf: correlation at each lag, `NA` for a refused lag
#'   - lag_hours: the lags (hours)
#'   - n_pairs: hour pairs behind each lag
#'   - optimal_lag: lag (hours) with the largest absolute correlation
#'   - max_correlation: correlation at optimal lag
#'   - n_pairs_optimal: hour pairs at the optimal lag
#'   - n_obs: hours in which both stations have a reading
#'
#'   If every lag is refused, `optimal_lag` and `max_correlation` are `NA` and
#'   there is an `error` element.
#'
#' @examples
#' \dontrun{
#' data <- data.frame(
#'   time = rep(seq(as.POSIXct("2024-01-01"), by = "hour", length.out = 1000), 2),
#'   station_id = rep(c("M2", "M3"), each = 1000),
#'   wave_height = c(rnorm(1000, 3, 1), rnorm(1000, 2.5, 0.8))
#' )
#' cross_correlation_stations(data, "M2", "M3")
#' }
#' @export
cross_correlation_stations <- function(
    data,
    station1,
    station2,
    variable = "wave_height",
    max_lag = 48,
    min_pairs = lag_min_pairs
) {
  grid <- station_hour_grid(data, station1, station2, variable)
  size <- length(grid$value1)
  lag_hours <- seq.int(-as.integer(max_lag), as.integer(max_lag))

  # Positive lag k: station1 at hour t with station2 at hour t + k
  at_lag <- vapply(lag_hours, function(k) {
    i <- seq_len(max(size - abs(k), 0))
    x <- grid$value1[i + max(-k, 0)]
    y <- grid$value2[i + max(k, 0)]
    both <- !is.na(x) & !is.na(y)
    n <- sum(both)
    varies <- n > 1 && stats::sd(x[both]) > 0 && stats::sd(y[both]) > 0
    c(n, if (n >= min_pairs && varies) stats::cor(x[both], y[both]) else NA_real_)
  }, numeric(2))
  n_pairs <- at_lag[1, ]
  correlations <- at_lag[2, ]

  result <- list(
    ccf = correlations,
    lag_hours = lag_hours,
    n_pairs = n_pairs,
    optimal_lag = NA_integer_,
    max_correlation = NA_real_,
    n_pairs_optimal = NA_real_,
    n_obs = n_pairs[lag_hours == 0],
    station1 = station1,
    station2 = station2,
    variable = variable
  )

  if (all(is.na(correlations))) {
    cli::cli_alert_warning(
      "Insufficient overlapping data between {station1} and {station2}"
    )
    result$error <- "Insufficient data"
    return(result)
  }

  best <- which.max(abs(correlations))
  result$optimal_lag <- lag_hours[best]
  result$max_correlation <- correlations[best]
  result$n_pairs_optimal <- n_pairs[best]
  result
}

#' Analyze All Station Pairs
#'
#' @description
#' Computes cross-correlations for all unique station pairs.
#'
#' @param data Data frame with columns: time, station_id, and the variable
#' @param variable Variable to analyze (default: "wave_height")
#' @param max_lag Maximum lag in hours (default: 48)
#'
#' @return Data frame with one row per station pair containing:
#'   - station1, station2: station pair
#'   - distance_km: distance between stations
#'   - optimal_lag: lag with max correlation, positive when station1 leads (see
#'     [cross_correlation_stations()])
#'   - max_correlation: correlation at optimal lag
#'   - expected_lag: expected travel time (hours) of swell over the straight-line
#'     distance at the deep-water group velocity for a period of 10 s; `NA` when
#'     the line crosses land or could not be checked
#'   - n_obs: hours in which both stations have a reading
#'   - n_pairs_optimal: hour pairs behind the correlation at the optimal lag
#'   - sea_path: `"clear"`, `"land"` or `"unknown"` (see `read_station_paths()`)
#'   - expected_lag_text: `expected_lag`, or why there is none
#'
#' @examples
#' \dontrun{
#' data <- data.frame(
#'   time = rep(seq(as.POSIXct("2024-01-01"), by = "hour", length.out = 100), 2),
#'   station_id = rep(c("M2", "M3"), each = 100),
#'   wave_height = c(rnorm(100, 3, 1), rnorm(100, 2.5, 0.8))
#' )
#' analyze_station_pairs(data)
#' }
#' @export
analyze_station_pairs <- function(
    data,
    variable = "wave_height",
    max_lag = 48
) {
  stations <- sort(unique(data$station_id))
  station_info <- get_station_info()
  dist_matrix <- station_distance_matrix(station_info)
  paths <- read_station_paths()

  # Generate all unique pairs
  pairs <- utils::combn(stations, 2, simplify = FALSE)

  results <- lapply(pairs, function(pair) {
    ccf_result <- cross_correlation_stations(
      data, pair[1], pair[2], variable, max_lag
    )

    dist_km <- dist_matrix[pair[1], pair[2]]

    # Expected lag: straight-line distance at the group velocity of the
    # reference swell period; none where the line crosses land
    sea_path <- station_path_status(paths, pair[1], pair[2])
    expected_lag_hours <- expected_lag_values(dist_km, sea_path, swell_reference_period_s)[1, 1]

    data.frame(
      station1 = pair[1],
      station2 = pair[2],
      distance_km = dist_km,
      optimal_lag = ccf_result$optimal_lag,
      max_correlation = ccf_result$max_correlation,
      expected_lag = round(expected_lag_hours, 1),
      n_obs = ccf_result$n_obs,
      n_pairs_optimal = ccf_result$n_pairs_optimal,
      sea_path = sea_path,
      expected_lag_text = format_expected_lag(expected_lag_hours, sea_path),
      stringsAsFactors = FALSE
    )
  })

  do.call(rbind, results)
}

#' Predict Station from Another with Optimal Lag
#'
#' @description
#' Straight-line fit of one station on another `lag_hours` earlier, by default at
#' the lag with the largest correlation. Readings are paired by clock time, so
#' the lag is in hours whatever gaps the record has.
#'
#' `r_squared` and `rmse` are in-sample: the line is fitted to the same hours it
#' is scored on, and the default lag is chosen on them too. With a negative lag
#' the target leads, so the fit is not a forecast.
#'
#' @param data Data frame with columns: time, station_id, and the variable
#' @param predictor_station Station to use as predictor (e.g., "M6")
#' @param target_station Station to predict (e.g., "M2")
#' @param variable Variable to predict (default: "wave_height")
#' @param lag_hours Lag in hours, positive when the predictor leads (see
#'   [cross_correlation_stations()]). `NULL` uses the optimal lag.
#'
#' @return List with:
#'   - model: lm object
#'   - r_squared: in-sample R-squared
#'   - rmse: in-sample root mean squared error
#'   - lag_hours, n_obs: the lag used and the number of hour pairs
#'   - predictions: data frame with actual and predicted values
#'
#'   With too little data, `error` is set, `lag_hours`, `r_squared` and `rmse`
#'   are `NA`, and there is no model.
#'
#' @examples
#' \dontrun{
#' data <- data.frame(
#'   time = rep(seq(as.POSIXct("2024-01-01"), by = "hour", length.out = 200), 2),
#'   station_id = rep(c("M6", "M2"), each = 200),
#'   wave_height = c(rnorm(200, 3, 1), rnorm(200, 2.5, 0.8))
#' )
#' predict_station_lagged(data, "M6", "M2", lag_hours = 6)
#' }
#' @export
predict_station_lagged <- function(
    data,
    predictor_station,
    target_station,
    variable = "wave_height",
    lag_hours = NULL
) {
  # If lag not specified, find optimal lag
  if (is.null(lag_hours)) {
    ccf_result <- cross_correlation_stations(
      data, predictor_station, target_station, variable
    )
    lag_hours <- ccf_result$optimal_lag
    if (!is.na(lag_hours)) {
      cli::cli_alert_info(
        "Using optimal lag of {lag_hours} hours (r = {round(ccf_result$max_correlation, 3)})"
      )
    }
  }

  # Filter to each station
  predictor_data <- data[data$station_id == predictor_station, c("time", variable)]
  target_data <- data[data$station_id == target_station, c("time", variable)]

  names(predictor_data) <- c("time", "predictor")
  names(target_data) <- c("time", "target")

  # Shift predictor time forward by lag (predictor leads)
  predictor_data$time_shifted <- predictor_data$time + lag_hours * 3600

  # Merge on shifted time
  merged <- merge(
    predictor_data[, c("time_shifted", "predictor")],
    target_data,
    by.x = "time_shifted",
    by.y = "time",
    all = FALSE
  )
  names(merged)[1] <- "time"

  # Remove NAs
  merged <- merged[complete.cases(merged), ]

  if (nrow(merged) < 100) {
    cli::cli_alert_warning("Insufficient data for prediction model")
    return(list(
      r_squared = NA_real_,
      rmse = NA_real_,
      lag_hours = lag_hours,
      predictor_station = predictor_station,
      target_station = target_station,
      variable = variable,
      n_obs = nrow(merged),
      error = "Insufficient data"
    ))
  }

  # Fit simple linear model
  model <- stats::lm(target ~ predictor, data = merged)

  # Calculate metrics
  predictions <- stats::predict(model, merged)
  residuals <- merged$target - predictions
  rmse <- sqrt(mean(residuals^2))
  r_squared <- summary(model)$r.squared

  list(
    model = model,
    r_squared = r_squared,
    rmse = rmse,
    lag_hours = lag_hours,
    predictor_station = predictor_station,
    target_station = target_station,
    variable = variable,
    n_obs = nrow(merged),
    predictions = data.frame(
      time = merged$time,
      actual = merged$target,
      predicted = predictions,
      residual = residuals
    )
  )
}

#' Sentences Summarising the Fits From One Station
#'
#' Which target the predictor explains most and least of, with the lags, taken
#' from the fits themselves, and what the R-squared does not show.
#'
#' @param summary Data frame with `target_station`, `lag_hours` and `r_squared`,
#'   one row per target.
#' @param predictor Predictor station ID.
#' @return Character string.
#' @noRd
prediction_summary_text <- function(summary, predictor = "M6") {
  fits <- summary[!is.na(summary$r_squared), ]
  if (nrow(fits) == 0) {
    return(paste("Too few hours in common to fit any station from", predictor, "readings."))
  }
  one <- function(i) {
    lag <- fits$lag_hours[i]
    lead <- if (lag == 0) {
      "no lead either way"
    } else {
      sprintf("%s leading by %d h", if (lag > 0) predictor else fits$target_station[i],
              as.integer(abs(lag)))
    }
    sprintf("%s (%.2f, %s)", fits$target_station[i], fits$r_squared[i], lead)
  }
  text <- sprintf("R\u00b2 is largest at %s", one(which.max(fits$r_squared)))
  if (nrow(fits) > 1) {
    text <- paste0(text, " and smallest at ", one(which.min(fits$r_squared)))
  }
  text <- paste0(
    text, ". R\u00b2 is in-sample: the line is fitted to, and the lag chosen on, the same ",
    "hours it is scored on, so it says how closely the two records move together, not ",
    "how accurate a forecast would be."
  )
  no_lead <- fits$target_station[fits$lag_hours <= 0]
  if (length(no_lead) > 0) {
    text <- paste0(text, " ", predictor, " does not lead, so the fit is not a forecast at ",
                   paste(no_lead, collapse = ", "), ".")
  }
  text
}

#' Fit Bivariate Copula for Joint Extremes
#'
#' @description
#' Fits a copula model to capture the joint dependence structure between
#' two stations, especially in the tails (extremes).
#'
#' @param data Data frame with columns: time, station_id, and the variable
#' @param station1,station2 Station IDs to analyze
#' @param variable Variable to analyze (default: "wave_height")
#' @param copula_family Copula family: "gaussian", "t", "clayton", "gumbel", "frank"
#'

#' @return List with:
#'   - copula: fitted copula object
#'   - parameters: copula parameters
#'   - tau: Kendall's tau (rank correlation)
#'   - tail_dependence: lower and upper tail dependence coefficients
#'
#' @export
fit_bivariate_copula <- function(
    data,
    station1,
    station2,
    variable = "wave_height",
    copula_family = "gumbel"
) {
  if (!requireNamespace("copula", quietly = TRUE)) {
    cli::cli_abort("Package 'copula' is required. Add it to your Nix environment.")
  }

  # Filter to each station
  data1 <- data[data$station_id == station1, c("time", variable)]
  data2 <- data[data$station_id == station2, c("time", variable)]

  names(data1) <- c("time", "value1")
  names(data2) <- c("time", "value2")

  # Merge on time
  merged <- merge(data1, data2, by = "time", all = FALSE)
  merged <- merged[complete.cases(merged), ]

  if (nrow(merged) < 500) {
    cli::cli_alert_warning("Insufficient data for copula fitting")
    return(list(error = "Insufficient data"))
  }

  cli::cli_progress_step(
    "Fitting {copula_family} copula to {station1}-{station2} ({nrow(merged)} obs)"
  )

  # Transform to pseudo-observations (empirical CDF, scaled to (0,1))
  u1 <- rank(merged$value1) / (nrow(merged) + 1)
  u2 <- rank(merged$value2) / (nrow(merged) + 1)
  pseudo_obs <- cbind(u1, u2)

  # Create copula object
  cop <- switch(
    copula_family,
    "gaussian" = copula::normalCopula(dim = 2),
    "t" = copula::tCopula(dim = 2),
    "clayton" = copula::claytonCopula(dim = 2),
    "gumbel" = copula::gumbelCopula(dim = 2),
    "frank" = copula::frankCopula(dim = 2),
    cli::cli_abort("Unknown copula family: {copula_family}")
  )

  # Fit copula
  fit <- copula::fitCopula(cop, pseudo_obs, method = "itau")

  # Extract parameters
  params <- copula::coef(fit)

  # Calculate Kendall's tau
  tau <- copula::tau(fit@copula)

  # Tail dependence (only meaningful for some copulas)
  tail_dep <- tryCatch(
    {
      lambda <- copula::lambda(fit@copula)
      list(lower = lambda[1], upper = lambda[2])
    },
    error = function(e) list(lower = NA, upper = NA)
  )

  cli::cli_alert_success(
    "Copula fit: tau = {round(tau, 3)}, upper tail dep = {round(tail_dep$upper, 3)}"
  )

  list(
    copula = fit,
    copula_family = copula_family,
    parameters = params,
    tau = tau,
    tail_dependence = tail_dep,
    station1 = station1,
    station2 = station2,
    variable = variable,
    n_obs = nrow(merged),
    pseudo_obs = pseudo_obs
  )
}

#' Analyze Joint Extremes Between Stations
#'
#' @description
#' Analyzes how often extreme events co-occur at multiple stations.
#'
#' @param data Data frame with columns: time, station_id, and the variable
#' @param variable Variable to analyze (default: "wave_height")
#' @param threshold_quantile Quantile threshold for "extreme" (default: 0.95)
#'
#' @return List with:
#'   - joint_extreme_counts: matrix of joint extreme event counts
#'   - conditional_probs: P(station j extreme | station i extreme)
#'   - extreme_events: data frame of all extreme events
#'
#' @examples
#' \dontrun{
#' data <- data.frame(
#'   time = rep(seq(as.POSIXct("2024-01-01"), by = "hour", length.out = 100), 2),
#'   station_id = rep(c("M2", "M3"), each = 100),
#'   wave_height = c(rnorm(100, 3, 1), rnorm(100, 2.5, 0.8))
#' )
#' analyze_joint_extremes(data)
#' }
#' @export
analyze_joint_extremes <- function(
    data,
    variable = "wave_height",
    threshold_quantile = 0.95
) {
  stations <- sort(unique(data$station_id))

  # Calculate threshold per station
  thresholds <- tapply(
    data[[variable]],
    data$station_id,
    function(x) stats::quantile(x, threshold_quantile, na.rm = TRUE)
  )

  # Flag extreme observations
  data$is_extreme <- mapply(
    function(val, station) {
      if (is.na(val)) return(FALSE)
      val >= thresholds[station]
    },
    data[[variable]],
    data$station_id
  )

  # Pivot to wide format (one column per station)
  extreme_wide <- stats::reshape(
    as.data.frame(data[, c("time", "station_id", "is_extreme")]),
    direction = "wide",
    idvar = "time",
    timevar = "station_id",
    v.names = "is_extreme"
  )
  names(extreme_wide) <- gsub("is_extreme\\.", "", names(extreme_wide))

  # Count joint extremes for each pair
  n_stations <- length(stations)
  joint_counts <- matrix(0, n_stations, n_stations)
  rownames(joint_counts) <- stations
  colnames(joint_counts) <- stations

  for (i in seq_along(stations)) {
    for (j in seq_along(stations)) {
      si <- stations[i]
      sj <- stations[j]
      if (si %in% names(extreme_wide) && sj %in% names(extreme_wide)) {
        joint_counts[i, j] <- sum(
          extreme_wide[[si]] & extreme_wide[[sj]],
          na.rm = TRUE
        )
      }
    }
  }

  # Calculate conditional probabilities
  # P(j extreme | i extreme) = count(both extreme) / count(i extreme)
  marginal_counts <- diag(joint_counts)
  cond_probs <- joint_counts / marginal_counts

  # Identify all extreme events with station info
  extreme_events <- data[data$is_extreme, c("time", "station_id", variable)]
  extreme_events <- extreme_events[order(extreme_events$time), ]

  list(
    joint_extreme_counts = joint_counts,
    conditional_probs = round(cond_probs, 3),
    marginal_counts = marginal_counts,
    threshold_quantile = threshold_quantile,
    thresholds = thresholds,
    extreme_events = extreme_events,
    n_joint_any = sum(rowSums(extreme_wide[, stations], na.rm = TRUE) > 1)
  )
}

#' Create Joint Analysis Summary
#'
#' @description
#' Comprehensive summary of joint dependencies across all stations.
#'
#' @param data Data frame with buoy data
#' @param variable Variable to analyze (default: "wave_height")
#'
#' @return List containing all joint analysis results
#' @examples
#' \dontrun{
#' data <- data.frame(
#'   time = rep(seq(as.POSIXct("2024-01-01"), by = "hour", length.out = 100), 2),
#'   station_id = rep(c("M2", "M3"), each = 100),
#'   wave_height = c(rnorm(100, 3, 1), rnorm(100, 2.5, 0.8))
#' )
#' joint_analysis_summary(data)
#' }
#' @export
joint_analysis_summary <- function(data, variable = "wave_height") {
  cli::cli_h1("Joint Distribution Analysis")

  # Station info and distances
  station_info <- get_station_info()
  dist_matrix <- station_distance_matrix(station_info)

  cli::cli_h2("Cross-Correlations")
  pair_analysis <- analyze_station_pairs(data, variable)

  cli::cli_h2("Joint Extremes")
  joint_extremes <- analyze_joint_extremes(data, variable)

  cli::cli_h2("M6 Prediction Models")
  # M6 is furthest offshore - test if it predicts others
  m6_predictions <- lapply(c("M2", "M3", "M4", "M5"), function(target) {
    tryCatch(
      predict_station_lagged(data, "M6", target, variable),
      error = function(e) list(error = e$message)
    )
  })
  names(m6_predictions) <- c("M2", "M3", "M4", "M5")

  list(
    station_info = station_info,
    distance_matrix = dist_matrix,
    pair_correlations = pair_analysis,
    joint_extremes = joint_extremes,
    m6_predictions = m6_predictions,
    variable = variable
  )
}

#' Gumbel Copula Parameter by Inversion of Kendall Tau
#'
#' For the bivariate Gumbel copula, Kendall tau = 1 - 1/alpha, hence
#' alpha = 1 / (1 - tau). This is exactly what
#' `copula::fitCopula(gumbelCopula(dim = 2), u, method = "itau")` returns
#' (copula `iTauGumbelCopula()`), but lets the caller supply tau from an
#' O(n log n) routine such as [kendallknight::kendall_cor()] instead of the
#' O(n^2) `stats::cor(method = "kendall")` that `fitCopula()` uses internally.
#'
#' @param tau Kendall tau (scalar).
#' @return Gumbel `alpha` (>= 1). Negative tau is mapped to `alpha = 1`
#'   (independence), as `copula` does (it also warns; not repeated here).
#'   Errors when tau is `NA` or >= 1 (alpha is infinite), as `fitCopula()`
#'   does.
#' @keywords internal
#' @noRd
gumbel_alpha_from_tau <- function(tau) {
  if (is.na(tau) || tau >= 1) cli::cli_abort(c("x" = "Cannot invert Kendall tau = {.val {tau}} for a Gumbel copula."))
  1 / (1 - max(tau, 0))
}

#' Compute Pairwise Extremal Dependence Across Stations
#'
#' @description
#' Estimates the upper tail dependence coefficient (lambda_U) for all unique
#' station pairs using a Gumbel copula. For Gumbel copula with parameter alpha,
#' lambda_U = 2 - 2^(1/alpha). Bootstrap confidence intervals assess whether
#' lambda_U is significantly greater than zero (H1: spatial coherence of extremes).
#'
#' Also computes empirical chi statistics at multiple quantile levels and
#' Kendall's tau for overall rank dependence.
#'
#' @param data Data frame with columns: `time` (POSIXct), `station_id` (character),
#'   and the variable specified by `variable`.
#' @param variable Variable to analyze (default: `"wave_height"`).
#' @param threshold_quantile Quantile levels at which to compute empirical chi
#'   (default: `seq(0.9, 0.99, by = 0.01)`).
#' @param n_bootstrap Number of bootstrap replicates for lambda CI (default: 100).
#' @param boot_subsample Maximum observations per bootstrap replicate. Subsampling
#'   speeds computation for large datasets (default: 5000).
#' @param station_info Optional data frame with station metadata (from
#'   [get_station_info()]). If `NULL`, uses the default 5-station network.
#'
#' @return List with:
#'   \describe{
#'     \item{dependence_table}{Data frame with columns: `station1`, `station2`,
#'       `distance_km`, `kendall_tau`, `lambda_upper`, `lambda_lower`,
#'       `lambda_upper_ci_low`, `lambda_upper_ci_high`, `n_concurrent`,
#'       `copula_alpha`, `chi_q95`, `chi_q99`, `h1_significant` (logical).}
#'     \item{method}{Character: `"gumbel_copula"`.}
#'     \item{n_bootstrap}{Integer: number of bootstrap replicates used.}
#'     \item{threshold_quantile}{Numeric vector of quantile levels for chi.}
#'   }
#'   If the copula package is unavailable or no valid pairs exist, returns
#'   a list with an `error` field.
#'
#' @family joint-analysis
#' @export
#' @examples
#' \dontrun{
#' con <- connect_duckdb()
#' data <- query_buoy_data(con, variables = c("time", "station_id", "wave_height"))
#' result <- compute_extremal_dependence(data)
#' result$dependence_table
#' DBI::dbDisconnect(con)
#' }
compute_extremal_dependence <- function(
    data,
    variable = "wave_height",
    threshold_quantile = seq(0.9, 0.99, by = 0.01),
    n_bootstrap = 100,
    boot_subsample = 5000,
    station_info = NULL
) {
  if (!requireNamespace("copula", quietly = TRUE)) {
    cli::cli_abort(c(
      "x" = "Package {.pkg copula} is required for extremal dependence analysis.",
      "i" = "Add {.pkg copula} to your Nix environment."
    ))
  }

  # Validate inputs
  required_cols <- c("time", "station_id", variable)
  missing_cols <- setdiff(required_cols, names(data))
  if (length(missing_cols) > 0) {
    cli::cli_abort(c(
      "x" = "Missing required columns: {.val {missing_cols}}",
      "i" = "Data must contain: {.val {required_cols}}"
    ))
  }

  if (is.null(station_info)) {
    station_info <- get_station_info()
  }
  dist_matrix <- station_distance_matrix(station_info)

  stations <- sort(unique(data$station_id))
  if (length(stations) < 2) {
    cli::cli_abort(c(
      "x" = "Need at least 2 stations, found {length(stations)}.",
      "i" = "Check {.arg data$station_id}."
    ))
  }

  pairs <- utils::combn(stations, 2, simplify = FALSE)
  cli::cli_alert_info(
    "Computing extremal dependence for {length(pairs)} station pairs ({n_bootstrap} bootstrap replicates)"
  )

  results <- lapply(pairs, function(pair) {
    s1 <- pair[1]
    s2 <- pair[2]

    # Align observations by time
    d1 <- data[data$station_id == s1, c("time", variable)]
    d2 <- data[data$station_id == s2, c("time", variable)]
    names(d1) <- c("time", "v1")
    names(d2) <- c("time", "v2")

    joined <- merge(d1, d2, by = "time", all = FALSE)
    joined <- joined[stats::complete.cases(joined), ]

    if (nrow(joined) < 100) {
      cli::cli_alert_warning(
        "Skipping {s1}-{s2}: only {nrow(joined)} concurrent observations"
      )
      return(NULL)
    }

    # Empirical chi at quantile levels
    chi_vals <- vapply(threshold_quantile, function(q) {
      u1 <- stats::quantile(joined$v1, q)
      u2 <- stats::quantile(joined$v2, q)
      n_s1_exceed <- sum(joined$v1 > u1)
      if (n_s1_exceed == 0) return(NA_real_)
      sum(joined$v1 > u1 & joined$v2 > u2) / n_s1_exceed
    }, numeric(1))
    names(chi_vals) <- paste0("q", threshold_quantile)

    # Kendall's tau — O(n log n) via kendallknight, no subsampling needed
    tau <- kendallknight::kendall_cor(joined$v1, joined$v2)

    # Fit Gumbel copula for upper tail dependence by inversion of Kendall tau
    # (identical estimator to copula::fitCopula(method = "itau")). The copula
    # package computes tau with the O(n^2) stats::cor(method = "kendall"),
    # which dominated the pipeline (n ~ 5e4 per pair, 250 bootstrap resamples
    # per pair); kendallknight gives the same tau-b in O(n log n).
    cop_result <- tryCatch({
      alpha <- gumbel_alpha_from_tau(tau)
      lambda_U <- 2 - 2^(1 / alpha)

      # Bootstrap CI for lambda_U. tau is rank-based, so it is computed on the
      # raw values (same ties as the pseudo-observations used by copula).
      boot_n <- min(nrow(joined), boot_subsample)
      lambda_boot <- replicate(n_bootstrap, {
        idx <- sample(nrow(joined), boot_n, replace = TRUE)
        tryCatch({
          tau_b <- kendallknight::kendall_cor(joined$v1[idx], joined$v2[idx])
          2 - 2^(1 / gumbel_alpha_from_tau(tau_b))
        }, error = function(e) NA_real_)
      })
      lambda_ci <- stats::quantile(lambda_boot, c(0.025, 0.975), na.rm = TRUE)

      list(
        alpha = alpha,
        lambda_U = lambda_U,
        ci_low = unname(lambda_ci[1]),
        ci_high = unname(lambda_ci[2])
      )
    }, error = function(e) {
      cli::cli_alert_warning("Copula fit failed for {s1}-{s2}: {e$message}")
      list(alpha = NA_real_, lambda_U = NA_real_, ci_low = NA_real_, ci_high = NA_real_)
    })

    # Distance
    dist_km <- if (s1 %in% rownames(dist_matrix) && s2 %in% colnames(dist_matrix)) {
      dist_matrix[s1, s2]
    } else {
      NA_real_
    }

    data.frame(
      station1 = s1,
      station2 = s2,
      distance_km = dist_km,
      kendall_tau = tau,
      lambda_upper = cop_result$lambda_U,
      # Gumbel copula has lambda_L = 0 by construction (upper-tail-only dependence)
      lambda_lower = 0,
      lambda_upper_ci_low = cop_result$ci_low,
      lambda_upper_ci_high = cop_result$ci_high,
      n_concurrent = nrow(joined),
      copula_alpha = cop_result$alpha,
      chi_q95 = chi_vals["q0.95"],
      chi_q99 = chi_vals["q0.99"],
      h1_significant = !is.na(cop_result$ci_low) && cop_result$ci_low > 0,
      stringsAsFactors = FALSE,
      row.names = NULL
    )
  })

  dep_table <- do.call(rbind, Filter(Negate(is.null), results))
  row.names(dep_table) <- NULL

  if (is.null(dep_table) || nrow(dep_table) == 0) {
    return(list(
      dependence_table = data.frame(),
      method = "gumbel_copula",
      n_bootstrap = n_bootstrap,
      threshold_quantile = threshold_quantile,
      error = "No valid station pairs with sufficient concurrent data"
    ))
  }

  n_sig <- sum(dep_table$h1_significant, na.rm = TRUE)
  cli::cli_alert_success(
    "{n_sig}/{nrow(dep_table)} pairs show significant positive extremal dependence (lambda CI > 0)"
  )

  list(
    dependence_table = dep_table,
    method = "gumbel_copula",
    n_bootstrap = n_bootstrap,
    threshold_quantile = threshold_quantile
  )
}
