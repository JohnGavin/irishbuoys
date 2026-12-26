#' Trend Analysis and Seasonal Decomposition Functions
#'
#' @description
#' Functions for analyzing temporal trends in wave and wind data,
#' including seasonal decomposition and long-term trend estimation.
#'
#' @name trend_analysis
#' @keywords internal
NULL

#' Perform STL Decomposition
#'
#' @description
#' Applies Seasonal-Trend decomposition using Loess (STL) to a time series.
#' This separates the signal into seasonal, trend, and remainder components.
#'
#' @param data Data frame with time and value columns
#' @param variable Name of the variable to decompose (default: "wave_height")
#' @param time_col Name of the time column (default: "time")
#' @param frequency Seasonal frequency (default: "daily" = 24 hours)
#'
#' @return List with:
#'   - decomposition: stl object
#'   - components: data frame with time, seasonal, trend, remainder
#'   - summary: summary statistics of each component
#'
#' @export
#' @examples
#' \dontrun{
#' con <- connect_duckdb()
#' data <- query_buoy_data(con, stations = "M3")
#' stl_result <- decompose_stl(data)
#' DBI::dbDisconnect(con)
#' }
decompose_stl <- function(
    data,
    variable = "wave_height",
    time_col = "time",
    frequency = "daily"
) {

  cli::cli_progress_step("Performing STL decomposition...")

  # Ensure time is sorted
  data <- data[order(data[[time_col]]), ]

  # Create time series
  values <- data[[variable]]

  # Determine frequency
  freq <- switch(
    frequency,
    "daily" = 24,       # 24 hours in a day
    "weekly" = 168,     # 168 hours in a week
    "monthly" = 720,    # ~720 hours in a month
    "annual" = 8766,    # ~8766 hours in a year
    24                  # default to daily
  )

  # Remove NAs for decomposition
  valid_idx <- !is.na(values)

  if (sum(valid_idx) < 2 * freq) {
    cli::cli_abort("Insufficient data for STL decomposition. Need at least {2 * freq} observations.")
  }

  # Interpolate missing values for time series
  values_interp <- stats::approx(
    x = which(valid_idx),
    y = values[valid_idx],
    xout = 1:length(values),
    rule = 2
  )$y

  # Create ts object
  ts_data <- stats::ts(values_interp, frequency = freq)

  # STL decomposition
  stl_result <- stats::stl(ts_data, s.window = "periodic")

  # Extract components
  components <- data.frame(
    time = data[[time_col]],
    original = values,
    seasonal = as.numeric(stl_result$time.series[, "seasonal"]),
    trend = as.numeric(stl_result$time.series[, "trend"]),
    remainder = as.numeric(stl_result$time.series[, "remainder"])
  )

  # Summary statistics
  summary_stats <- data.frame(
    component = c("seasonal", "trend", "remainder"),
    mean = c(
      mean(components$seasonal, na.rm = TRUE),
      mean(components$trend, na.rm = TRUE),
      mean(components$remainder, na.rm = TRUE)
    ),
    sd = c(
      stats::sd(components$seasonal, na.rm = TRUE),
      stats::sd(components$trend, na.rm = TRUE),
      stats::sd(components$remainder, na.rm = TRUE)
    ),
    variance_pct = c(
      100 * stats::var(components$seasonal, na.rm = TRUE),
      100 * stats::var(components$trend, na.rm = TRUE),
      100 * stats::var(components$remainder, na.rm = TRUE)
    ) / stats::var(values, na.rm = TRUE)
  )

  cli::cli_alert_success("STL decomposition complete")
  cli::cli_alert_info("Variance explained - Seasonal: {round(summary_stats$variance_pct[1], 1)}%, Trend: {round(summary_stats$variance_pct[2], 1)}%")

  return(list(
    decomposition = stl_result,
    components = components,
    summary = summary_stats,
    frequency = freq,
    variable = variable
  ))
}

#' Calculate Seasonal Means
#'
#' @description
#' Calculates mean values by month and season for a variable. All readings are
#' pooled, so a station counts for more in the months it reported more often.
#'
#' @param data Data frame with time and value columns
#' @param variable Name of the variable (default: "wave_height")
#' @param time_col Name of the time column (default: "time")
#'
#' @return List with:
#'   - monthly: mean values by month
#'   - seasonal: mean values by season (DJF, MAM, JJA, SON)
#'
#' @examples
#' set.seed(1)
#' data <- data.frame(
#'   time = seq(as.POSIXct("2020-01-01"), by = "hour", length.out = 1000),
#'   wave_height = 2 + sin(seq(0, 20, length.out = 1000)) + rnorm(1000, 0, 0.3)
#' )
#' result <- calculate_seasonal_means(data)
#' result$monthly
#' result$seasonal
#'
#' @export
calculate_seasonal_means <- function(
    data,
    variable = "wave_height",
    time_col = "time"
) {

  cli::cli_progress_step("Calculating seasonal means...")

  # Ensure time is POSIXct
  if (!inherits(data[[time_col]], "POSIXct")) {
    data[[time_col]] <- as.POSIXct(data[[time_col]])
  }

  # Extract month
  data$month <- as.integer(format(data[[time_col]], "%m"))

  # Monthly means
  monthly <- stats::aggregate(
    data[[variable]],
    by = list(month = data$month),
    FUN = function(x) c(
      mean = mean(x, na.rm = TRUE),
      sd = stats::sd(x, na.rm = TRUE),
      median = stats::median(x, na.rm = TRUE),
      n = sum(!is.na(x))
    )
  )
  monthly <- data.frame(
    month = monthly$month,
    mean = monthly$x[, 1],
    sd = monthly$x[, 2],
    median = monthly$x[, 3],
    n = monthly$x[, 4]
  )

  # Add month names
  monthly$month_name <- month.abb[monthly$month]

  # Seasonal means (meteorological seasons)
  data$season <- dplyr::case_when(
    data$month %in% c(12, 1, 2) ~ "Winter (DJF)",
    data$month %in% c(3, 4, 5) ~ "Spring (MAM)",
    data$month %in% c(6, 7, 8) ~ "Summer (JJA)",
    data$month %in% c(9, 10, 11) ~ "Autumn (SON)"
  )

  seasonal <- stats::aggregate(
    data[[variable]],
    by = list(season = data$season),
    FUN = function(x) c(
      mean = mean(x, na.rm = TRUE),
      sd = stats::sd(x, na.rm = TRUE),
      max = max(x, na.rm = TRUE),
      n = sum(!is.na(x))
    )
  )
  seasonal <- data.frame(
    season = seasonal$season,
    mean = seasonal$x[, 1],
    sd = seasonal$x[, 2],
    max = seasonal$x[, 3],
    n = seasonal$x[, 4]
  )

  # Order seasons correctly
  season_order <- c("Winter (DJF)", "Spring (MAM)", "Summer (JJA)", "Autumn (SON)")
  seasonal <- seasonal[match(season_order, seasonal$season), ]

  cli::cli_alert_success("Seasonal means calculated")

  return(list(
    monthly = monthly,
    seasonal = seasonal,
    variable = variable
  ))
}

# Rules for every published trend. They were set from the coverage table alone
# (hours with a reading per station and month, 2019-01 to 2026-06), before any
# slope was computed with them:
# - min_month_coverage: a month counts when at least 70% of its hours have a
#   reading, so a month mean is not made of a few days.
# - min_year_months: a station's year is whole when at least 10 of its months
#   count. In the table that keeps M5 for 2019-2025, M6 for 2019, 2021 and
#   2023-2025, and M2, M3 and M4 for 2021-2025; it drops the thin first years
#   and the unfinished last one.
# - min_years: a trend "per decade" is published only from 10 whole years.
#   With fewer, the number would extend the record beyond its own length. The
#   table has 7, so nothing in this record can be published as a trend yet.
trend_rules <- list(
  min_month_coverage = 0.7,
  min_year_months = 10L,
  min_years = 10L,
  conf_level = 0.95
)

#' Month Means per Station, and Which of Them Count
#'
#' @param data Data frame with the variable, a time column and, if there is more
#'   than one station, `station_id`. One row per station and hour.
#' @param variable,time_col Column names.
#' @return Data frame with one row per station and month: `station_id`, `year`,
#'   `month`, `mean`, `coverage` (share of the month's hours with a reading) and
#'   `used` (the month counts and belongs to a whole station year, see
#'   `trend_rules`).
#' @noRd
monthly_station_means <- function(data, variable = "wave_height", time_col = "time") {
  station <- if ("station_id" %in% names(data)) as.character(data$station_id) else rep("all", nrow(data))
  has_value <- !is.na(data[[variable]])
  time <- as.POSIXct(data[[time_col]])[has_value]
  d <- data.frame(
    station_id = station[has_value],
    year = as.integer(format(time, "%Y", tz = "UTC")),
    month = as.integer(format(time, "%m", tz = "UTC")),
    value = data[[variable]][has_value]
  )
  out <- d |>
    dplyr::summarise(mean = mean(.data$value), n = dplyr::n(),
                     .by = c("station_id", "year", "month")) |>
    dplyr::arrange(.data$station_id, .data$year, .data$month)
  hours <- 24 * lubridate::days_in_month(
    as.Date(sprintf("%04d-%02d-01", out$year, out$month))
  )
  out$coverage <- out$n / unname(hours)
  covered <- out$coverage >= trend_rules$min_month_coverage
  months <- stats::ave(as.integer(covered), out$station_id, out$year, FUN = sum)
  out$used <- covered & months >= trend_rules$min_year_months
  as.data.frame(out)
}

#' How Each Year Differs From the Average Year, Within Station
#'
#' Fits month means as a level for every station and calendar month plus a
#' year effect shared by the stations. A year is then compared only with other
#' years at the same station and in the same calendar month, so neither a
#' station joining late nor a missing month can look like a change.
#'
#' @param monthly Data frame from `monthly_station_means()`.
#' @return Data frame with `year`, `effect` (difference from the mean of the
#'   years, in the variable's unit) and `n_stations`. No rows when fewer than
#'   two years count or no station links them.
#' @noRd
year_effects <- function(monthly) {
  none <- data.frame(year = integer(), effect = numeric(), n_stations = integer())
  used <- monthly[monthly$used, ]
  years <- sort(unique(used$year))
  if (length(years) < 2) return(none)
  cell <- interaction(used$station_id, used$month, drop = TRUE)
  # years x cells, cell means removed: the within-station, within-month fit
  design <- vapply(years[-1], function(y) as.numeric(used$year == y), numeric(nrow(used)))
  design <- matrix(design, nrow = nrow(used))
  within <- function(v) v - stats::ave(v, cell)
  fit <- stats::lm.fit(apply(design, 2, within), within(used$mean))
  if (fit$rank < length(years) - 1) return(none)
  effect <- c(0, unname(fit$coefficients))
  data.frame(
    year = years,
    effect = effect - mean(effect),
    n_stations = vapply(years, function(y) {
      length(unique(used$station_id[used$year == y]))
    }, integer(1))
  )
}

#' Straight Line Through the Year Effects
#'
#' The year is the unit. Hours and months within a year may be correlated in any
#' way, and so may the stations, without making the interval too narrow: all of
#' that ends up in the scatter of the years about the line, which sets the
#' interval (Student t, number of years minus 2 degrees of freedom). What is
#' assumed is that the scatter of one year does not carry over to the next; so
#' few years cannot test that, and if it did carry over the interval would be
#' too narrow. Years count equally, whatever number of stations they rest on.
#'
#' @param effects Data frame from `year_effects()`.
#' @return List with `model`, `estimate_per_decade`, `ci_low`, `ci_high`,
#'   `p_value` and `r_squared` (`NA` with fewer than three years).
#' @noRd
fit_year_effects <- function(effects) {
  if (nrow(effects) < 3) {
    return(list(model = NULL, estimate_per_decade = NA_real_, ci_low = NA_real_,
                ci_high = NA_real_, p_value = NA_real_, r_squared = NA_real_))
  }
  model <- stats::lm(effect ~ year, data = effects)
  fit <- summary(model)
  ci <- stats::confint(model, "year", level = trend_rules$conf_level)
  list(
    model = model,
    estimate_per_decade = 10 * unname(stats::coef(model)["year"]),
    ci_low = 10 * ci[1, 1],
    ci_high = 10 * ci[1, 2],
    p_value = fit$coefficients["year", "Pr(>|t|)"],
    r_squared = fit$r.squared
  )
}

#' Sentences for an Annual Trend, Written From Its Numbers
#'
#' @param trend List with the fields of [calculate_annual_trends()].
#' @return Character string: estimate and interval first, then whether the
#'   record is long enough to call it a trend.
#' @noRd
annual_trend_note <- function(trend) {
  label <- gsub("_", " ", trend$variable)
  if (is.na(trend$estimate_per_decade)) {
    return(sprintf(
      "No change can be estimated for %s: that needs at least 3 whole years, linked by a station that reported in more than one of them.",
      label
    ))
  }
  unit <- c(wave_height = "m", hmax = "m", wind_speed = "kn", gust = "kn",
            sea_temperature = "\u00b0C")[trend$variable]
  unit <- if (is.na(unit)) "units" else unname(unit)
  text <- sprintf(
    "Fitted change in %s: %+.2f %s per decade (%g%% interval %+.2f to %+.2f), from %d whole years between %d and %d.",
    label, trend$estimate_per_decade, unit, 100 * trend$conf_level,
    trend$ci_low, trend$ci_high, trend$n_years, trend$first_year, trend$last_year
  )
  if (!trend$trend_supported) {
    text <- paste(text, sprintf(
      "This record is too short to support a trend, so none is reported; that takes %d whole years.",
      trend_rules$min_years
    ))
  }
  if (trend$ci_low <= 0 && trend$ci_high >= 0) {
    text <- paste(text, "The interval includes both a rise and a fall.")
  }
  text
}

#' Say Which Years Rest on Few Stations
#'
#' @param trend List with the fields of [calculate_annual_trends()].
#' @param max_stations A year with at most this many stations is named.
#' @return A sentence, or `""` when no year is that thin.
#' @noRd
thin_years_note <- function(trend, max_stations = 2L) {
  thin <- trend$year_effects[trend$year_effects$n_stations <= max_stations, ]
  if (nrow(thin) == 0L) {
    return("")
  }
  words <- c("one station", "two stations", "three stations", "four stations")
  parts <- paste(thin$year, "rests on", words[thin$n_stations])
  if (length(parts) > 1L) {
    parts[-1] <- sub(" rests on ", " on ", parts[-1], fixed = TRUE)
    parts <- paste(paste(parts[-length(parts)], collapse = ", "), "and", parts[length(parts)])
  }
  paste0(
    "For ", gsub("_", " ", trend$variable), ", ", parts,
    " with a whole year of readings, so ",
    if (nrow(thin) == 1L) "that year says" else "those years say",
    " more about ", if (all(thin$n_stations == 1L)) "that station" else "those stations",
    " than about the network, yet ",
    if (nrow(thin) == 1L) "it counts" else "they count",
    " as much as the other years in the fitted line."
  )
}

#' Calculate Annual Trends
#'
#' @description
#' Yearly statistics, and the change per decade within stations.
#'
#' The change is estimated in two steps. First, month means are compared between
#' years at the same station and in the same calendar month, which gives one
#' effect per year. Then a straight line is fitted through the year effects.
#' Only whole years count: at least 70% of the hours in at least 10 months at a
#' station. The interval comes from the scatter of the years about the line, so
#' correlation between hours, months and stations does not make it too narrow;
#' it assumes that one year's scatter does not carry over to the next.
#'
#' A trend is reported only from 10 whole years. With fewer,
#' `trend_per_decade`, `p_value` and `r_squared` are `NA`, and the estimate and
#' interval show what the short record does and does not rule out.
#'
#' @param data Data frame with hourly time and value columns, and `station_id`
#'   when there is more than one station
#' @param variable Name of the variable (default: "wave_height")
#' @param time_col Name of the time column (default: "time")
#'
#' @return List with:
#'   - annual_stats: mean, max, etc. of all readings in each year, with
#'     `n_stations` and `n_whole_stations`. These pool whichever stations
#'     reported, so they are not comparable between years.
#'   - year_effects: whole years, each as the difference from the average year
#'     within station and calendar month
#'   - trend_model: linear model through the year effects
#'   - estimate_per_decade, ci_low, ci_high, conf_level: fitted change per
#'     decade and its interval
#'   - n_years, first_year, last_year: whole years used
#'   - trend_supported: is the record long enough to report a trend?
#'   - trend_per_decade, p_value, r_squared: `NA` unless `trend_supported`
#'   - note: the result in words
#'
#' @examples
#' set.seed(1)
#' time <- seq(as.POSIXct("2018-01-01", tz = "UTC"),
#'             as.POSIXct("2021-12-31 23:00", tz = "UTC"), by = "hour")
#' data <- data.frame(time = time, wave_height = 2 + rnorm(length(time), 0, 0.3))
#' result <- calculate_annual_trends(data)
#' result$note
#'
#' @export
calculate_annual_trends <- function(
    data,
    variable = "wave_height",
    time_col = "time"
) {

  cli::cli_progress_step("Calculating annual trends...")

  # Ensure time is POSIXct
  if (!inherits(data[[time_col]], "POSIXct")) {
    data[[time_col]] <- as.POSIXct(data[[time_col]])
  }

  # Extract year
  data$year <- as.integer(format(data[[time_col]], "%Y", tz = "UTC"))

  # Annual statistics
  annual_stats <- stats::aggregate(
    data[[variable]],
    by = list(year = data$year),
    FUN = function(x) c(
      mean = mean(x, na.rm = TRUE),
      median = stats::median(x, na.rm = TRUE),
      sd = stats::sd(x, na.rm = TRUE),
      max = max(x, na.rm = TRUE),
      p90 = stats::quantile(x, 0.90, na.rm = TRUE),
      p99 = stats::quantile(x, 0.99, na.rm = TRUE),
      n = sum(!is.na(x))
    )
  )
  annual_stats <- data.frame(
    year = annual_stats$year,
    mean = annual_stats$x[, 1],
    median = annual_stats$x[, 2],
    sd = annual_stats$x[, 3],
    max = annual_stats$x[, 4],
    p90 = annual_stats$x[, 5],
    p99 = annual_stats$x[, 6],
    n = annual_stats$x[, 7]
  )

  monthly <- monthly_station_means(data, variable, time_col)
  stations_in <- function(rows) {
    vapply(annual_stats$year, function(y) {
      length(unique(monthly$station_id[rows & monthly$year == y]))
    }, integer(1))
  }
  annual_stats$n_stations <- stations_in(rep(TRUE, nrow(monthly)))
  annual_stats$n_whole_stations <- stations_in(monthly$used)

  effects <- year_effects(monthly)
  fit <- fit_year_effects(effects)
  n_years <- nrow(effects)
  supported <- n_years >= trend_rules$min_years && !is.na(fit$estimate_per_decade)
  if_supported <- function(x) if (supported) x else NA_real_

  result <- list(
    annual_stats = annual_stats,
    year_effects = effects,
    trend_model = fit$model,
    trend_per_decade = if_supported(fit$estimate_per_decade),
    p_value = if_supported(fit$p_value),
    r_squared = if_supported(fit$r_squared),
    estimate_per_decade = fit$estimate_per_decade,
    ci_low = fit$ci_low,
    ci_high = fit$ci_high,
    conf_level = trend_rules$conf_level,
    n_years = n_years,
    first_year = if (n_years > 0) min(effects$year) else NA_integer_,
    last_year = if (n_years > 0) max(effects$year) else NA_integer_,
    trend_supported = supported,
    variable = variable
  )
  result$note <- annual_trend_note(result)
  cli::cli_alert_info("{result$note}")
  result
}

#' Detect Anomalies
#'
#' @description
#' Identifies anomalous values using standard deviation thresholds
#' relative to seasonal norms.
#'
#' @param data Data frame with time and value columns
#' @param variable Name of the variable (default: "wave_height")
#' @param time_col Name of the time column (default: "time")
#' @param threshold Number of standard deviations for anomaly detection (default: 3)
#'
#' @return List with:
#'   - anomalies: data frame of anomalous observations
#'   - seasonal_norms: monthly mean and sd used as baseline
#'   - summary: count of anomalies by month
#'
#' @examples
#' set.seed(1)
#' data <- data.frame(
#'   time = seq(as.POSIXct("2020-01-01"), by = "hour", length.out = 1000),
#'   wave_height = 2 + sin(seq(0, 20, length.out = 1000)) + rnorm(1000, 0, 0.3)
#' )
#' result <- detect_anomalies(data)
#' nrow(result$anomalies)
#' result$summary
#'
#' @export
detect_anomalies <- function(
    data,
    variable = "wave_height",
    time_col = "time",
    threshold = 3
) {

  cli::cli_progress_step("Detecting anomalies...")

  # Ensure time is POSIXct
  if (!inherits(data[[time_col]], "POSIXct")) {
    data[[time_col]] <- as.POSIXct(data[[time_col]])
  }

  # Extract month
  data$month <- as.integer(format(data[[time_col]], "%m"))

  # Calculate monthly norms
  monthly_norms <- stats::aggregate(
    data[[variable]],
    by = list(month = data$month),
    FUN = function(x) c(
      mean = mean(x, na.rm = TRUE),
      sd = stats::sd(x, na.rm = TRUE)
    )
  )
  monthly_norms <- data.frame(
    month = monthly_norms$month,
    norm_mean = monthly_norms$x[, 1],
    norm_sd = monthly_norms$x[, 2]
  )

  # Merge norms back to data
  data <- merge(data, monthly_norms, by = "month", all.x = TRUE)

  # Calculate z-score
  data$z_score <- (data[[variable]] - data$norm_mean) / data$norm_sd

  # Identify anomalies
  data$is_anomaly <- abs(data$z_score) > threshold

  anomalies <- data[data$is_anomaly & !is.na(data$is_anomaly), ]
  anomalies <- anomalies[order(-abs(anomalies$z_score)), ]

  # Summary by month
  anomaly_summary <- stats::aggregate(
    data$is_anomaly,
    by = list(month = data$month),
    FUN = function(x) sum(x, na.rm = TRUE)
  )
  names(anomaly_summary) <- c("month", "n_anomalies")
  anomaly_summary$month_name <- month.abb[anomaly_summary$month]

  cli::cli_alert_success("Detected {nrow(anomalies)} anomalies (>{threshold} SD from seasonal norm)")

  return(list(
    anomalies = anomalies,
    seasonal_norms = monthly_norms,
    summary = anomaly_summary,
    threshold = threshold,
    variable = variable
  ))
}

#' Detect Outliers using IQR Method
#'
#' @description
#' Identifies outliers using the interquartile range (IQR) method.
#' Values beyond Q1 - multiplier*IQR or Q3 + multiplier*IQR are flagged.
#'
#' @param data Data frame with the variable to check
#' @param variable Name of the variable (default: "wave_height")
#' @param multiplier IQR multiplier for outlier threshold (default: 1.5)
#'
#' @return The input data frame with an additional `is_outlier` logical column.
#'
#' @examples
#' data <- data.frame(x = c(1:20, 100))
#' detect_outliers_iqr(data, variable = "x")
#'
#' @export
detect_outliers_iqr <- function(data, variable = "wave_height", multiplier = 1.5) {
  values <- data[[variable]]
  q <- stats::quantile(values, probs = c(0.25, 0.75), na.rm = TRUE)
  iqr <- q[2] - q[1]
  lower <- q[1] - multiplier * iqr
  upper <- q[2] + multiplier * iqr
  data$is_outlier <- !is.na(values) & (values < lower | values > upper)
  data
}

#' Mann-Kendall Trend Test
#'
#' @description
#' Mann-Kendall test on whole years: Kendall's tau between the year and its
#' within-station, within-month effect (see [calculate_annual_trends()] for what
#' makes a year whole).
#'
#' The p-value of the test assumes independent values. Hourly readings are far
#' from that: each hour nearly repeats the last, and on them the test reports a
#' trend for ordinary weather. Years are close to independent, so the test uses
#' one value per year and its exact null distribution. With a handful of years
#' it can detect only a very regular change.
#'
#' @param data Data frame with hourly time and value columns, and `station_id`
#'   when there is more than one station
#' @param variable Name of the variable (default: "wave_height")
#' @param time_col Name of the time column (default: "time")
#'
#' @return List with `tau`, `p_value`, `n_years` and `trend_direction`:
#'   "increasing" or "decreasing" only when there are at least 10 whole years
#'   and p < 0.05, "insufficient data" (with `NA` tau and p) below 3 whole
#'   years, otherwise "not established", which does not mean that there is no
#'   trend.
#'
#' @examples
#' set.seed(1)
#' time <- seq(as.POSIXct("2018-01-01", tz = "UTC"),
#'             as.POSIXct("2021-12-31 23:00", tz = "UTC"), by = "hour")
#' data <- data.frame(time = time, wave_height = 2 + rnorm(length(time), 0, 0.3))
#' mann_kendall_test(data)
#'
#' @export
mann_kendall_test <- function(data, variable = "wave_height", time_col = "time") {
  effects <- year_effects(monthly_station_means(data, variable, time_col))
  n_years <- nrow(effects)
  if (n_years < 3) {
    return(list(tau = NA_real_, p_value = NA_real_, n_years = n_years,
                trend_direction = "insufficient data"))
  }
  # the exact distribution needs values without ties
  test <- stats::cor.test(effects$year, effects$effect, method = "kendall",
                          exact = anyDuplicated(effects$effect) == 0)
  tau <- unname(test$estimate)
  long_enough <- n_years >= trend_rules$min_years
  direction <- if (long_enough && !is.na(test$p.value) && test$p.value < 0.05) {
    if (tau > 0) "increasing" else "decreasing"
  } else {
    "not established"
  }
  list(tau = tau, p_value = test$p.value, n_years = n_years, trend_direction = direction)
}

#' Compute ACF Summary
#'
#' @description
#' Computes autocorrelation function values and returns them as a tibble.
#' Useful for examining temporal dependence structure in buoy data.
#'
#' @param data Data frame with the variable to analyze
#' @param variable Name of the variable (default: "wave_height")
#' @param max_lag Maximum number of lags (default: 48)
#'
#' @return A tibble with columns `lag` and `acf`.
#'
#' @examples
#' set.seed(1)
#' data <- data.frame(
#'   time = seq(as.POSIXct("2020-01-01"), by = "hour", length.out = 1000),
#'   wave_height = 2 + sin(seq(0, 20, length.out = 1000)) + rnorm(1000, 0, 0.3)
#' )
#' acf_result <- compute_acf_summary(data)
#' head(acf_result)
#'
#' @export
compute_acf_summary <- function(data, variable = "wave_height", max_lag = 48) {
  values <- data[[variable]]
  values <- values[!is.na(values)]

  if (length(values) < max_lag + 1) {
    cli::cli_abort("Need at least {max_lag + 1} non-NA observations for ACF.")
  }

  acf_result <- stats::acf(values, lag.max = max_lag, plot = FALSE)

  tibble::tibble(
    lag = as.integer(acf_result$lag[-1]),
    acf = as.numeric(acf_result$acf[-1])
  )
}

#' Create Trend Summary Report
#'
#' @description
#' Generates a formatted summary of trend analysis results.
#'
#' @param seasonal_means Result from calculate_seasonal_means
#' @param annual_trends Result from calculate_annual_trends
#' @param anomalies Result from detect_anomalies (optional)
#'
#' @return Character string with formatted report
#'
#' @examples
#' \dontrun{
#' data <- data.frame(
#'   time = seq(as.POSIXct("2015-01-01"), by = "hour", length.out = 5000),
#'   wave_height = 2 + sin(seq(0, 40, length.out = 5000)) + rnorm(5000, 0, 0.3)
#' )
#' seasonal <- calculate_seasonal_means(data)
#' annual <- calculate_annual_trends(data)
#' trend_summary_report(seasonal, annual)
#' }
#'
#' @export
trend_summary_report <- function(
    seasonal_means,
    annual_trends,
    anomalies = NULL
) {

  report <- paste0(
    "=== Trend Analysis Report: ", seasonal_means$variable, " ===\n\n",
    "SEASONAL PATTERNS\n",
    "-----------------\n"
  )

  for (i in 1:nrow(seasonal_means$seasonal)) {
    s <- seasonal_means$seasonal[i, ]
    report <- paste0(report, sprintf(
      "%s: mean=%.2f (sd=%.2f), max=%.2f, n=%d\n",
      s$season, s$mean, s$sd, s$max, s$n
    ))
  }

  report <- paste0(report, "\nANNUAL TREND\n", "------------\n")

  report <- paste0(report, annual_trends$note, "\n")

  if (!is.null(anomalies)) {
    report <- paste0(
      report, "\nANOMALIES\n", "---------\n",
      sprintf("Total anomalies detected: %d (threshold: %d SD)\n",
              nrow(anomalies$anomalies), anomalies$threshold)
    )
  }

  return(report)
}
