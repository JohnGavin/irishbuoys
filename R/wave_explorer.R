#' The Page "Explore the Waves"
#'
#' @description
#' The numbers behind `vignettes/explore_waves.qmd`: a calculator for the
#' highest single wave of a steady sea, the last year of readings at each buoy,
#' and a comparison of the two. The calculator runs in the reader's browser
#' (`inst/explorer/model.js`) with the distribution and the parameters of
#' [p_hmax_exceedance()], which are passed on and not typed again; the tests run
#' the page's JavaScript against that function.
#'
#' @name wave_explorer
#' @keywords internal
NULL

# Settings of the page. Choices, not results.
.wave_explorer_settings <- list(
  history_days = 365, # length of the series on the page
  default_months = 3, # what the range slider shows at first
  # Time in the same sea (s), after the length of one buoy record.
  durations_s = c(30, 45, 60, 90, 120, 150, 180) * 60,
  # Longer records (s) for which the comparison with the buoys is repeated.
  check_lengths_s = c(30, 60) * 60,
  default_duration_s = 3600,
  default_hs = 5,
  default_height = 8,
  step = 0.5
)

# Parameters of the wave-height distribution, from the one function that has them.
.forristall <- function() {
  a <- formals(p_hmax_exceedance)
  list(alpha = a$alpha, beta = a$beta)
}

#' The Most Likely Highest Wave of a Steady Sea
#'
#' @description
#' The height at which the distribution of the highest wave,
#' [p_hmax_exceedance()], has its peak. Higher and lower values are both less
#' likely. A little more than half of the time the highest wave is higher.
#'
#' @details
#' With `x = (h / (alpha * hs))^beta` and `N` waves, the peak of the density is
#' where `(N - 1) * x / (exp(x) - 1) - x + (beta - 1) / beta` is 0. The left
#' side only falls as `x` grows, so there is one solution, found by halving.
#'
#' @param hs Significant wave height (m).
#' @param tz Mean wave period (s).
#' @param duration_s Time spent in that sea, in seconds.
#' @param alpha,beta Parameters of the distribution; by default those of
#'   [p_hmax_exceedance()].
#' @return Numeric vector of heights (m). `NA` where an input is missing, `hs`
#'   or `tz` is not above 0, or fewer than two waves pass.
#' @export
#' @family storm-alert
#' @examples
#' most_likely_hmax(hs = 5, tz = 7, duration_s = c(1050, 3600, 10800))
most_likely_hmax <- function(hs, tz, duration_s = 3600,
                             alpha = formals(p_hmax_exceedance)$alpha,
                             beta = formals(p_hmax_exceedance)$beta) {
  if (length(hs) == 0L || length(tz) == 0L || length(duration_s) == 0L) {
    return(numeric(0))
  }
  n <- max(length(hs), length(tz), length(duration_s))
  hs <- rep_len(as.numeric(hs), n)
  waves <- rep_len(as.numeric(duration_s), n) / rep_len(as.numeric(tz), n)
  ok <- !is.na(hs) & !is.na(waves) & hs > 0 & waves > 1 & is.finite(waves)
  low <- rep(0, n)
  high <- rep(50, n) # enough for exp(50) waves
  for (i in seq_len(60)) {
    x <- (low + high) / 2
    before_peak <- (waves - 1) * x / expm1(x) - x + (beta - 1) / beta > 0
    before_peak[!ok] <- FALSE
    low <- ifelse(before_peak, x, low)
    high <- ifelse(before_peak, high, x)
  }
  ifelse(ok, alpha * hs * low^(1 / beta), NA_real_)
}

#' How Often the Highest Wave Is Where the Model Expects It
#'
#' @description
#' For every reading the model ([p_hmax_exceedance()], with the reading's own
#' significant wave height, mean period and the length of one buoy record,
#' `duration_s`) gives a middle range that should hold the highest
#' wave in `coverage` of the cases, with equal shares below and above. This
#' counts how often the measured highest wave was below, within and above it, by
#' type of wave record (see `?wave_record_type`).
#'
#' Readings with `Hs` below the limit of [rogue_wave_rule()], suspected sensor
#' faults and readings of an unclear type are not used.
#'
#' @param data Data frame with `station_id`, `time`, `wave_height`, `hmax` and
#'   `wave_period`; suspect readings masked ([mask_wave_faults()]) or marked in
#'   `wave_fault`.
#' @param periods Table from [read_wave_record_periods()].
#' @param coverage Share that the middle range should hold.
#' @param min_readings With fewer readings the shares are `NA`.
#' @param duration_s Length of one buoy record in seconds. The default is an
#'   assumption for the highest wave, see [ib_record_duration_s()]; a longer
#'   record makes the model expect higher waves.
#' @return Data frame, one row per station and type, then one per type for all
#'   stations (`station_id` `"All"`): `station_id`, `record_type`, `n`,
#'   `below_pct`, `within_pct`, `above_pct`.
#' @export
#' @family wave-record-type
#' @examples
#' d <- data.frame(
#'   station_id = "M3", time = as.POSIXct("2024-01-01", tz = "UTC") + 3600 * 0:2,
#'   wave_height = 4, wave_period = 7, hmax = c(5, 6.8, 9)
#' )
#' compare_hmax_with_model(d, min_readings = 1)
compare_hmax_with_model <- function(data, periods = read_wave_record_periods(),
                                    coverage = 0.8, min_readings = 100L,
                                    duration_s = ib_record_duration_s()) {
  .check_record_columns(data, c("station_id", "time", "wave_height", "hmax", "wave_period"))
  use <- !is.na(data$wave_period) & data$wave_period > 0
  data <- .rated_readings(data[use, , drop = FALSE], periods)
  data <- data[data$wave_record_type != "unclear", , drop = FALSE]
  p <- p_hmax_exceedance(data$hmax, data$wave_height, data$wave_period, duration_s)
  tail <- (1 - coverage) / 2
  rated <- data.frame(
    station_id = as.character(data$station_id),
    record_type = factor(data$wave_record_type, .wave_record_types),
    below = p > 1 - tail, above = p < tail
  )
  count <- function(d, by) {
    dplyr::summarise(
      d, n = dplyr::n(), below_pct = 100 * mean(.data$below),
      above_pct = 100 * mean(.data$above), .by = dplyr::all_of(by)
    ) |>
      dplyr::arrange(dplyr::pick(dplyr::all_of(by)))
  }
  all <- dplyr::mutate(count(rated, "record_type"), station_id = "All")
  out <- dplyr::bind_rows(count(rated, c("station_id", "record_type")), all) |>
    dplyr::mutate(
      record_type = as.character(.data$record_type),
      within_pct = 100 - .data$below_pct - .data$above_pct,
      dplyr::across(
        c("below_pct", "within_pct", "above_pct"),
        \(x) ifelse(.data$n < min_readings, NA_real_, x)
      )
    ) |>
    dplyr::select("station_id", "record_type", "n", "below_pct", "within_pct", "above_pct")
  as.data.frame(out)
}

# ---- the data of the page ----------------------------------------------------

#' Everything the Page Shows, as One List
#'
#' @param data The `analysis_data` target: hourly readings with a usable quality
#'   flag, suspect wave readings masked.
#' @param periods Table from [read_wave_record_periods()].
#' @param stations Table from [get_station_reference()].
#' @param ratios Output of `record_type_ratios()`.
#' @param settings List of settings.
#' @return Named list, written into the page as JSON.
#' @noRd
wave_explorer_data <- function(data, periods, stations,
                               ratios = record_type_ratios(data, periods),
                               settings = .wave_explorer_settings) {
  data <- .one_per_hour(data)
  if (nrow(data) == 0L) {
    cli::cli_abort(c("x" = "No readings to show on the page."))
  }
  hs_max <- ceiling(max(data$wave_height, na.rm = TRUE))
  recorded <- .recorded_periods(data, seq(settings$step, hs_max, settings$step), settings$step)
  list(
    settings = c(
      settings[c("history_days", "default_months")],
      list(coverage = formals(compare_hmax_with_model)$coverage)
    ),
    data_to = as.numeric(max(data$time)),
    model = c(.forristall(), list(
      rogue_ratio = rogue_wave_rule()$ratio, rogue_min_hs = rogue_wave_rule()$min_hs,
      record_s = ib_record_duration_s()
    )),
    durations_s = c(ib_record_duration_s(), settings$durations_s),
    default_duration = match(settings$default_duration_s, c(ib_record_duration_s(), settings$durations_s)) - 1L,
    sliders = .explorer_sliders(data, hs_max, recorded, settings),
    recorded_periods = recorded,
    ratios = list(older = .type_ratio(ratios, "older"), newer = .type_ratio(ratios, "newer")),
    stations = .explorer_stations(data, stations, settings$history_days),
    series = .explorer_series(data, stations$station_id, settings$history_days),
    check = compare_hmax_with_model(data, periods),
    check_lengths = .check_lengths(data, periods, c(ib_record_duration_s(), settings$check_lengths_s))
  )
}

.hour_start <- function(time) floor(as.numeric(time) / 3600) * 3600

.any_reading <- function(data) {
  !is.na(data$wave_height) | !is.na(data$hmax) | !is.na(data$wind_speed) | !is.na(data$gust)
}

# The series has one slot per hour, for a reading at any minute of it. Of several
# rows in an hour the first one with a value is kept, and the loss is said: one
# odd time stamp must not stop the whole pipeline. Rows with the same time are
# all kept, and are an error in .explorer_series().
.one_per_hour <- function(data) {
  slot <- paste(data$station_id, .hour_start(data$time))
  by_choice <- order(!.any_reading(data), data$time)
  first <- by_choice[!duplicated(slot[by_choice])]
  keep <- (data$time == data$time[first][match(slot, slot[first])]) %in% TRUE
  if (!all(keep)) {
    cli::cli_warn(c(
      "!" = "{sum(!keep)} reading{?s} {?has/have} no time or another reading in the same hour, and {?is/are} left out of the page \"Explore the Waves\".",
      "i" = "Station{?s}: {unique(data$station_id[!keep])}."
    ))
  }
  data[keep, , drop = FALSE]
}

# The comparison for all buoys together, one row per record length and type.
.check_lengths <- function(data, periods, lengths_s) {
  one <- function(s) {
    out <- compare_hmax_with_model(data, periods, duration_s = s)
    out <- out[out$station_id == "All", ]
    data.frame(record_s = s, record_type = c("older", "newer")) |>
      dplyr::left_join(out[setdiff(names(out), "station_id")], by = "record_type")
  }
  dplyr::bind_rows(lapply(lengths_s, one))
}

.type_ratio <- function(ratios, type) {
  if (type %in% names(ratios)) round(ratios[[type]], 2) else NA_real_
}

# Limits of the sliders: what the buoys have recorded, rounded outwards, so that
# every recorded sea can be set. `recorded` comes from .recorded_periods().
.explorer_sliders <- function(data, hs_max, recorded, settings) {
  step <- settings$step
  sea <- !is.na(data$wave_height) & data$wave_height >= step & !is.na(data$wave_period)
  near <- sea & abs(data$wave_height - settings$default_hs) <= step
  usual <- stats::median(data$wave_period[if (any(near)) near else sea])
  tz_min <- floor(min(recorded$min, na.rm = TRUE))
  tz_max <- ceiling(max(recorded$max, na.rm = TRUE))
  slider <- function(min, max, value) list(min = min, max = max, step = step, value = value)
  list(
    hs = slider(step, hs_max, min(settings$default_hs, hs_max)),
    tz = slider(tz_min, tz_max, min(max(round(usual / step) * step, tz_min), tz_max)),
    height = slider(1, ceiling(2.5 * hs_max), min(settings$default_height, 2 * hs_max))
  )
}

# Shortest and longest mean period recorded with each wave height of the slider.
# The lowest setting also stands for every lower sea.
.recorded_periods <- function(data, hs_values, step) {
  ok <- !is.na(data$wave_height) & !is.na(data$wave_period) & data$wave_period > 0
  hs <- data$wave_height[ok]
  tz <- data$wave_period[ok]
  rows <- lapply(hs_values, function(h) {
    near <- tz[hs <= h + step / 2 & (hs >= h - step / 2 | h == min(hs_values))]
    none <- length(near) == 0L
    data.frame(
      hs = h, min = if (none) NA_real_ else min(near), max = if (none) NA_real_ else max(near),
      n = length(near)
    )
  })
  do.call(rbind, rows)
}

.window_start <- function(data, days) max(data$time) - days * 86400

# One row per buoy of the reference table, with or without readings.
.explorer_stations <- function(data, stations, days) {
  any_value <- .any_reading(data)
  shown <- data$time >= .window_start(data, days)
  raw_hmax <- .raw_reading(data, "hmax")
  raw_hs <- .raw_reading(data, "wave_height")
  count <- function(x) vapply(stations$station_id, function(s) sum(x & data$station_id == s), integer(1))
  last <- vapply(stations$station_id, function(s) {
    t <- as.numeric(data$time[any_value & data$station_id == s])
    if (length(t) == 0L) NA_real_ else max(t)
  }, numeric(1))
  data.frame(
    id = stations$station_id, area = stations$location, lat = stations$lat, lon = stations$lon,
    last = unname(last),
    hmax_left_out = unname(count(shown & !is.na(raw_hmax) & is.na(data$hmax) & data$wave_fault)),
    hs_left_out = unname(count(shown & !is.na(raw_hs) & is.na(data$wave_height)))
  )
}

# Hourly values on one common grid; an hour without a reading is NA. `late` holds
# the seconds after the full hour of the readings that have any, named by the
# position in the grid counted from 0, so that the page can give their true time.
.explorer_series <- function(data, ids, days) {
  end <- .hour_start(max(data$time))
  data <- data[data$time >= .window_start(data, days), , drop = FALSE]
  hour <- .hour_start(data$time)
  start <- min(hour)
  n <- as.integer((end - start) / 3600) + 1L
  slot <- (hour - start) / 3600 + 1
  late <- as.numeric(data$time) - hour
  one_station <- function(id) {
    mine <- which(data$station_id == id)
    if (anyDuplicated(slot[mine])) {
      cli::cli_abort(c("x" = "Station {id} has more than one reading in an hour."))
    }
    on_grid <- function(column, digits) {
      out <- rep(NA_real_, n)
      out[slot[mine]] <- round(data[[column]][mine], digits)
      out
    }
    off <- mine[late[mine] > 0]
    list(
      hs = on_grid("wave_height", 2), hmax = on_grid("hmax", 2),
      wind = on_grid("wind_speed", 1), gust = on_grid("gust", 1),
      late = stats::setNames(as.list(late[off]), slot[off] - 1)
    )
  }
  list(start = start, n = n, stations = stats::setNames(lapply(ids, one_station), ids))
}
