#' Peaks and Story of a Storm, From Readings That Agree With Each Other
#'
#' @description
#' Helpers for `vignettes/storm_oct2020.qmd`, so that no peak, time, pressure or
#' wave height in its text is typed. Peaks come only from readings in which the
#' maximum individual wave height (Hmax) and the significant wave height (Hs,
#' the mean of the highest third of the waves) agree: both above 0 and Hmax
#' between Hs and 3 times Hs. A buoy that reports an Hmax of 0 for most hours, or
#' one large Hmax between hours of ordinary Hs, has too few such readings and
#' gets no peak.
#'
#' @name storm_summary
#' @keywords internal
NULL

# Largest Hmax/Hs ratio of a reading that is still counted as one reading of the
# same sea. A package convention, chosen well above the rogue-wave ratio of 2
# (rogue waves must stay in) and well below the one fault seen in the October
# 2020 data (a ratio of 14); not a published limit.
storm_max_hmax_hs_ratio <- 3

# Smallest share of a station's hours that must have a valid reading for a peak
# to be reported. A package convention.
storm_min_valid_share <- 0.5

#' Which Readings Have Hmax and Hs That Agree
#' @param hmax,hs Numeric vectors (m).
#' @param max_ratio Largest Hmax/Hs ratio accepted.
#' @return Logical vector, `FALSE` for any missing value.
#' @noRd
storm_valid_reading <- function(hmax, hs, max_ratio = storm_max_hmax_hs_ratio) {
  ok <- !is.na(hmax) & !is.na(hs) & hs > 0 & hmax >= hs & hmax <= max_ratio * hs
  ok %in% TRUE
}

#' Peak Conditions per Station
#'
#' @param storm Data frame with `station_id`, `time`, `wave_height`, `hmax`,
#'   `gust`.
#' @param min_share Smallest share of a station's readings that must be valid.
#' @return Data frame `station_id`, `peak_hmax`, `peak_time`, `peak_gust`,
#'   `mean_wave`, `n_valid`, `n_readings`, `valid_share`, `peak_status`
#'   (`"ok"` or `"too few readings"`). Stations with a peak come first, the
#'   largest first. `peak_hmax` and `peak_time` are `NA` for a station without
#'   enough valid readings.
#' @noRd
storm_peak_summary <- function(storm, min_share = storm_min_valid_share) {
  storm <- storm[order(storm$station_id, storm$time), , drop = FALSE]
  rows <- lapply(split(storm, storm$station_id), function(x) {
    valid <- storm_valid_reading(x$hmax, x$wave_height)
    n_valid <- sum(valid)
    share <- n_valid / nrow(x)
    ok <- n_valid > 0 && share >= min_share
    idx <- which(valid)[which.max(x$hmax[valid])]
    gust <- x$gust[!is.na(x$gust)]
    hs <- x$wave_height[!is.na(x$wave_height) & x$wave_height > 0]
    data.frame(
      station_id = x$station_id[1],
      peak_hmax = if (ok) round(x$hmax[idx], 1) else NA_real_,
      peak_time = if (ok) x$time[idx] else x$time[NA_integer_][1],
      peak_gust = if (length(gust) > 0) round(max(gust), 1) else NA_real_,
      mean_wave = if (length(hs) > 0) round(mean(hs), 1) else NA_real_,
      n_valid = as.integer(n_valid),
      n_readings = as.integer(nrow(x)),
      valid_share = share,
      peak_status = if (ok) "ok" else "too few readings",
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, unname(rows))
  out[order(is.na(out$peak_hmax), -ifelse(is.na(out$peak_hmax), 0, out$peak_hmax)), , drop = FALSE]
}

#' Fall in Pressure at One Station
#'
#' From the highest reading before the lowest one, to the lowest.
#'
#' @param storm Data frame with `station_id`, `time`, `atmospheric_pressure`.
#' @param station Station id.
#' @return List `from_hpa`, `from_time`, `to_hpa`, `to_time`, `hours`; all `NA`
#'   when the station has no pressure reading.
#' @noRd
storm_pressure_fall <- function(storm, station = "M6") {
  x <- storm[storm$station_id == station & !is.na(storm$atmospheric_pressure), , drop = FALSE]
  x <- x[order(x$time), , drop = FALSE]
  if (nrow(x) == 0) {
    return(list(from_hpa = NA_real_, from_time = storm$time[NA_integer_][1],
                to_hpa = NA_real_, to_time = storm$time[NA_integer_][1], hours = NA_real_))
  }
  i_min <- which.min(x$atmospheric_pressure)
  i_max <- which.max(x$atmospheric_pressure[seq_len(i_min)])
  list(
    from_hpa = x$atmospheric_pressure[i_max], from_time = x$time[i_max],
    to_hpa = x$atmospheric_pressure[i_min], to_time = x$time[i_min],
    hours = as.numeric(difftime(x$time[i_min], x$time[i_max], units = "hours"))
  )
}

# "3.0 to 4.0 m", or "3.0 m" when all the same
storm_range_text <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) return("no readings")
  r <- range(x)
  if (r[1] == r[2]) sprintf("%.1f m", r[1]) else sprintf("%.1f to %.1f m", r[1], r[2])
}

#' Numbers and Phrases for the Story of One Storm at One Station
#'
#' @param storm Data frame with `station_id`, `time`, `wave_height`, `hmax`,
#'   `atmospheric_pressure`.
#' @param station Station the story follows.
#' @return List of ready-to-print strings and numbers: `first_day`,
#'   `hs_first_day` (Hs range on the first day at `station`),
#'   `station_hs_first_day` (the same, as "M6 3.0 to 4.0 m"),
#'   `all_hs_first_day` (every station), `hs_max`, `hs_max_time`,
#'   `pressure_text`, `pressure_hours`, `pressure_rate` (hPa per hour),
#'   `last_reading`.
#' @noRd
storm_story <- function(storm, station = "M6") {
  storm <- storm[order(storm$time), , drop = FALSE]
  x <- storm[storm$station_id == station, , drop = FALSE]
  day_of <- function(t) format(t, "%F", tz = "UTC")
  day_name <- function(d) format(as.Date(d), "%B %d")
  first <- day_of(min(storm$time))
  hs_ok <- !is.na(x$wave_height) & x$wave_height > 0
  hs_day1 <- x$wave_height[hs_ok & day_of(x$time) == first]
  all_day1 <- vapply(sort(unique(storm$station_id)), function(id) {
    y <- storm[storm$station_id == id & day_of(storm$time) == first, , drop = FALSE]
    paste(id, storm_range_text(y$wave_height[!is.na(y$wave_height) & y$wave_height > 0]))
  }, character(1))
  i_hs <- which(hs_ok)[which.max(x$wave_height[hs_ok])]
  fall <- storm_pressure_fall(storm, station)
  last_row <- x[nrow(x), , drop = FALSE]
  list(
    first_day = sub(" 0", " ", day_name(first), fixed = TRUE),
    hs_first_day = storm_range_text(hs_day1),
    station_hs_first_day = paste(station, storm_range_text(hs_day1)),
    all_hs_first_day = paste(all_day1, collapse = ", "),
    hs_max = if (length(i_hs) == 1) x$wave_height[i_hs] else NA_real_,
    hs_max_time = if (length(i_hs) == 1) format(x$time[i_hs], "%B %d at %H:%M UTC", tz = "UTC") else NA_character_,
    pressure_text = if (is.na(fall$from_hpa)) "no pressure readings" else
      sprintf("%.1f hPa to %.1f hPa", fall$from_hpa, fall$to_hpa),
    pressure_hours = fall$hours,
    pressure_rate = if (is.na(fall$hours) || fall$hours == 0) NA_real_ else
      (fall$from_hpa - fall$to_hpa) / fall$hours,
    last_reading = if (nrow(x) == 0) "no readings" else sprintf(
      "Hs %s and pressure %s at %s",
      if (is.na(last_row$wave_height)) "missing" else sprintf("%.1f m", last_row$wave_height),
      if (is.na(last_row$atmospheric_pressure)) "missing" else sprintf("%.1f hPa", last_row$atmospheric_pressure),
      format(last_row$time, "%B %d %H:%M UTC", tz = "UTC")
    )
  )
}
