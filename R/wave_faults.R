#' Sensor-Fault Episodes in the Wave Record
#'
#' @description
#' A wave buoy that loses its heave signal does not always report missing
#' values. The October 2026 fault at M2 shows the other ways it fails: `Hmax`
#' of 12 to 22 m beside an `Hs` that does not move (ratio 8), `Hmax` of 0 for
#' days, and an `Hs` and mean period repeated to the last decimal for 141
#' hourly rows. A bound on the single-row ratio alone misses part of the
#' episode (one row of it has a ratio of 2.77), so the faults are flagged as
#' whole episodes.
#'
#' One function, [flag_wave_faults()], and one set of constants,
#' `.wave_fault_rules`, decide which rows are suspect. Everything that reports
#' a rogue-wave count, a highest-`Hmax` record, a return level of `Hmax` or a
#' list of anomalies uses them. Suspect rows are never deleted from the data:
#' they are marked, left out of the `Hmax`-based figures, and counted wherever
#' such a figure appears.
#'
#' @details
#' A row shows a **symptom** of a fault when, at one station, it has any of:
#' \describe{
#'   \item{`ratio`}{`Hmax / Hs` above `max_hmax_hs_ratio`. Waves in one sea
#'     state do not reach 3 times `Hs` (rogue waves, ratio above 2, stay in).}
#'   \item{`hmax_zero`}{`Hmax` of 0 with `Hs` above 0.}
#'   \item{`hmax_below_hs`}{`Hmax` above 0 but below `Hs`. The highest single
#'     wave cannot be lower than the mean of the highest third.}
#'   \item{`hs_stuck`}{`Hs` and mean wave period both identical to the last
#'     recorded decimal for `stuck_min_rows` or more consecutive rows (no gap
#'     longer than `merge_gap_hours`). `Hs` alone is not enough: it is
#'     quantised in steps of about 0.12 m, so calm seas repeat it. Needs the
#'     `wave_period` column; without it this test is skipped.}
#' }
#' Symptom rows of one station that are at most `merge_gap_hours` apart form
#' one **episode**. Every row of the station from `pad_hours` before the first
#' to `pad_hours` after the last symptom row of the episode is flagged, so
#' the in-between rows (such as the 14:00 row on 2026-10-23, ratio 2.77) go
#' with it.
#'
#' The ratio bound of 3, the 6-row stuck run and the 3-hour merge gap are
#' package conventions chosen against the October 2026 fault and the
#' 2019-2026 record (see `tests/testthat/test-wave-faults.R`), not published
#' limits.
#'
#' @name wave_faults
#' @keywords internal
NULL

# The one set of constants. Hours are hours of the row timestamps.
.wave_fault_rules <- list(
  # Largest Hmax/Hs of one sea state. Above it the row shows a fault symptom.
  # The storm summary uses the same value.
  max_hmax_hs_ratio = 3,
  # Consecutive rows with identical Hs and mean period that count as stuck.
  stuck_min_rows = 6L,
  # Symptom rows at most this many hours apart belong to one episode.
  merge_gap_hours = 3,
  # An episode also covers this many hours before and after its symptom rows.
  pad_hours = 1,
  # Hours of context needed before a window so that an episode or a stuck run
  # that began earlier is still seen (a stuck run is at least stuck_min_rows
  # hours long and an episode reaches merge_gap_hours + pad_hours further).
  context_hours = 48
)

#' Flag Sensor-Fault Episodes in Wave Records
#'
#' @description
#' Marks the rows of a wave record that belong to a sensor-fault episode
#' (see the Details of `?wave_faults`). Rows are never removed.
#'
#' @param data Data frame with `time` (POSIXct), `station_id`, `wave_height`
#'   (Hs, m) and `hmax` (m). `wave_period` (s) is used when present, for the
#'   stuck-value test. Rows may be in any order.
#'
#' @return `data` with two columns added, in the original row order:
#'   `wave_fault` (logical, `TRUE` for a row in an episode) and
#'   `wave_fault_reason` (the first test a row fails, one of `"ratio"`,
#'   `"hmax_zero"`, `"hmax_below_hs"`, `"hs_stuck"`, or `"episode"` for a row
#'   that is only between or next to symptom rows; `NA` when not flagged).
#' @export
#' @family rogue-waves
#' @examples
#' t0 <- as.POSIXct("2026-10-23 10:00", tz = "UTC")
#' d <- data.frame(
#'   time = t0 + 3600 * 0:4, station_id = "M2",
#'   wave_height = c(3.3, 3.6, 3.0, 3.0, 2.7),
#'   hmax = c(0, 13.4, 5.0, 8.4, 21.7)
#' )
#' flag_wave_faults(d)
flag_wave_faults <- function(data) {
  required <- c("time", "station_id", "wave_height", "hmax")
  if (!is.data.frame(data) || !all(required %in% names(data))) {
    missing_cols <- setdiff(required, names(data))
    cli::cli_abort(c(
      "x" = "{.arg data} must be a data frame with columns {.field {required}}.",
      "i" = "Missing: {.field {missing_cols}}."
    ))
  }
  if (!inherits(data$time, "POSIXt")) {
    cli::cli_abort(c(
      "x" = "{.field time} must be date-times, not {.cls {class(data$time)}}.",
      "i" = "Convert with {.fn as.POSIXct} first."
    ))
  }
  rules <- .wave_fault_rules
  n <- nrow(data)
  data$wave_fault <- rep(FALSE, n)
  data$wave_fault_reason <- rep(NA_character_, n)
  if (n == 0L) {
    return(data)
  }

  hs <- data$wave_height
  hm <- data$hmax
  has_hs <- !is.na(hs) & hs > 0
  has_hm <- !is.na(hm)
  symptom <- cbind(
    ratio = has_hs & has_hm & hm > rules$max_hmax_hs_ratio * hs,
    hmax_zero = has_hs & has_hm & hm == 0,
    hmax_below_hs = has_hs & has_hm & hm > 0 & hm < hs,
    hs_stuck = .wave_stuck_rows(data, rules)
  )
  symptom[is.na(symptom)] <- FALSE
  any_symptom <- rowSums(symptom) > 0
  first_reason <- colnames(symptom)[max.col(symptom, ties.method = "first")]

  t_num <- as.numeric(data$time)
  station <- as.character(data$station_id)
  station[is.na(station)] <- ""
  for (s in unique(station)) {
    idx <- which(station == s)
    sy <- idx[any_symptom[idx] & !is.na(t_num[idx])]
    if (length(sy) == 0L) next
    sy_t <- sort(t_num[sy])
    cluster <- cumsum(c(TRUE, diff(sy_t) > rules$merge_gap_hours * 3600))
    starts <- as.numeric(tapply(sy_t, cluster, min)) - rules$pad_hours * 3600
    ends <- as.numeric(tapply(sy_t, cluster, max)) + rules$pad_hours * 3600
    # Windows do not overlap: two episodes are more than merge_gap_hours apart
    # and each is padded by pad_hours, which is smaller than half of that.
    pos <- findInterval(t_num[idx], starts)
    in_window <- pos > 0L & !is.na(t_num[idx]) &
      t_num[idx] <= ends[pmax(pos, 1L)]
    data$wave_fault[idx[in_window]] <- TRUE
  }
  data$wave_fault <- data$wave_fault | any_symptom
  data$wave_fault_reason[data$wave_fault] <- "episode"
  data$wave_fault_reason[any_symptom] <- first_reason[any_symptom]
  data
}

# Rows in a run of `stuck_min_rows` or more identical (Hs, mean period) at one
# station. A gap longer than `merge_gap_hours` ends a run.
.wave_stuck_rows <- function(data, rules) {
  n <- nrow(data)
  stuck <- rep(FALSE, n)
  if (!"wave_period" %in% names(data)) {
    return(stuck)
  }
  ok <- !is.na(data$wave_height) & data$wave_height > 0 &
    !is.na(data$wave_period) & !is.na(data$time)
  station <- as.character(data$station_id)
  station[is.na(station)] <- ""
  for (s in unique(station[ok])) {
    idx <- which(ok & station == s)
    idx <- idx[order(data$time[idx])]
    if (length(idx) < rules$stuck_min_rows) next
    hs <- data$wave_height[idx]
    tp <- data$wave_period[idx]
    t <- as.numeric(data$time[idx])
    new_run <- c(
      TRUE,
      hs[-1] != hs[-length(hs)] | tp[-1] != tp[-length(tp)] |
        diff(t) > rules$merge_gap_hours * 3600
    )
    run_id <- cumsum(new_run)
    run_len <- tabulate(run_id)[run_id]
    stuck[idx] <- run_len >= rules$stuck_min_rows
  }
  stuck
}

#' Leave Suspect Hmax Out of Hmax-Based Figures
#'
#' @description
#' Flags sensor-fault episodes with [flag_wave_faults()] and sets `hmax` to
#' `NA` in the flagged rows, so every rogue-wave count, highest-`Hmax` record,
#' return level and anomaly list built from the result leaves them out. `Hs`
#' and every other column are untouched, and no row is removed. The original
#' value is kept in `hmax_raw` so that nothing is lost.
#'
#' @inheritParams flag_wave_faults
#' @return `data` with `wave_fault`, `wave_fault_reason` and `hmax_raw`
#'   added and `hmax` set to `NA` where `wave_fault` is `TRUE`.
#' @export
#' @family rogue-waves
#' @examples
#' d <- data.frame(
#'   time = as.POSIXct("2026-10-23 15:00", tz = "UTC") + 3600 * 0:1,
#'   station_id = "M2", wave_height = c(2.7, 2.2), hmax = c(21.7, 3.9)
#' )
#' mask_faulty_hmax(d)
mask_faulty_hmax <- function(data) {
  out <- flag_wave_faults(data)
  out$hmax_raw <- out$hmax
  out$hmax[out$wave_fault] <- NA_real_
  out
}

#' Count Flagged Rows per Station
#'
#' @param flagged Output of [flag_wave_faults()] or [mask_faulty_hmax()].
#' @return Data frame with `station_id`, `n_rows`, `n_fault` (rows in an
#'   episode), `n_episode_only` (rows flagged only for lying between or next to
#'   symptom rows) and `share_fault`.
#' @export
#' @family rogue-waves
#' @examples
#' d <- data.frame(
#'   time = as.POSIXct("2026-10-23 15:00", tz = "UTC") + 3600 * 0:1,
#'   station_id = "M2", wave_height = c(2.7, 2.2), hmax = c(21.7, 3.9)
#' )
#' summarise_wave_faults(flag_wave_faults(d))
summarise_wave_faults <- function(flagged) {
  if (!is.data.frame(flagged) ||
      !all(c("station_id", "wave_fault", "wave_fault_reason") %in% names(flagged))) {
    cli::cli_abort(c(
      "x" = "{.arg flagged} must come from {.fn flag_wave_faults}.",
      "i" = "It needs the columns {.field station_id}, {.field wave_fault} and {.field wave_fault_reason}."
    ))
  }
  stations <- sort(unique(as.character(flagged$station_id)))
  rows <- lapply(stations, function(s) {
    x <- flagged[as.character(flagged$station_id) == s, , drop = FALSE]
    n_fault <- sum(x$wave_fault)
    data.frame(
      station_id = s,
      n_rows = nrow(x),
      n_fault = as.integer(n_fault),
      n_episode_only = as.integer(sum(x$wave_fault_reason %in% "episode")),
      share_fault = if (nrow(x) > 0L) n_fault / nrow(x) else NA_real_,
      stringsAsFactors = FALSE
    )
  })
  if (length(rows) == 0L) {
    return(data.frame(
      station_id = character(), n_rows = integer(), n_fault = integer(),
      n_episode_only = integer(), share_fault = numeric(),
      stringsAsFactors = FALSE
    ))
  }
  do.call(rbind, rows)
}

#' Text That States How Many Suspect Readings Were Left Out
#'
#' @param n Number of readings left out.
#' @param what What they were left out of, for example `"the rogue-wave list"`.
#' @return A single string; `""` when `n` is 0.
#' @noRd
wave_fault_note <- function(n, what) {
  n <- as.integer(n)
  if (length(n) != 1L || is.na(n) || n == 0L) {
    return("")
  }
  paste0(
    n, if (n == 1L) " reading" else " readings", " in suspected sensor-fault ",
    "episodes ", if (n == 1L) "was" else "were", " left out of ", what,
    " (", wave_fault_rule_text(), ")."
  )
}

#' One-sentence description of the fault rules, built from the constants
#' @noRd
wave_fault_rule_text <- function() {
  r <- .wave_fault_rules
  paste0(
    "Hmax/Hs above ", r$max_hmax_hs_ratio, ", Hmax of 0 or below Hs, or Hs ",
    "and period unchanged for ", r$stuck_min_rows, " hours, and the hours ",
    "between and next to such readings"
  )
}
