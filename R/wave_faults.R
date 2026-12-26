#' Sensor-Fault Episodes in the Wave Record
#'
#' @description
#' A wave buoy that loses its heave signal does not always report missing
#' values. The October 2026 fault at M2 shows the other ways it fails: `Hmax`
#' of 12 to 22 m beside an `Hs` that does not move (ratio 8), `Hmax` of 0 for
#' days, and an `Hs` and mean period repeated to the last decimal for 162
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
#' **Faults of `Hmax`, and repeated records.**
#' A row shows a **symptom** of a fault when, at one station, it has any of:
#' \describe{
#'   \item{`ratio`}{`Hmax / Hs` above `max_hmax_hs_ratio`. Waves in one sea
#'     state do not reach 3 times `Hs` (rogue waves, ratio above 2, stay in).
#'     In calm sea (`Hs` below `hmax_floor_hs`) the ratio is not used: there
#'     `Hmax` must pass `max_hmax_hs_ratio` times `hmax_floor_hs` by more than
#'     one reporting step (`hmax_step`).}
#'   \item{`hmax_zero`}{`Hmax` of 0 with `Hs` at or above
#'     `hmax_floor_hs`.}
#'   \item{`hmax_below_hs`}{`Hmax` above 0 but below `Hs` by more than one
#'     reporting step (`hmax_step`), with `Hs` at or above `hmax_floor_hs`. The
#'     highest single wave cannot be lower than the mean of the highest third.}
#'   \item{`hs_stuck`}{The whole wave record is repeated unchanged from one
#'     row to the next (no gap longer than `merge_gap_hours`): `Hs`, mean
#'     period, and every recorded one of peak period, mean direction, peak
#'     direction and spread. How many rows in a row count as proof depends on
#'     how many of those four are recorded (`stuck_min_rows`, below).}
#' }
#' Symptom rows of one station that are at most `merge_gap_hours` apart form
#' one **episode**. Every row of the station from `pad_hours` before the first
#' to `pad_hours` after the last symptom row of the episode is flagged, so
#' the in-between rows (such as the 14:00 row on 2026-10-23, ratio 2.77) go
#' with it.
#'
#' **An `Hs` that no sea can have.** Two kinds of false `Hs` are marked one by
#' one, without the hours beside them, because those are in line with the rest
#' of the record:
#' \describe{
#'   \item{`steep`}{Steepness (`Hs` divided by the wavelength that belongs to
#'     the mean period, [calculate_wave_steepness()]) above `max_steepness`.
#'     Waves break long before that. Five hours at M6 in June to August 2019,
#'     one of them with 15.7 m between hours of 3.1 and 2.9 m. The next highest
#'     value in the record is 0.096.}
#'   \item{`hs_zero`}{`Hs` of exactly 0. The open sea is never flat; the lowest
#'     other `Hs` in the record is 0.08 m, and the wind in these hours was often
#'     above 10 knots.}
#' }
#' A jump from the hours beside it is NOT used as a sign of a false `Hs`. At M5
#' in February 2021 the sensor kept sending an old record, and there the values
#' that jump are the real ones.
#'
#' **Run-down.** A sensor that loses its signal can pass through small false
#' values on its way to 0. At M3 on 14 March 2026 `Hs` read 2.0, 0.35 and 0.12 m
#' in the three hours before 33 hours of 0, with a directional spread of 257 to
#' 290 degrees (50 to 117 the day before) and 18 knots of wind. A row that is
#' in an `Hmax` fault episode and at most `merge_gap_hours` from an `Hs` of 0
#' therefore loses its `Hs` too.
#'
#' `wave_hs_fault` is `TRUE` for every row whose `Hs` is to be left out:
#' repeated, too steep, 0, or run-down. The mean period of such a row belongs to
#' the same bad record and is left out with it.
#'
#' **Calm sea is not a fault.** The buoy reports `Hmax` in steps of 0.1 to
#' 0.2 m and gives 0 when the waves are too small for it. In the 2019-2026
#' record 2,104 rows have `Hs` from 0.08 to 0.35 m and `Hmax` 0; no row has
#' `Hmax` 0 with `Hs` between 0.36 and 0.81 m; the zeros above that come from
#' faults. `hmax_floor_hs` (0.5 m) lies in that empty range, so any limit
#' between 0.36 and 0.81 m gives the same result. Such a zero gets the reason
#' `hmax_floor`: its `Hmax` is treated as missing, but the row is not a fault,
#' starts no episode and has no hours around it left out.
#'
#' The same steps make other calm readings look odd without a fault: an `Hs` of
#' 0.23 m beside an `Hmax` of 0.94 m is a ratio of 4, and an `Hmax` one step
#' below `Hs` is rounding. Such readings are kept. `hmax_step` (0.16 m) is the
#' largest step in the record, 0.156 m, rounded up.
#'
#' **How many repeats prove a stuck record.** `Hs` and mean period are rounded
#' to coarse steps, so in steady sea they repeat by chance; a direction and a
#' spread almost never do. The limits were read from the 2019-2026 record by
#' hiding columns and counting the runs in which a hidden column still changed
#' (so the record was not stuck):
#' \itemize{
#'   \item All four of peak period, both directions and spread recorded, or
#'     three of them (spread or mean direction missing): 2 rows. By chance,
#'     two rows agree fewer than 30 times in the 277,057 pairs of hours.
#'   \item Two recorded: 4 rows. Chance runs reach 3.
#'   \item One or none recorded (M6 in early 2019, when `Hs` came in steps of
#'     0.1 m and the period in whole seconds): 24 rows. With that rounding,
#'     chance runs reach 23.
#' }
#' A run of unchanged `Hs` and period in which a direction or the spread still
#' changes is never called stuck, however long it is.
#'
#' The limits are package conventions chosen from the faults named here and
#' the 2019-2026 record (see `tests/testthat/test-wave-faults.R`), not
#' published limits.
#'
#' @name wave_faults
#' @keywords internal
NULL

# The one set of constants. Hours are hours of the row timestamps.
.wave_fault_rules <- list(
  # Largest Hmax/Hs of one sea state. Above it the row shows a fault symptom.
  # The storm summary uses the same value.
  max_hmax_hs_ratio = 3,
  # Hmax of 0 with Hs below this (m) is a wave too small for the buoy to
  # resolve, not a fault.
  hmax_floor_hs = 0.5,
  # The largest step (m) in which a buoy reports Hmax, rounded up. An Hmax
  # below Hs by no more than this is rounding, not a fault.
  hmax_step = 0.16,
  # Consecutive identical wave records that count as stuck, by how many of
  # `stuck_extra_columns` are recorded. See the Details above.
  stuck_min_rows = c("0" = 24L, "1" = 24L, "2" = 4L, "3" = 2L, "4" = 2L),
  stuck_extra_columns = c("tp", "mean_wave_direction", "thtp", "sprtp"),
  # Largest steepness (Hs over the wavelength of the mean period) of a real sea.
  # The record has 5 readings above it (0.106 to 0.37) and none between 0.096
  # and it.
  max_steepness = 0.1,
  # Symptom rows at most this many hours apart belong to one episode.
  merge_gap_hours = 3,
  # An episode also covers this many hours before and after its symptom rows.
  pad_hours = 1,
  # Hours of context needed before a window so that an episode or a stuck run
  # that began earlier is still seen (a stuck run needs up to 24 rows and an
  # episode reaches merge_gap_hours + pad_hours further).
  context_hours = 48
)

#' Flag Sensor-Fault Episodes in Wave Records
#'
#' @description
#' Marks the rows of a wave record that belong to a sensor-fault episode
#' (see the Details of `?wave_faults`). Rows are never removed.
#'
#' @param data Data frame with `time` (POSIXct), `station_id`, `wave_height`
#'   (Hs, m) and `hmax` (m). For the stuck-record test, `wave_period` (s) is
#'   needed (without it the test is skipped), and `tp`, `mean_wave_direction`,
#'   `thtp` and `sprtp` are used when present. Pass them: without them only a
#'   run of 24 or more rows can be called stuck. Rows may be in any order.
#'
#' @return `data` with four columns added, in the original row order:
#'   \describe{
#'     \item{`wave_fault`}{Logical, `TRUE` for a row in an episode.}
#'     \item{`wave_fault_reason`}{The first test a row fails, one of `"ratio"`,
#'       `"hmax_zero"`, `"hmax_below_hs"`, `"hs_stuck"`, `"hs_zero"`, `"steep"`, or
#'       `"episode"` for a row that is only between or next to symptom rows. `"hmax_floor"` marks
#'       an `Hmax` of 0 in calm sea, with `wave_fault` `FALSE`. `NA`
#'       otherwise.}
#'     \item{`wave_stuck`}{Logical, `TRUE` for a row of a stuck record,
#'       whatever its `wave_fault_reason`: its `Hs` is not a new measurement
#'       either.}
#'     \item{`wave_hs_fault`}{Logical, `TRUE` for every row whose `Hs` is to be
#'       left out: a stuck record, a steepness no sea can have, an `Hs` of 0, or
#'       the run-down beside it.}
#'   }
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
  data$wave_stuck <- rep(FALSE, n)
  data$wave_hs_fault <- rep(FALSE, n)
  if (n == 0L) {
    return(data)
  }

  hs <- data$wave_height
  hm <- data$hmax
  has_hs <- !is.na(hs) & hs > 0
  has_hm <- !is.na(hm)
  calm <- !is.na(hs) & hs < rules$hmax_floor_hs
  hs_zero <- !is.na(hs) & hs == 0
  steep <- rep(FALSE, n)
  if ("wave_period" %in% names(data)) {
    known <- has_hs & !is.na(data$wave_period) & data$wave_period > 0
    steep[known] <- calculate_wave_steepness(hs[known], data$wave_period[known]) >
      rules$max_steepness
  }
  floor_zero <- calm & !hs_zero & has_hm & hm == 0
  highest <- ifelse(
    calm, rules$max_hmax_hs_ratio * rules$hmax_floor_hs + rules$hmax_step,
    rules$max_hmax_hs_ratio * hs
  )
  data$wave_stuck <- .wave_stuck_rows(data, rules)
  symptom <- cbind(
    ratio = has_hs & has_hm & hm > highest,
    hmax_zero = has_hs & has_hm & hm == 0 & !floor_zero,
    hmax_below_hs = has_hs & has_hm & !calm & hm > 0 & hm < hs - rules$hmax_step,
    hs_stuck = data$wave_stuck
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
  run_down <- data$wave_fault & .near_hours(
    t_num, station, hs_zero, rules$merge_gap_hours
  )
  data$wave_hs_fault <- !is.na(hs) & (data$wave_stuck | steep | hs_zero | run_down)
  data$wave_fault_reason[data$wave_fault] <- "episode"
  data$wave_fault_reason[hs_zero] <- "hs_zero"
  data$wave_fault_reason[steep] <- "steep"
  data$wave_fault <- data$wave_fault | hs_zero | steep
  data$wave_fault_reason[any_symptom] <- first_reason[any_symptom]
  data$wave_fault_reason[floor_zero & !data$wave_fault] <- "hmax_floor"
  data
}

# TRUE for the rows that lie at most `hours` from a `mark`ed row of the station.
.near_hours <- function(t_num, station, mark, hours) {
  near <- rep(FALSE, length(t_num))
  for (s in unique(station[mark])) {
    idx <- which(station == s & !is.na(t_num))
    marked <- sort(t_num[idx][mark[idx]])
    if (length(marked) == 0L) next
    pos <- findInterval(t_num[idx], marked)
    before <- t_num[idx] - c(-Inf, marked)[pos + 1L]
    after <- c(marked, Inf)[pos + 1L] - t_num[idx]
    near[idx] <- pmin(before, after) <= hours * 3600
  }
  near
}

# Rows in a run of identical wave records at one station, long enough for the
# columns that are recorded (`stuck_min_rows`). A gap longer than
# `merge_gap_hours`, or any recorded column that changes, ends a run.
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
  extras <- intersect(rules$stuck_extra_columns, names(data))
  for (s in unique(station[ok])) {
    idx <- which(ok & station == s)
    idx <- idx[order(data$time[idx])]
    if (length(idx) < 2L) next
    later <- idx[-1]
    earlier <- idx[-length(idx)]
    same <- data$wave_height[later] == data$wave_height[earlier] &
      data$wave_period[later] == data$wave_period[earlier] &
      diff(as.numeric(data$time[idx])) <= rules$merge_gap_hours * 3600
    n_recorded <- rep(0L, length(later))
    for (col in extras) {
      agrees <- data[[col]][later] == data[[col]][earlier]
      same <- same & (is.na(agrees) | agrees)
      n_recorded <- n_recorded + !is.na(agrees)
    }
    run_id <- cumsum(c(TRUE, !same))
    # the pair with the fewest recorded columns decides how long the run
    # must be; a run of one row has no pair and is never stuck
    fewest <- tapply(n_recorded[same], factor(run_id[-1][same], levels = seq_len(max(run_id))), min)
    needed <- unname(rules$stuck_min_rows[as.character(fewest)])
    long_enough <- !is.na(needed) & tabulate(run_id) >= needed
    stuck[idx] <- long_enough[run_id]
  }
  stuck
}

#' Leave Suspect Wave Readings Out
#'
#' @description
#' `mask_faulty_hmax()` flags the data with [flag_wave_faults()] and sets
#' `hmax` to `NA` in the rows of a sensor-fault episode and where `hmax` is 0
#' in calm sea (`"hmax_floor"`), so every rogue-wave count, highest-`Hmax`
#' record, return level and anomaly list built from the result leaves them out.
#'
#' `mask_wave_faults()` does that and also sets `wave_height` and `wave_period`
#' to `NA` in the rows marked in `wave_hs_fault`: a repeated record, where `Hs`
#' is an old value sent again, a height too steep for any sea, an `Hs` of 0 and
#' the run-down beside it. The first row of a repeated run is probably a real
#' reading; it is left out with the others, because nothing in the data tells
#' it apart. `Hs` in every other row stays. The pipeline uses this one for all
#' published results.
#'
#' No row is removed and no other column is changed. The peak period, the
#' directions and the spread of a marked row are as doubtful as its `Hs`; they
#' are kept because no published figure uses them except the type of wave
#' record. The original values are kept in `hmax_raw`, `wave_height_raw` and
#' `wave_period_raw`.
#'
#' @inheritParams flag_wave_faults
#' @return `data` with the columns of [flag_wave_faults()] and `hmax_raw` (and,
#'   from `mask_wave_faults()`, `wave_height_raw` and, when there is a
#'   `wave_period`, `wave_period_raw`) added.
#' @export
#' @family rogue-waves
#' @examples
#' d <- data.frame(
#'   time = as.POSIXct("2026-10-23 15:00", tz = "UTC") + 3600 * 0:1,
#'   station_id = "M2", wave_height = c(2.7, 2.2), hmax = c(21.7, 3.9)
#' )
#' mask_faulty_hmax(d)
#' mask_wave_faults(d)
mask_faulty_hmax <- function(data) {
  out <- flag_wave_faults(data)
  out$hmax_raw <- out$hmax
  out$hmax[out$wave_fault | out$wave_fault_reason %in% "hmax_floor"] <- NA_real_
  out
}

#' @rdname mask_faulty_hmax
#' @export
mask_wave_faults <- function(data) {
  out <- mask_faulty_hmax(data)
  out$wave_height_raw <- out$wave_height
  out$wave_height[out$wave_hs_fault] <- NA_real_
  if ("wave_period" %in% names(out)) {
    out$wave_period_raw <- out$wave_period
    out$wave_period[out$wave_hs_fault] <- NA_real_
  }
  out
}

#' Count Flagged Rows and Left-Out Readings per Station
#'
#' @param flagged Output of [flag_wave_faults()], [mask_faulty_hmax()] or
#'   [mask_wave_faults()].
#' @return Data frame with one row per station:
#'   \describe{
#'     \item{`n_rows`}{Rows.}
#'     \item{`n_fault`, `share_fault`}{Rows in an episode, with or without a
#'       wave reading, and their share.}
#'     \item{`n_episode_only`}{Rows flagged only for lying between or next to
#'       symptom rows.}
#'     \item{`n_hmax_left_out`}{`Hmax` readings in an episode. This is the
#'       published count: an hour without an `Hmax` has nothing to leave out.}
#'     \item{`n_rogue_left_out`}{Those among them that meet the rogue-wave rule
#'       ([rogue_wave_rule()]).}
#'     \item{`n_hs_left_out`}{`Hs` readings left out, for any reason; the sum of
#'       the next four.}
#'     \item{`n_hs_repeated`}{In a stuck record.}
#'     \item{`n_hs_steep`}{Too steep for any sea.}
#'     \item{`n_hs_zero`}{Exactly 0.}
#'     \item{`n_hs_run_down`}{In an `Hmax` fault episode just before or after an
#'       `Hs` of 0.}
#'     \item{`n_hmax_floor`}{`Hmax` readings of 0 in calm sea: treated as
#'       missing, not faults.}
#'   }
#' @export
#' @family rogue-waves
#' @examples
#' d <- data.frame(
#'   time = as.POSIXct("2026-10-23 15:00", tz = "UTC") + 3600 * 0:1,
#'   station_id = "M2", wave_height = c(2.7, 2.2), hmax = c(21.7, 3.9)
#' )
#' summarise_wave_faults(flag_wave_faults(d))
summarise_wave_faults <- function(flagged) {
  added <- c("station_id", "wave_fault", "wave_fault_reason", "wave_stuck", "wave_hs_fault")
  if (!is.data.frame(flagged) || !all(added %in% names(flagged))) {
    cli::cli_abort(c(
      "x" = "{.arg flagged} must come from {.fn flag_wave_faults}.",
      "i" = "It needs the columns {.field {added}}."
    ))
  }
  hmax <- .raw_reading(flagged, "hmax")
  hs <- .raw_reading(flagged, "wave_height")
  hs_out <- flagged$wave_hs_fault & !is.na(hs)
  single <- flagged$wave_fault_reason %in% c("steep", "hs_zero")
  x <- data.frame(
    station_id = as.character(flagged$station_id),
    fault = flagged$wave_fault,
    episode_only = flagged$wave_fault_reason %in% "episode",
    hmax_out = flagged$wave_fault & !is.na(hmax),
    rogue_out = flagged$wave_fault & is_rogue_wave(hmax, hs),
    hs_out = hs_out,
    hs_repeated = hs_out & flagged$wave_stuck & !single,
    hs_steep = hs_out & flagged$wave_fault_reason %in% "steep",
    hs_zero = hs_out & flagged$wave_fault_reason %in% "hs_zero",
    hs_run_down = hs_out & !flagged$wave_stuck & !single,
    hmax_floor = flagged$wave_fault_reason %in% "hmax_floor",
    stringsAsFactors = FALSE
  )
  out <- x |>
    dplyr::summarise(
      n_rows = dplyr::n(),
      n_fault = sum(.data$fault),
      n_episode_only = sum(.data$episode_only),
      share_fault = mean(.data$fault),
      n_hmax_left_out = sum(.data$hmax_out),
      n_rogue_left_out = sum(.data$rogue_out),
      n_hs_left_out = sum(.data$hs_out),
      n_hs_repeated = sum(.data$hs_repeated),
      n_hs_steep = sum(.data$hs_steep),
      n_hs_zero = sum(.data$hs_zero),
      n_hs_run_down = sum(.data$hs_run_down),
      n_hmax_floor = sum(.data$hmax_floor),
      .by = "station_id"
    ) |>
    dplyr::arrange(.data$station_id)
  as.data.frame(out)
}

# The reading as it was recorded: the `_raw` copy when the data were masked.
.raw_reading <- function(data, column) {
  raw <- paste0(column, "_raw")
  if (raw %in% names(data)) data[[raw]] else data[[column]]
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

#' The Published Statement of What Was Left Out
#'
#' The one count and the one wording, used by every page. Faults, the rogue
#' waves among them, repeated `Hs` and the zeros of calm sea are separate
#' numbers.
#'
#' @param summary Output of [summarise_wave_faults()].
#' @return A single string.
#' @noRd
wave_left_out_note <- function(summary) {
  total <- function(col) sum(summary[[col]])
  count <- function(n, one, many) {
    paste(format(n, big.mark = ","), if (n == 1L) one else many)
  }
  rule <- rogue_wave_rule()
  paste0(
    "Left out as suspected sensor faults: ",
    count(total("n_hmax_left_out"), "Hmax reading", "Hmax readings"),
    " (", wave_fault_rule_text(), "). Of these, ",
    format(total("n_rogue_left_out"), big.mark = ","),
    " would have counted as rogue waves (Hmax above ", rule$ratio,
    " times Hs, Hs at least ", rule$min_hs, " m). Hs is left out as well in ",
    count(total("n_hs_left_out"), "hour", "hours"), ": ",
    format(total("n_hs_repeated"), big.mark = ","),
    " in runs in which the whole wave record did not change from one ",
    "reading to the next (the first reading of such a run is probably real, but ",
    "it is left out with the rest), ",
    total("n_hs_zero"), " with an Hs of exactly 0, which the open sea never has, ",
    total("n_hs_steep"), " in which the waves would be too steep to exist (Hs more than ",
    .wave_fault_rules$max_steepness, " of the distance between two crests) and ",
    total("n_hs_run_down"), " just before or after an Hs of 0, while the sensor was ",
    "failing. Counted separately, and not as faults: ",
    count(total("n_hmax_floor"), "Hmax reading", "Hmax readings"),
    " of 0 in calm sea (Hs below ", .wave_fault_rules$hmax_floor_hs,
    " m), where the waves are too small for the buoy to resolve; that Hmax is ",
    "treated as missing."
  )
}

#' One-sentence description of the fault rules, built from the constants
#' @noRd
wave_fault_rule_text <- function() {
  r <- .wave_fault_rules
  paste0(
    "Hmax/Hs above ", r$max_hmax_hs_ratio, ", Hmax more than ", r$hmax_step,
    " m below Hs or Hmax of 0, each with Hs of ", r$hmax_floor_hs, " m or more, or a wave record repeated ",
    "unchanged from one hour to the next, and the hours between and next to ",
    "such readings; also an Hs of 0 or one too steep for any sea"
  )
}
