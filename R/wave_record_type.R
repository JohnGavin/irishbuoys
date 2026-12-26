#' Two Types of Wave Record
#'
#' @description
#' The way the buoys measure or process waves changed during the record. The
#' provider's metadata do not say which instrument was used, so the two kinds
#' are called the **older** and the **newer** type of record. For the same sea
#' they give the same `Hs` and mean period, but the newer type gives a higher
#' `Hmax`, so more of its readings pass the rogue-wave limit. Counts of rogue
#' waves, and anything else built on `Hmax`, must not be compared between
#' types, years or buoys without the type.
#'
#' @details
#' **How the types are told apart.** Not by `Hmax / Hs`, which is what differs
#' and would make the argument circular. The newer type reports the peak period
#' (`tp`) only at the values in `.wave_record_rules$newer_tp`. The older type
#' uses many values in between. One reading at an in-between value therefore
#' points to the older type, and a long stretch without any points to the
#' newer. A reading is informative when
#' \itemize{
#'   \item the directional spread (`sprtp`) was recorded as well. When a buoy
#'     loses its direction signal it falls back to in-between peak periods
#'     whatever the type (M5, February to April 2023);
#'   \item `tp` is at least `min_tp`. Below it the two sets of values are close
#'     to each other and say little.
#' }
#'
#' [derive_wave_record_periods()] finds the most likely sequence of types at
#' each station (a hidden Markov model with fixed rates, solved exactly), and
#' dates each change to the hour. A stretch is **unclear** when the two types
#' alternate from hour to hour, or when more than `max_uninformative` readings
#' in a row are not informative.
#'
#' The result is the committed table `inst/extdata/wave_record_periods.csv`,
#' written by `inst/scripts/build_wave_record_periods.R`.
#' [label_wave_record_type()] looks readings up in it. A reading after the
#' start of a station's last period gets that period's type, however late it
#' is, and [check_wave_record_type()] warns when recent readings disagree.
#'
#' A period holds the type of nearly all of its readings, not of every one: in
#' 2020 up to about 1 in 10 readings of a newer period are of the older type.
#'
#' @name wave_record_type
#' @keywords internal
NULL

# The one set of constants.
.wave_record_rules <- list(
  # Peak periods (s) of the newer type: every value it reported at M2 and M3
  # from January 2023 (checked against the committed Parquet in the tests).
  newer_tp = c(
    2.344, 2.461, 2.578, 2.695, 2.813, 2.93, 3.047, 3.164, 3.281, 3.398, 3.516,
    3.75, 3.867, 3.984, 4.219, 4.336, 4.57, 4.805, 5.039, 5.273, 5.508, 5.859,
    6.211, 6.68, 7.148, 7.734, 8.32, 9.141, 9.961, 10.547, 11.133, 11.719,
    12.539, 13.359, 14.297, 15.352, 16.641, 18.164, 20.039, 22.266, 24.961, 28.594
  ),
  min_tp = 5.4,
  # Share of the informative readings at an in-between value, by type.
  between_share = c(older = 0.8, unclear = 0.4, newer = 0.03),
  # Chance of a change of type from one informative reading to the next. Small,
  # so that a chance run of readings does not count as a change.
  switch_chance = 1e-6,
  # A week of hourly readings.
  max_uninformative = 168,
  # The check of recent readings.
  check_days = 14,
  check_min_readings = 48
)

.wave_record_types <- c("older", "newer", "unclear")

# Per row: NA when the reading is not informative, else TRUE for an in-between
# peak period (older) and FALSE for one of the newer type's values.
.wave_record_between <- function(data, rules = .wave_record_rules) {
  usable <- !is.na(data$tp) & !is.na(data$sprtp) & data$tp >= rules$min_tp
  between <- !(round(data$tp, 3) %in% rules$newer_tp)
  ifelse(usable, between, NA)
}

# The most likely sequence of types for the informative readings of one
# station, in time order (Viterbi algorithm).
.wave_record_path <- function(between, rules = .wave_record_rules) {
  p <- rules$between_share
  k <- length(p)
  n <- length(between)
  score <- rbind(log(1 - p), log(p))[between + 1L, , drop = FALSE]
  move <- matrix(log(rules$switch_chance), k, k)
  diag(move) <- log(1 - (k - 1) * rules$switch_chance)
  back <- matrix(1L, n, k)
  best <- score[1, ]
  for (i in seq_len(n)[-1]) {
    from <- best + move
    back[i, ] <- max.col(t(from), ties.method = "first")
    best <- from[cbind(back[i, ], seq_len(k))] + score[i, ]
  }
  path <- integer(n)
  path[n] <- which.max(best)
  for (i in rev(seq_len(n)[-1])) path[i - 1L] <- back[i, path[i]]
  names(p)[path]
}

.check_record_columns <- function(data, required) {
  if (!is.data.frame(data) || !all(required %in% names(data))) {
    missing_cols <- setdiff(required, names(data))
    cli::cli_abort(c(
      "x" = "{.arg data} must be a data frame with columns {.field {required}}.",
      "i" = "Missing: {.field {missing_cols}}."
    ))
  }
  if (!inherits(data$time, "POSIXt")) {
    cli::cli_abort(c(
      "x" = "{.field time} must be date-times, not {.cls {class(data$time)}}."
    ))
  }
}

#' Find the Periods of Each Type of Wave Record
#'
#' @description
#' Works out, from the peak periods alone, when each station reported the older
#' and the newer type of wave record (see `?wave_record_type`). `Hmax` plays no
#' part in it.
#'
#' @param data Data frame with `station_id`, `time` (POSIXct), `wave_height`,
#'   `tp` and `sprtp`.
#' @return Data frame, one row per period in time order within a station:
#'   `station_id`, `start` and `end` (first and last reading, UTC; `end` is
#'   `NA` for the last period, which is open), `record_type`, `n_informative`
#'   (informative readings) and `pct_between` (how many of them, in percent,
#'   are at an in-between peak period).
#' @export
#' @family wave-record-type
#' @examples
#' d <- data.frame(
#'   station_id = "M3", time = as.POSIXct("2022-11-20", tz = "UTC") + 3600 * 0:99,
#'   wave_height = 3, sprtp = 40,
#'   tp = c(rep(c(9.258, 9.375), 25), rep(c(9.141, 9.961), 25))
#' )
#' derive_wave_record_periods(d)
derive_wave_record_periods <- function(data) {
  .check_record_columns(data, c("station_id", "time", "wave_height", "tp", "sprtp"))
  has_wave <- !is.na(data$wave_height) | !is.na(data$tp)
  data <- data[has_wave & !is.na(data$time) & !is.na(data$station_id), , drop = FALSE]
  data$between <- .wave_record_between(data)
  parts <- lapply(split(data, as.character(data$station_id)), .station_record_periods)
  out <- do.call(rbind, unname(parts))
  rownames(out) <- NULL
  out
}

.station_record_periods <- function(d, rules = .wave_record_rules) {
  d <- d[order(d$time), , drop = FALSE]
  known <- which(!is.na(d$between))
  type <- rep("unclear", nrow(d))
  if (length(known) > 0L) {
    # a row takes the type of the last informative reading up to it (the first
    # rows: of the next one), unless it is in a long run without any
    path <- .wave_record_path(d$between[known], rules)
    type <- path[pmax(findInterval(seq_len(nrow(d)), known), 1L)]
    blank <- rle(is.na(d$between))
    long <- blank$values & blank$lengths > rules$max_uninformative
    type[rep(long, blank$lengths)] <- "unclear"
  }
  run <- cumsum(c(TRUE, type[-1] != type[-length(type)]))
  out <- lapply(split(seq_len(nrow(d)), run), function(i) {
    b <- d$between[i]
    data.frame(
      station_id = as.character(d$station_id[i[1]]),
      start = d$time[i[1]], end = d$time[i[length(i)]], record_type = type[i[1]],
      n_informative = sum(!is.na(b)),
      pct_between = if (all(is.na(b))) NA_real_ else round(100 * mean(b, na.rm = TRUE), 1)
    )
  })
  out <- do.call(rbind, out)
  out$end[nrow(out)] <- NA
  out
}

# ---- the committed table -----------------------------------------------------

#' Read the Committed Periods of Each Type of Wave Record
#'
#' @param path CSV file; by default the one shipped with the package.
#' @return Data frame as from [derive_wave_record_periods()].
#' @export
#' @family wave-record-type
#' @examples
#' head(read_wave_record_periods())
read_wave_record_periods <- function(path = wave_record_file("wave_record_periods.csv")) {
  out <- .read_wave_record_csv(path, c("station_id", "start", "end", "record_type"))
  out$start <- .parse_utc(out$start)
  out$end <- .parse_utc(out$end)
  if (anyNA(out$start) || !all(out$record_type %in% .wave_record_types)) {
    cli::cli_abort(c(
      "x" = "{.file {path}} has a row without a start or with an unknown type.",
      "i" = "Rebuild it with {.file inst/scripts/build_wave_record_periods.R}."
    ))
  }
  out
}

wave_record_file <- function(name) {
  system.file("extdata", name, package = "irishbuoys")
}

.read_wave_record_csv <- function(path, required) {
  if (length(path) != 1L || !file.exists(path)) {
    cli::cli_abort(c(
      "x" = "File not found: {.file {path}}.",
      "i" = "The wave-record tables are written by the scripts in {.file inst/scripts}."
    ))
  }
  out <- utils::read.csv(path, stringsAsFactors = FALSE)
  missing_cols <- setdiff(required, names(out))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(c("x" = "{.file {path}} lacks the columns {.field {missing_cols}}."))
  }
  out
}

.utc_text <- function(t) ifelse(is.na(t), NA, format(t, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
.parse_utc <- function(x) as.POSIXct(as.character(x), format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

#' Label Readings With the Type of Their Wave Record
#'
#' @param data Data frame with `station_id` and `time` (POSIXct).
#' @param periods Table from [read_wave_record_periods()].
#' @return `data` with the column `wave_record_type` added: `"older"`,
#'   `"newer"` or `"unclear"`. A reading from the start of a station's last
#'   period on has that period's type. One before a station's first period, or
#'   from a station that is not in the table, is `"unclear"`.
#' @export
#' @family wave-record-type
#' @examples
#' label_wave_record_type(data.frame(
#'   station_id = "M3",
#'   time = as.POSIXct(c("2022-11-21 12:00", "2022-11-21 13:00"), tz = "UTC")
#' ))
label_wave_record_type <- function(data, periods = read_wave_record_periods()) {
  .check_record_columns(data, c("station_id", "time"))
  type <- rep("unclear", nrow(data))
  for (s in unique(periods$station_id)) {
    p <- periods[periods$station_id == s, , drop = FALSE]
    p <- p[order(p$start), , drop = FALSE]
    rows <- which(data$station_id == s & !is.na(data$time))
    pos <- findInterval(as.numeric(data$time[rows]), as.numeric(p$start))
    type[rows[pos > 0L]] <- p$record_type[pos[pos > 0L]]
  }
  data$wave_record_type <- type
  data
}

#' Check the Labels Against Recent Readings
#'
#' @description
#' The table of periods is a file, so it goes stale when a buoy changes type
#' again. This looks at the informative readings (see `?wave_record_type`) of
#' the last two weeks of each station and compares the type they point to with
#' the type the table gives them. It warns when they disagree.
#'
#' @inheritParams label_wave_record_type
#' @param data Data frame with `station_id`, `time`, `tp` and `sprtp`.
#' @return Data frame, one row per station: `station_id`, `latest` (newest
#'   reading), `n_informative`, `labelled`, `observed` (`NA` when there are too
#'   few informative readings) and `status`: `"agrees"`, `"differs"` or
#'   `"cannot tell"`.
#' @export
#' @family wave-record-type
#' @examples
#' d <- data.frame(
#'   station_id = "M3", time = as.POSIXct("2030-01-01", tz = "UTC") + 3600 * 0:99,
#'   tp = rep(c(9.141, 9.961), 50), sprtp = 40
#' )
#' check_wave_record_type(d)
check_wave_record_type <- function(data, periods = read_wave_record_periods()) {
  .check_record_columns(data, c("station_id", "time", "tp", "sprtp"))
  rules <- .wave_record_rules
  data <- data[!is.na(data$tp) & !is.na(data$time), , drop = FALSE]
  data <- label_wave_record_type(data, periods)
  data$between <- .wave_record_between(data)
  one_station <- function(d) {
    latest <- max(d$time)
    labelled <- d$wave_record_type[which.max(d$time)]
    # only readings of the present period: just after a change the two weeks
    # hold the type before it as well
    recent <- d[d$time > latest - rules$check_days * 86400 &
                  d$wave_record_type == labelled, , drop = FALSE]
    b <- recent$between[!is.na(recent$between)]
    observed <- if (length(b) < rules$check_min_readings) {
      NA_character_
    } else {
      p <- rules$between_share
      names(p)[which.max(sum(b) * log(p) + sum(!b) * log(1 - p))]
    }
    data.frame(
      station_id = as.character(d$station_id[1]), latest = latest,
      n_informative = length(b), labelled = labelled, observed = observed,
      status = if (is.na(observed)) {
        "cannot tell"
      } else if (observed == labelled) {
        "agrees"
      } else {
        "differs"
      }
    )
  }
  out <- do.call(rbind, unname(lapply(split(data, as.character(data$station_id)), one_station)))
  differs <- out$station_id[out$status == "differs"]
  if (length(differs) > 0L) {
    cli::cli_warn(c(
      "!" = "The type of wave record in {.file wave_record_periods.csv} no longer fits the recent readings at {differs}.",
      "i" = "Rebuild the table with {.file inst/scripts/build_wave_record_periods.R}."
    ))
  }
  out
}

# The result of the check in one sentence for a page.
wave_record_check_note <- function(check) {
  at <- function(status) .and(check$station_id[check$status == status])
  parts <- c(
    if (any(check$status == "agrees")) paste0("they fit the type given here at ", at("agrees")),
    if (any(check$status == "differs")) {
      paste0("they do NOT fit it at ", at("differs"), ", where the type since the last change is out of date")
    },
    if (any(check$status == "cannot tell")) {
      paste0("they cannot tell the type at ", at("cannot tell"))
    }
  )
  paste0(
    "Check of the last ", .wave_record_rules$check_days, " days of readings: ",
    paste(parts, collapse = "; "), "."
  )
}

.and <- function(x) {
  if (length(x) < 2L) return(paste(x))
  paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)])
}

# ---- numbers by type ---------------------------------------------------------

#' Rogue Waves by Type of Wave Record
#'
#' @description
#' Splits the rogue-wave count ([rogue_wave_rule()]) by station and by type of
#' wave record, with the hours that could have held one. The parts add up to the
#' published total.
#'
#' @inheritParams label_wave_record_type
#' @param data Data frame with `station_id`, `time`, `wave_height` and `hmax`,
#'   suspect readings masked ([mask_wave_faults()]) or marked in `wave_fault`.
#' @return Data frame, one row per station and type, then one row per type for
#'   all stations (`station_id` `"All"`): `station_id`, `record_type`,
#'   `eligible_hours` (readings with an `Hmax` and `Hs` at or above the rule's
#'   lower limit), `rogue_waves` and `rogue_pct` (rogue waves per 100 eligible
#'   hours).
#' @export
#' @family wave-record-type
#' @examples
#' rogue_by_record_type(data.frame(
#'   station_id = "M3", wave_height = 3, hmax = c(4.5, 7),
#'   time = as.POSIXct(c("2021-06-01", "2024-06-01"), tz = "UTC")
#' ))
rogue_by_record_type <- function(data, periods = read_wave_record_periods()) {
  .check_record_columns(data, c("station_id", "time", "wave_height", "hmax"))
  data <- label_wave_record_type(data, periods)
  sound <- if (is.null(data[["wave_fault"]])) rep(TRUE, nrow(data)) else !data$wave_fault
  eligible <- data.frame(
    station_id = as.character(data$station_id),
    record_type = factor(data$wave_record_type, .wave_record_types),
    rogue = is_rogue_wave(data$hmax, data$wave_height, data[["wave_fault"]])
  )[sound & !is.na(data$hmax) & !is.na(data$wave_height) &
      data$wave_height >= rogue_wave_rule()$min_hs, , drop = FALSE]
  count <- function(d, by) {
    dplyr::summarise(
      d, eligible_hours = dplyr::n(), rogue_waves = sum(.data$rogue),
      rogue_pct = round(100 * mean(.data$rogue), 2), .by = dplyr::all_of(by)
    )
  }
  stations <- count(eligible, c("station_id", "record_type")) |>
    dplyr::arrange(.data$station_id, .data$record_type)
  all <- count(eligible, "record_type") |>
    dplyr::arrange(.data$record_type) |>
    dplyr::mutate(station_id = "All", .before = 1)
  out <- as.data.frame(dplyr::bind_rows(stations, all))
  out$record_type <- as.character(out$record_type)
  out
}

# Median Hmax/Hs of each type, over the readings high enough for the rule.
record_type_ratios <- function(data, periods = read_wave_record_periods()) {
  data <- .rated_readings(data, periods)
  if (nrow(data) == 0L) return(stats::setNames(numeric(), character()))
  out <- tapply(data$ratio, data$wave_record_type, stats::median)
  stats::setNames(as.numeric(out), names(out))
}

.rated_readings <- function(data, periods) {
  .check_record_columns(data, c("station_id", "time", "wave_height", "hmax"))
  use <- !is.na(data$hmax) & !is.na(data$wave_height) &
    data$wave_height >= rogue_wave_rule()$min_hs
  if (!is.null(data[["wave_fault"]])) use <- use & !data$wave_fault
  data <- label_wave_record_type(data[use, , drop = FALSE], periods)
  data$ratio <- data$hmax / data$wave_height
  data
}

#' Median Hmax/Hs per Station, Quarter and Type of Wave Record
#'
#' @inheritParams rogue_by_record_type
#' @param min_readings A quarter with fewer readings of one type is left out.
#' @return Data frame with `station_id`, `quarter` (its first day),
#'   `record_type`, `n` and `ratio` (median of `Hmax / Hs`).
#' @export
#' @family wave-record-type
#' @examples
#' record_ratio_by_quarter(data.frame(
#'   station_id = "M3", wave_height = 3, hmax = 4.8,
#'   time = as.POSIXct("2024-01-01", tz = "UTC") + 3600 * 0:29
#' ))
record_ratio_by_quarter <- function(data, periods = read_wave_record_periods(),
                                    min_readings = 24L) {
  data <- .rated_readings(data, periods)
  month <- as.integer(format(data$time, "%m", tz = "UTC"))
  data$quarter <- as.Date(sprintf(
    "%s-%02d-01", format(data$time, "%Y", tz = "UTC"), 3L * ((month - 1L) %/% 3L) + 1L
  ))
  out <- dplyr::summarise(
    data, n = dplyr::n(), ratio = stats::median(.data$ratio),
    .by = c("station_id", "quarter", "wave_record_type")
  ) |>
    dplyr::filter(.data$n >= min_readings) |>
    dplyr::rename(record_type = "wave_record_type") |>
    dplyr::arrange(.data$station_id, .data$quarter, .data$record_type)
  as.data.frame(out)
}

# ---- the same sea, both types ------------------------------------------------

#' The Hours With Both Types of Record
#'
#' @description
#' The provider holds two wave records for each of some hours at M6 in November
#' 2022, one of each type, with the same wind. `read_wave_record_pairs()` reads
#' the committed copy, `inst/extdata/wave_record_pairs.csv`, which
#' `inst/scripts/fetch_wave_record_pairs.R` fetches. `summarise_wave_record_pairs()`
#' compares the two records of each hour.
#'
#' @param path CSV file; by default the one shipped with the package.
#' @return `read_wave_record_pairs()`: data frame with two rows per hour
#'   (`record_type` `"older"` and `"newer"`).
#' @export
#' @family wave-record-type
#' @examples
#' summarise_wave_record_pairs(read_wave_record_pairs())$n_hours
read_wave_record_pairs <- function(path = wave_record_file("wave_record_pairs.csv")) {
  out <- .read_wave_record_csv(path, c(
    "station_id", "time", "record_type", "wave_height", "hmax", "wave_period"
  ))
  out$time <- .parse_utc(out$time)
  out
}

#' @rdname read_wave_record_pairs
#' @param pairs Data frame from `read_wave_record_pairs()`.
#' @return `summarise_wave_record_pairs()`: list with `station_id`, `n_hours`,
#'   `first`, `last`; the median over the hours of newer divided by older for
#'   `hs`, `hmax` and `period`; the median `Hmax / Hs` of each type
#'   (`ratio_older`, `ratio_newer`); and the readings of each type that meet the
#'   rogue-wave rule (`rogue_older`, `rogue_newer`).
#' @export
summarise_wave_record_pairs <- function(pairs) {
  older <- pairs[pairs$record_type == "older", , drop = FALSE]
  newer <- pairs[pairs$record_type == "newer", , drop = FALSE]
  newer <- newer[match(as.numeric(older$time), as.numeric(newer$time)), , drop = FALSE]
  if (nrow(older) == 0L || 2L * nrow(older) != nrow(pairs) || anyNA(newer$time)) {
    cli::cli_abort(c("x" = "{.arg pairs} must hold one older and one newer record for every hour."))
  }
  middle <- function(x) stats::median(x)
  list(
    station_id = unique(older$station_id), n_hours = nrow(older),
    first = min(older$time), last = max(older$time),
    hs = middle(newer$wave_height / older$wave_height),
    hmax = middle(newer$hmax / older$hmax),
    period = middle(newer$wave_period / older$wave_period),
    ratio_older = middle(older$hmax / older$wave_height),
    ratio_newer = middle(newer$hmax / newer$wave_height),
    rogue_older = sum(is_rogue_wave(older$hmax, older$wave_height)),
    rogue_newer = sum(is_rogue_wave(newer$hmax, newer$wave_height))
  )
}

# ---- words -------------------------------------------------------------------

.long_date <- function(t) sub("^0", "", format(t, "%d %B %Y", tz = "UTC"))
.count <- function(n) format(n, big.mark = ",", trim = TRUE)

# "1,000 rogue waves in 90,000 hours of the older type (1.11%), ..." for all
# stations. An hour counts when Hs is high enough for the rule.
record_type_counts_text <- function(split) {
  all <- split[split$station_id == "All", , drop = FALSE]
  if (nrow(all) == 0L) return("no eligible hours")
  .and(sprintf(
    "%s%s in %s hours of %s type (%.2f%%)",
    .count(all$rogue_waves), ifelse(seq_len(nrow(all)) == 1L, " rogue waves", ""),
    .count(all$eligible_hours),
    ifelse(all$record_type == "unclear", "unclear", paste("the", all$record_type)), all$rogue_pct
  ))
}

# Where the explanation is, for a page or the API.
.wave_record_anchor <- "wave-record-types"
wave_record_link <- function(from = c("page", "analysis", "api")) {
  from <- match.arg(from)
  target <- paste0("wave_analysis.html#", .wave_record_anchor)
  switch(from,
    analysis = paste0("[Two types of wave record](#", .wave_record_anchor, ")"),
    page = paste0("[Two types of wave record](", target, ")"),
    api = paste0("https://johngavin.github.io/irishbuoys/vignettes/", target)
  )
}

#' The Caution That Goes With a Count of Rogue Waves
#'
#' @param split Output of [rogue_by_record_type()].
#' @param link Text or URL that leads to the explanation; `NULL` for none.
#' @return A single string.
#' @noRd
rogue_type_caution <- function(split, link = wave_record_link("page")) {
  paste0(
    "This count mixes two types of wave record, and the newer type gives a higher ",
    "Hmax for the same sea: ", record_type_counts_text(split), ", counting hours ",
    "with Hs of at least ", rogue_wave_rule()$min_hs, " m. Do not compare counts ",
    "between years or buoys without the type.",
    if (!is.null(link)) paste0(" See ", link, ".")
  )
}

#' The Caution That Goes With Other Results Built on Hmax
#'
#' @param what What the caution is about, for example `"These return levels"`.
#' @param ratios Output of `record_type_ratios()`.
#' @inheritParams rogue_type_caution
#' @return A single string.
#' @noRd
hmax_type_caution <- function(what, ratios, link = wave_record_link("page")) {
  paste0(
    what, " mix two types of wave record and are not corrected for it. The newer ",
    "type gives a higher Hmax for the same sea (", record_ratio_text(ratios),
    "); Hs is nearly the same in both.",
    if (!is.null(link)) paste0(" See ", link, ".")
  )
}

# For the test whether rogue waves travel from one buoy to the next.
propagation_type_caution <- function(split, link = "the wave analysis page") {
  paste0(
    "This test does not separate the two types of wave record. The newer type gives ",
    "more rogue waves (", record_type_counts_text(split), "), and several buoys changed ",
    "type at the same time, so they have more rogue waves in the same months whatever ",
    "the sea did. A significant result here is therefore no proof that rogue waves ",
    "travel between buoys. See ", link, "."
  )
}

record_ratio_text <- function(ratios) {
  ratios <- ratios[intersect(c("older", "newer"), names(ratios))]
  if (length(ratios) == 0L) return("no readings to compare")
  paste("the middle value of Hmax/Hs is", .and(sprintf("%.2f in the %s type", ratios, names(ratios))))
}

#' The Explanation on the Wave Analysis Page
#'
#' @param split,ratios,pairs,periods Outputs of [rogue_by_record_type()],
#'   `record_type_ratios()`, [summarise_wave_record_pairs()] and
#'   [read_wave_record_periods()].
#' @return Character vector, one markdown paragraph each.
#' @noRd
wave_record_explanation <- function(split, ratios, pairs, periods) {
  pct <- function(x) sprintf("%.0f%%", 100 * abs(x - 1))
  than <- function(x) {
    if (abs(x - 1) < 0.005) "the same" else paste(pct(x), if (x > 1) "higher" else "lower")
  }
  now <- periods[!duplicated(periods$station_id, fromLast = TRUE), , drop = FALSE]
  now_text <- vapply(split(now, factor(now$record_type, .wave_record_types), drop = TRUE), function(d) {
    paste0(d$record_type[1], " at ", .and(paste0(d$station_id, " (since ", .long_date(d$start), ")")))
  }, character(1))
  # the day on which most buoys went over to the newer type
  newer <- periods[periods$record_type == "newer", , drop = FALSE]
  day <- names(which.max(table(format(newer$start, "%Y-%m-%d"))))
  together <- newer$station_id[format(newer$start, "%Y-%m-%d") == day]
  c(
    paste0(
      "**What changed.** The way the buoys measure or process waves has changed ",
      "during the record, more than once and not always at the same time. The largest change was on ",
      .long_date(as.POSIXct(day, tz = "UTC")), ", at ", .and(together), ". The data ",
      "provider's description does not say which instrument was used, so this page ",
      "speaks of an older and a newer type of record. In the latest data the type is ",
      paste(now_text, collapse = "; "), ". The table below lists every period."
    ),
    paste0(
      "**Why it matters.** The two types agree on Hs, the usual height of the sea, ",
      "but not on Hmax, the highest single wave. For ", pairs$n_hours, " hours at ",
      pairs$station_id, ", from ", .long_date(pairs$first), " to ", .long_date(pairs$last),
      ", the provider holds one record of each type: same buoy, same hour, same wind. In the ",
      "typical hour (the median) the newer record's Hs is ", than(pairs$hs), ", its wave ",
      "period is ", than(pairs$period), ", and its Hmax is ", than(pairs$hmax), ". ",
      "The middle value of Hmax divided by Hs was ", sprintf("%.2f", pairs$ratio_older),
      " in the older records and ", sprintf("%.2f", pairs$ratio_newer), " in the newer ones. ",
      "So the same sea can give a rogue wave in one type and none in the other: in these hours ",
      "the rule finds ", pairs$rogue_older, " in the older records and ", pairs$rogue_newer,
      " in the newer."
    ),
    paste0(
      "**What it does to the counts.** Over the whole record the rule finds ",
      record_type_counts_text(split), ", counting hours with Hs of at least ",
      rogue_wave_rule()$min_hs, " m. Over all these hours ", record_ratio_text(ratios),
      ". A year or a buoy with ",
      "more of the newer type has more rogue waves for that reason alone. Counts of rogue waves ",
      "must not be compared between types, years or buoys without this split. Which type is ",
      "closer to the real sea is not known."
    ),
    paste0(
      "**How the type is known.** Not from the wave heights, which would be a circular argument. ",
      "The newer type reports the peak period (the time between the waves that carry the most ",
      "energy) only at ", length(.wave_record_rules$newer_tp), " fixed values; the older type ",
      "also uses the values in between. A period is \"unclear\" where the two types alternate from ",
      "hour to hour, or where the readings needed to tell them apart are missing. In 2020 up to about ",
      "one reading in ten of a newer period is of the older type."
    )
  )
}

# ---- figure ------------------------------------------------------------------

#' Plot the Ratio Hmax/Hs per Quarter and Type of Wave Record
#'
#' @description
#' One panel per station, one dot per quarter: the median of `Hmax / Hs`,
#' coloured by the type of wave record. The dots fall on two levels.
#'
#' @param ratios Data frame from [record_ratio_by_quarter()].
#' @param palette Name of a palette preset, see [ib_palette_names()].
#' @return plotly object, or `NULL` when there is nothing to draw.
#' @export
#' @family wave-record-type
#' @examples
#' \dontrun{
#' create_plot_record_ratio(record_ratio_by_quarter(analysis_data))
#' }
create_plot_record_ratio <- function(ratios, palette = ib_default_palette()) {
  if (is.null(ratios) || nrow(ratios) == 0L) {
    return(NULL)
  }
  stations <- sort(unique(ratios$station_id))
  y_range <- range(ratios$ratio) + c(-0.05, 0.05)
  x_range <- range(ratios$quarter) + c(-60, 60)
  symbols <- c(older = "circle", newer = "diamond", unclear = "x")
  shown <- intersect(.wave_record_types, ratios$record_type)

  .ib_palette_figure(palette, function(pal) {
    st <- pal$semantic
    cols <- c(older = st$primary, newer = st$secondary, unclear = st$neutral_light)
    panels <- lapply(seq_along(stations), function(i) {
      s <- stations[i]
      p <- plotly::plot_ly()
      for (type in shown) {
        d <- ratios[ratios$station_id == s & ratios$record_type == type, , drop = FALSE]
        # a type the station never had still gets one (empty) trace, so that
        # the legend is complete whatever the first station is
        empty <- nrow(d) == 0L
        p <- plotly::add_trace(
          p, x = if (empty) ratios$quarter[1] else d$quarter,
          y = if (empty) NA_real_ else d$ratio,
          type = "scatter", mode = "markers",
          name = paste(type, "type"), legendgroup = type, showlegend = i == 1L,
          marker = list(symbol = symbols[[type]], size = 9, color = cols[[type]]),
          text = if (empty) "" else paste0(
            "Station: ", s, "<br>Quarter from: ", format(d$quarter, "%Y-%m-%d"),
            "<br>Type of record: ", type, "<br>Median Hmax/Hs: ", sprintf("%.2f", d$ratio),
            "<br>Readings: ", .count(d$n)
          ),
          hoverinfo = "text"
        )
      }
      plotly::layout(p,
        # irishbuoys_layout() styles the first y axis only
        yaxis = list(
          title = list(text = s, font = list(color = st$dark_text)), range = y_range,
          dtick = 0.1, tickformat = ".1f", tickfont = list(color = st$dark_text),
          gridcolor = ib_alpha(st$grid_base, 0.3)
        ),
        xaxis = list(range = as.character(x_range))
      )
    })
    fig <- plotly::subplot(panels, nrows = length(stations), shareX = TRUE, titleY = TRUE) |>
      irishbuoys_layout(
        title = paste0(
          "Median Hmax/Hs per quarter, by type of wave record (",
          format(min(ratios$quarter), "%Y"), " to ", format(max(ratios$quarter), "%Y"), ")"
        )
      )
    # in the layout as well: a dashboard card would shrink the figure otherwise
    fig$height <- fig$x$layout$height <- length(stations) * 130 + 140
    fig
  })
}

# What the figure shows, in words: for readers who cannot see it.
record_ratio_alt_text <- function(ratios) {
  levels <- vapply(c("older", "newer"), function(type) {
    r <- ratios$ratio[ratios$record_type == type]
    if (length(r) == 0L) return("")
    sprintf(
      "the %d dots of the %s type lie between %.2f and %.2f, half of them within %.2f to %.2f",
      length(r), type, min(r), max(r),
      stats::quantile(r, 0.25, names = FALSE), stats::quantile(r, 0.75, names = FALSE)
    )
  }, character(1))
  paste0(
    "Dot plot with one panel per station (", .and(sort(unique(ratios$station_id))),
    ") and one dot per quarter: ", paste(levels[nzchar(levels)], collapse = "; "), "."
  )
}
