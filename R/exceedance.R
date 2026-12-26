#' Exceedance model helpers
#'
#' @description
#' One exceedance model, one home: [p_hmax_exceedance()] (Forristall 1978
#' Weibull wave heights, Rayleigh as a special case). This file holds what the
#' observed-record plots need around it: the record duration, the rogue-wave
#' ratio thresholds and the pre-plot data checks.
#'
#' @name exceedance
#' @keywords internal
NULL

#' Duration of one buoy wave record
#'
#' @description
#' The one named home for the length of an observed wave record: 17.5 minutes
#' (1050 s), the lower bound the Marine Institute uses for the Irish Weather
#' Buoy Network (see [explain_measurement_period()] in `R/wave_science.R`).
#'
#' Source: the comments of `WaveHeight` and `WavePeriod` in the
#' \href{https://erddap.marine.ie/erddap/info/IWBNetwork/index.html}{ERDDAP description}
#' of the dataset ("The sensor measures this for 17.5 minutes"). It gives no
#' length for `Hmax`, and none for each type of wave record; using the same
#' length there is an assumption.
#'
#' The number of waves in a record is `N = duration / mean period`.
#'
#' Callers that evaluate [p_hmax_exceedance()] on observed records pass this as
#' `duration_s`. The 3600 s default of [p_hmax_exceedance()] is for forecast
#' hours only.
#'
#' @return Record duration in seconds (a single number).
#' @export
#' @family storm-alert
#' @examples
#' ib_record_duration_s()
ib_record_duration_s <- function() {
  17.5 * 60
}

# Hmax / Hs lines drawn on the exceedance plot, from the one definition
# (rogue_wave_rule() in R/rogue_waves.R).
ib_rogue_ratio_thresholds <- function() {
  rule <- rogue_wave_rule()
  c(rogue = rule$ratio, extreme = rule$extreme_ratio)
}

# Forristall parameters of the Rayleigh special case.
.ib_rayleigh <- function() {
  list(alpha = 1 / sqrt(2), beta = 2)
}

# P(Hmax > h) and its natural log, numerically stable. Inputs are equal-length
# vectors with hs > 0 and tz > 0 (no NA). `p` is computed as
# -expm1(N * log1p(-p1)); where the single-wave probability p1 underflows to 0,
# N * p1 is used and `log_p` carries the value, so a ratio of 8.1 gives a tiny
# positive p instead of 0.
.ib_hmax_exceed <- function(h, hs, tz, duration_s, alpha, beta) {
  n_waves <- duration_s / tz
  log_p1 <- -(pmax(h, 0) / (alpha * hs))^beta
  p1 <- exp(log_p1)
  p <- -expm1(n_waves * log1p(-p1))
  log_p <- log(p)
  tiny <- p1 == 0
  if (any(tiny)) {
    log_p[tiny] <- log(n_waves[tiny]) + log_p1[tiny]
    p[tiny] <- exp(log_p[tiny])
  }
  data.frame(p = p, log_p = log_p)
}

# Words for the QC flag in a hover label: flag 1 is "good", flag 0 is "not
# checked" (the provider has not run its check, so it is never called good or
# passed), a missing flag is "not available", and any other code is "suspect".
.ib_qc_note <- function(qc_flag) {
  status <- as.character(qc_status(qc_flag))
  ifelse(status %in% c("good", "not checked"), status,
    ifelse(status == "no flag", "not available", "suspect")
  )
}

# Pre-plot data checks and the model output per record.
# `data` needs time, station_id, wave_height, hmax and wave_period; a qc_flag
# column is used when present (0 = unchecked and 1 = good pass; anything else
# is suspect, #114). Returns the cleaned records with ratio, n_waves,
# nlog10_p (-log10 p), suspect and qc_note (QC wording for hover text), plus
# the counts behind the figure caption.
# When the data went through mask_wave_faults(), a masked height is NA but was
# recorded: those readings are counted as left out, apart from the readings
# that really are missing, and the checks on Hmax look at the recorded values.
.ib_exceedance_prep <- function(data, duration_s = ib_record_duration_s()) {
  required <- c("time", "station_id", "wave_height", "hmax", "wave_period")
  if (!is.data.frame(data) || !all(required %in% names(data))) {
    missing_cols <- setdiff(required, names(data))
    cli::cli_abort(c(
      "x" = "{.arg data} must be a data frame with columns {.field {required}}.",
      "i" = "Missing: {.field {missing_cols}}."
    ))
  }
  n_input <- nrow(data)
  raw_hs <- .raw_reading(data, "wave_height")
  raw_hmax <- .raw_reading(data, "hmax")
  raw_tz <- .raw_reading(data, "wave_period")
  not_recorded <- is.na(data$time) | is.na(data$station_id) | is.na(raw_hs) |
    is.na(raw_hmax) | is.na(raw_tz)
  has_na <- not_recorded | is.na(data$wave_height) | is.na(data$hmax) |
    is.na(data$wave_period)
  left_out <- has_na & !not_recorded
  calm <- left_out & (data[["wave_fault_reason"]] %||% rep(NA, n_input)) %in% "hmax_floor"
  recorded <- !not_recorded & raw_hs > 0 & raw_tz > 0
  kept <- data[!has_na, , drop = FALSE]
  computable <- kept$wave_height > 0 & kept$wave_period > 0
  n_not_computable <- sum(!computable)
  kept <- kept[computable, , drop = FALSE]

  checks <- list(
    n_input = as.integer(n_input),
    n_na_dropped = as.integer(sum(not_recorded)),
    n_not_computable = as.integer(n_not_computable),
    n_fault_left_out = as.integer(sum(left_out & !calm)),
    n_calm_left_out = as.integer(sum(calm)),
    # among all recorded readings, left out or not
    n_hmax_lt_hs = as.integer(sum(recorded & raw_hmax < raw_hs)),
    n_ratio_gt_3 = as.integer(sum(
      recorded & raw_hmax > .wave_fault_rules$max_hmax_hs_ratio * raw_hs
    )),
    n_plotted = nrow(kept)
  )

  out <- kept[, required, drop = FALSE]
  out$suspect <- if ("qc_flag" %in% names(kept)) {
    !is.na(kept$qc_flag) & !qc_is_usable(kept$qc_flag)
  } else {
    rep(FALSE, nrow(kept))
  }
  out$qc_note <- if ("qc_flag" %in% names(kept)) {
    .ib_qc_note(kept$qc_flag)
  } else {
    rep("not available", nrow(kept))
  }
  out$ratio <- kept$hmax / kept$wave_height
  out$n_waves <- duration_s / kept$wave_period
  if (nrow(out) > 0L) {
    fit <- .ib_hmax_exceed(
      kept$hmax, kept$wave_height, kept$wave_period, duration_s,
      alpha = 0.681, beta = 2.126
    )
    out$nlog10_p <- -fit$log_p / log(10)
  } else {
    out$nlog10_p <- numeric(0)
  }
  out <- out[order(out$station_id, out$time), , drop = FALSE]
  rownames(out) <- NULL

  # In words, without "<" and ">": plotly reads the text between them as an HTML
  # tag and drops it, numbers included.
  n <- function(x) format(x, big.mark = ",")
  checks$caption <- paste0(
    "Data checks: ", n(checks$n_input), " records read; ",
    n(checks$n_na_dropped), " without a recorded Hs, Hmax or period (NA) and ",
    n(checks$n_not_computable), " with Hs or period of 0 or less are not used. ",
    if (all(c("hmax_raw", "wave_fault") %in% names(data))) {
      paste0(
        n(checks$n_fault_left_out), " are left out as suspected sensor faults and ",
        n(checks$n_calm_left_out), " as Hmax 0 in calm sea. "
      )
    } else {
      "Suspected sensor faults were not looked for and none is left out. "
    },
    "Among all recorded readings, ", n(checks$n_hmax_lt_hs),
    " have Hmax below Hs and ", n(checks$n_ratio_gt_3), " have Hmax/Hs above ",
    .wave_fault_rules$max_hmax_hs_ratio, ". ", n(checks$n_plotted), " records are used."
  )
  list(data = out, checks = checks, caption = checks$caption)
}

# Gust / sustained-wind ratio above which a gust is rogue (the definition used
# by the rogue_gust_events target and the gust-ratio plot).
ib_rogue_gust_threshold <- function() {
  1.5
}

#' How Often Waves and Gusts Pass Their Rogue Limits
#'
#' @param data Data frame with `wave_height`, `hmax`, `wind_speed` and `gust`,
#'   suspect waves masked ([mask_wave_faults()]).
#' @param min_wind_kn Second, stricter base for the gust share: in light wind a
#'   small gust already gives a large ratio.
#' @param periods Table from [read_wave_record_periods()].
#' @return A single string.
#' @noRd
rogue_share_note <- function(data, min_wind_kn = 5, periods = read_wave_record_periods()) {
  rule <- rogue_wave_rule()
  share <- function(hit, base) {
    if (sum(base) == 0L) return("no readings")
    sprintf("%.1f%%", 100 * sum(hit & base) / sum(base))
  }
  seas <- !is.na(data$hmax) & !is.na(data$wave_height) & data$wave_height >= rule$min_hs
  wind <- !is.na(data$gust) & !is.na(data$wind_speed) & data$wind_speed > 0
  gusty <- wind & data$gust > ib_rogue_gust_threshold() * data$wind_speed
  paste0(
    "Rogue waves (", rogue_wave_rule_text(), ") are ",
    share(is_rogue_wave(data$hmax, data$wave_height), seas),
    " of the readings with Hs of at least ", rule$min_hs, " m",
    if (all(c("station_id", "time") %in% names(data)) && any(seas)) {
      paste0(" (by type of wave record: ", record_type_counts_text(rogue_by_record_type(data, periods)), ")")
    },
    ". Gusts above ",
    ib_rogue_gust_threshold(), " times the wind are ", share(gusty, wind),
    " of the readings with wind, and ", share(gusty, wind & data$wind_speed >= min_wind_kn),
    " of those with wind of ", min_wind_kn, " kn or more."
  )
}

#' Usual Range of the Wave and Gust Ratios, From the Record
#'
#' @inheritParams rogue_share_note
#' @return List with `wave` (Hmax/Hs) and `gust` (gust/wind), each the range
#'   that holds the middle 80% of the readings, such as `"1.3 to 1.8"`. `wave`
#'   also gives the median of each type of wave record.
#' @noRd
typical_ratios <- function(data, min_wind_kn = 5, periods = read_wave_record_periods()) {
  middle <- function(x) {
    if (!any(is.finite(x))) return("not known")
    q <- stats::quantile(x[is.finite(x)], c(0.1, 0.9), names = FALSE)
    sprintf("%.1f to %.1f", q[1], q[2])
  }
  seas <- !is.na(data$wave_height) & data$wave_height >= rogue_wave_rule()$min_hs
  wind <- !is.na(data$wind_speed) & data$wind_speed >= min_wind_kn
  by_type <- if (any(seas) && all(c("station_id", "time") %in% names(data))) {
    paste0(" (", record_ratio_text(record_type_ratios(data, periods)), ")")
  }
  list(
    wave = paste0(middle(data$hmax[seas] / data$wave_height[seas]), by_type),
    gust = middle(data$gust[wind] / data$wind_speed[wind])
  )
}
