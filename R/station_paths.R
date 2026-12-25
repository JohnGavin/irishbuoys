#' Is There Open Water Between Two Stations?
#'
#' @description
#' Swell travels over water. Ireland lies between some station pairs, so the
#' straight-line distance of such a pair is not a distance the swell can cover and
#' no travel time is given for it. Whether a straight line crosses land is read
#' from data, never typed: `inst/scripts/build_station_snapshot.R` samples the
#' EMODnet Bathymetry digital terrain model along the great-circle line of every
#' station pair and writes the verdict, with the source URL and fetch date, to
#' `inst/extdata/station_paths.csv`.
#'
#' A sample at or above 0 m (EMODnet gives elevations above the datum as
#' positive numbers) is land. Three outcomes per pair, and a failed or doubtful
#' check is never reported as clear:
#'
#' * `"clear"`: every sample is below 0 m, and there are enough of them;
#' * `"land"`: at least one sample is at or above 0 m;
#' * `"unknown"`: the profile could not be fetched, has missing samples or too
#'   few samples, or was fetched for different station positions than the ones
#'   now in the snapshot.
#'
#' @name station_paths
#' @keywords internal
NULL

# Largest gap (km) between samples for a profile to count as a check of the
# whole line. EMODnet profiles are far denser than this; a package convention
# that makes a truncated answer "unknown" instead of "clear".
station_path_max_gap_km <- 5

# Spacing (km) of the waypoints of the line sent to EMODnet. Over this distance
# a straight segment in longitude and latitude differs from the great circle by
# well under a kilometre at these latitudes.
station_path_waypoint_km <- 50

# Swell periods (s) the expected-lag table shows, and the one period used for the
# single expected lag of a station pair (the first). One home: the group
# velocity of each follows from swell_group_velocity().
swell_periods_s <- c(10, 15)
swell_reference_period_s <- swell_periods_s[1]

# Text shown instead of a lag when no lag can be given
lag_text_land <- "no direct path (land between)"
lag_text_unknown <- "unknown (path not checked)"

#' Great-Circle Waypoints Between Two Positions
#'
#' @param lat1,lon1,lat2,lon2 Decimal degrees (west negative).
#' @param spacing_km Largest distance between neighbouring waypoints.
#' @return Data frame `lat`, `lon`, from the first position to the second.
#' @noRd
great_circle_waypoints <- function(lat1, lon1, lat2, lon2,
                                   spacing_km = station_path_waypoint_km) {
  to_vec <- function(lat, lon) {
    la <- lat * pi / 180
    lo <- lon * pi / 180
    c(cos(la) * cos(lo), cos(la) * sin(lo), sin(la))
  }
  a <- to_vec(lat1, lon1)
  b <- to_vec(lat2, lon2)
  omega <- acos(min(1, max(-1, sum(a * b))))
  n <- max(1L, as.integer(ceiling(omega * 6371 / spacing_km)))
  t <- seq(0, 1, length.out = n + 1L)
  if (omega < 1e-9) {
    pts <- t(vapply(t, function(x) a, numeric(3)))
  } else {
    pts <- t(vapply(t, function(x) {
      (sin((1 - x) * omega) * a + sin(x * omega) * b) / sin(omega)
    }, numeric(3)))
  }
  data.frame(
    lat = asin(pts[, 3]) * 180 / pi,
    lon = atan2(pts[, 2], pts[, 1]) * 180 / pi
  )
}

#' URL of the EMODnet Depth Profile Along a Line
#' @param waypoints Data frame `lat`, `lon` from `great_circle_waypoints()`.
#' @return Character URL.
#' @noRd
emodnet_profile_url <- function(waypoints) {
  pts <- paste0(sprintf("%.5f", waypoints$lon), "%20", sprintf("%.5f", waypoints$lat),
                collapse = ",")
  paste0("https://rest.emodnet-bathymetry.eu/depth_profile?geom=LINESTRING(", pts, ")")
}

#' Parse an EMODnet Depth Profile
#'
#' The `depth_profile` service answers with a JSON array of elevations, negative
#' below the datum and positive above it (land); `null` where it has no data.
#'
#' @param text Character: the JSON body.
#' @return Numeric vector, `NA` where the service had no data.
#' @noRd
parse_emodnet_profile <- function(text) {
  res <- tryCatch(
    jsonlite::fromJSON(text),
    error = function(e) {
      cli::cli_abort(c(
        "x" = "EMODnet profile response is not valid JSON.",
        "i" = conditionMessage(e)
      ))
    }
  )
  if (is.list(res) || !(is.numeric(res) || (is.logical(res) && all(is.na(res))))) {
    cli::cli_abort(c("x" = "EMODnet profile response is not a list of elevations."))
  }
  as.numeric(res)
}

#' Fetch the EMODnet Depth Profile Along a Line
#' @param url From `emodnet_profile_url()`.
#' @return Numeric vector as from `parse_emodnet_profile()`.
#' @noRd
fetch_emodnet_profile <- function(url, timeout = 60) {
  resp <- httr2::request(url) |>
    httr2::req_timeout(timeout) |>
    httr2::req_retry(max_tries = 3L) |>
    httr2::req_perform()
  parse_emodnet_profile(httr2::resp_body_string(resp))
}

#' Verdict on a Line From Its Elevation Samples
#'
#' @param z Numeric elevations along the line (negative below the datum).
#' @param distance_km Length of the line.
#' @return List `status` (`"clear"`, `"land"` or `"unknown"`), `n_samples`,
#'   `n_land`, `max_elevation_m`.
#' @noRd
classify_path_elevations <- function(z, distance_km) {
  if (!is.numeric(z)) z <- numeric(0)   # nothing usable was fetched
  n <- length(z)
  n_land <- sum(z >= 0, na.rm = TRUE)
  out <- list(
    status = "unknown", n_samples = n, n_land = n_land,
    max_elevation_m = if (n > 0 && !all(is.na(z))) max(z, na.rm = TRUE) else NA_real_
  )
  if (n_land > 0) {
    out$status <- "land"   # one sample on land is enough, whatever else is missing
  } else if (n > 0 && !anyNA(z) && n >= ceiling(distance_km / station_path_max_gap_km)) {
    out$status <- "clear"
  }
  out
}

# The pairs of stations, in station_ids order
station_pairs <- function() {
  as.data.frame(t(utils::combn(station_ids, 2)), stringsAsFactors = FALSE) |>
    stats::setNames(c("from", "to"))
}

#' Build the Station-Path Table
#'
#' @param positions Data frame `station_id`, `lat`, `lon`.
#' @param fetch Function taking a URL and returning elevations (injectable for
#'   tests; default `fetch_emodnet_profile()`). An error makes the pair
#'   `"unknown"`, never `"clear"`.
#' @param fetched Date of the fetch.
#' @return Data frame, one row per station pair: `from`, `to`, `status`,
#'   `n_samples`, `n_land`, `max_elevation_m`, `source`, `fetched`.
#' @noRd
build_station_paths <- function(positions, fetch = fetch_emodnet_profile,
                                fetched = Sys.Date()) {
  pairs <- station_pairs()
  rows <- lapply(seq_len(nrow(pairs)), function(i) {
    p1 <- positions[positions$station_id == pairs$from[i], ]
    p2 <- positions[positions$station_id == pairs$to[i], ]
    url <- station_path_url(p1, p2)
    dist <- haversine_distance(p1$lat, p1$lon, p2$lat, p2$lon)
    z <- tryCatch(fetch(url), error = function(e) {
      cli::cli_alert_warning("No elevation profile for {pairs$from[i]}-{pairs$to[i]}: {conditionMessage(e)}")
      NULL
    })
    v <- classify_path_elevations(z, dist)
    data.frame(
      from = pairs$from[i], to = pairs$to[i], status = v$status,
      n_samples = v$n_samples, n_land = v$n_land,
      max_elevation_m = v$max_elevation_m,
      source = url, fetched = format(as.Date(fetched), "%Y-%m-%d"),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

# URL of the profile along the line between two station rows
station_path_url <- function(p1, p2) {
  emodnet_profile_url(great_circle_waypoints(p1$lat, p1$lon, p2$lat, p2$lon))
}

#' Path of the committed station-path file
#' @return Character path, or `""` when the file is not installed.
#' @noRd
station_paths_path <- function() {
  system.file("extdata", "station_paths.csv", package = "irishbuoys")
}

#' Read the Committed Station-Path Table, Checked Against the Snapshot
#'
#' Always returns one row per station pair. A pair that is missing from the file,
#' or whose stored source URL is not the one the current snapshot positions give
#' (the positions changed since the file was built), is `"unknown"`. A missing or
#' unreadable file makes every pair `"unknown"` with a warning: it never
#' errors and never reports `"clear"` without data.
#'
#' @param path Path of `station_paths.csv`.
#' @param snapshot Data frame from `read_station_snapshot()`.
#' @return Data frame as from `build_station_paths()`.
#' @noRd
read_station_paths <- function(path = station_paths_path(),
                               snapshot = read_station_snapshot()) {
  pairs <- station_pairs()
  blank <- data.frame(
    from = pairs$from, to = pairs$to, status = "unknown",
    n_samples = NA_integer_, n_land = NA_integer_, max_elevation_m = NA_real_,
    source = NA_character_, fetched = NA_character_,
    stringsAsFactors = FALSE
  )
  stored <- NULL
  if (nzchar(path) && file.exists(path)) {
    stored <- tryCatch(
      utils::read.csv(path, stringsAsFactors = FALSE, na.strings = c("", "NA")),
      error = function(e) NULL
    )
    needed <- c("from", "to", "status", "n_samples", "n_land", "max_elevation_m",
                "source", "fetched")
    if (!is.data.frame(stored) || !all(needed %in% names(stored))) stored <- NULL
  }
  if (is.null(stored)) {
    cli::cli_warn(c(
      "!" = "Station path file is missing or unreadable: no pair is known to be over water.",
      "i" = "Rebuild it with {.file inst/scripts/build_station_snapshot.R}."
    ))
    return(blank)
  }
  for (i in seq_len(nrow(blank))) {
    j <- which(stored$from == blank$from[i] & stored$to == blank$to[i])
    if (length(j) != 1L) next
    p1 <- snapshot[snapshot$station_id == blank$from[i], ]
    p2 <- snapshot[snapshot$station_id == blank$to[i], ]
    current_url <- station_path_url(p1, p2)
    blank[i, c("n_samples", "n_land", "max_elevation_m", "source", "fetched")] <-
      stored[j, c("n_samples", "n_land", "max_elevation_m", "source", "fetched")]
    stored_status <- stored$status[j]
    fresh <- !is.na(stored$source[j]) && identical(stored$source[j], current_url)
    blank$status[i] <- if (fresh && stored_status %in% c("clear", "land")) stored_status else "unknown"
  }
  blank
}

#' Status of the Line Between Two Stations
#' @param paths Data frame from `read_station_paths()`.
#' @param from,to Character vectors of station ids (either order).
#' @return Character vector of `"clear"`, `"land"` or `"unknown"`.
#' @noRd
station_path_status <- function(paths, from, to) {
  vapply(seq_along(from), function(i) {
    j <- which((paths$from == from[i] & paths$to == to[i]) |
                 (paths$from == to[i] & paths$to == from[i]))
    if (length(j) == 1L) paths$status[j] else "unknown"
  }, character(1))
}

#' Write the Station-Path File From Live EMODnet
#'
#' @param snap Data frame from `build_station_snapshot()` (positions).
#' @param path Output CSV path.
#' @return The table, invisibly.
#' @noRd
write_station_paths <- function(snap, path) {
  paths <- build_station_paths(snap)
  utils::write.csv(paths, path, row.names = FALSE, na = "")
  cli::cli_alert_success("Wrote {nrow(paths)} station pairs to {.file {path}}")
  invisible(paths)
}
