#' Station Reference Data: One Home for Positions, Depths and Names
#'
#' @description
#' The positions, water depths and source place names of the five real-time
#' buoys (M2-M6) live in ONE committed file, `inst/extdata/station_snapshot.csv`.
#' It is written by `inst/scripts/build_station_snapshot.R` (which calls
#' [write_station_snapshot()]), never typed by hand. Every row carries its fetch
#' date and the URL of each source:
#'
#' * position: live ERDDAP (the Marine Institute's own server);
#' * `depth_m`: the EMODnet Bathymetry digital terrain model read at that
#'   position (a modelled seabed depth, not a buoy measurement);
#' * NDBC (the US National Data Buoy Center) station page: its own depth,
#'   position and place name, kept as a cross-check.
#'
#' Reading the snapshot never touches the network, so storm alerts and
#' forecasts keep working during an outage. [check_station_drift()] compares
#' the snapshot with live ERDDAP and only ever warns.
#'
#' @name station_reference
#' @keywords internal
NULL

# Cut-offs (metres) for the depth categories. The single home for them: the
# category labels are built from these values. A package convention, not a
# published standard: shallow < 100 m <= intermediate < 1000 m <= deep.
station_depth_cutoffs_m <- c(shallow = 100, deep = 1000)

# When an NDBC depth counts as agreeing with the EMODnet depth: the difference
# is at most the larger of `abs_m` metres and `frac` of the EMODnet depth. A
# package convention (a modelled grid cell versus a published round figure).
station_depth_agreement <- c(abs_m = 10, frac = 0.10)

# An NDBC position farther than this (km) from the ERDDAP position is a
# different position, so its depth is a cross-check only.
station_ndbc_max_offset_km <- 10

# What depth_m means. Stated by EMODnet Bathymetry
# (https://emodnet.ec.europa.eu/en/bathymetry): a gridded digital terrain model
# of about 115 m cells whose depths are referenced to Lowest Astronomical Tide.
station_depth_meaning <- paste0(
  "Depths are modelled seabed depths from the EMODnet Bathymetry digital terrain ",
  "model (a grid of about 115 m cells), in metres below Lowest Astronomical Tide, ",
  "read at each buoy's ERDDAP position; they are not measured by the buoys."
)

# Reference point for the compass area of a station: near the middle of the
# island of Ireland (close to Athlone). A convention for naming, not a position
# of any station.
station_area_reference <- c(lat = 53.4, lon = -8)

# Stations the package works with, in display order.
station_ids <- c("M2", "M3", "M4", "M5", "M6")

erddap_station_positions_url <- paste0(
  "https://erddap.marine.ie/erddap/tabledap/IWBNetwork.csv",
  "?station_id,CallSign,longitude,latitude&distinct()"
)

ndbc_station_page_url <- function(call_sign) {
  paste0("https://www.ndbc.noaa.gov/station_page.php?station=", call_sign)
}

#' URL of the EMODnet depth query for one position
#' @param lat,lon Decimal degrees (west negative).
#' @return Character URL.
#' @noRd
emodnet_depth_url <- function(lat, lon) {
  paste0(
    "https://rest.emodnet-bathymetry.eu/depth_sample?geom=POINT(",
    format(lon, digits = 10, trim = TRUE), "%20", format(lat, digits = 10, trim = TRUE), ")"
  )
}

#' Path of the committed station snapshot
#' @return Character path, or `""` when the file is not installed.
#' @noRd
station_snapshot_path <- function() {
  system.file("extdata", "station_snapshot.csv", package = "irishbuoys")
}

#' Compass Area of a Position, Seen From the Middle of Ireland
#'
#' @description
#' A plain-language area for a station, derived from its position: the 8-point
#' compass sector of the position seen from the middle of the island of Ireland
#' (`station_area_reference`). It stands in for a place name, so it cannot
#' describe a different position from the one used.
#'
#' @param lat,lon Decimal degrees (west negative).
#' @return Character vector such as `"North-west of Ireland"`.
#' @export
#' @examples
#' station_area(c(55, 51.7), c(-10, -6.7))
station_area <- function(lat, lon) {
  compass <- c("North", "North-east", "East", "South-east",
               "South", "South-west", "West", "North-west")
  ref <- station_area_reference
  dx <- (lon - ref[["lon"]]) * cos(ref[["lat"]] * pi / 180)
  dy <- lat - ref[["lat"]]
  bearing <- (atan2(dx, dy) * 180 / pi) %% 360
  idx <- floor(((bearing + 22.5) %% 360) / 45) + 1
  paste(compass[idx], "of Ireland")
}

#' Status of a Depth: EMODnet Against NDBC
#'
#' @description
#' Compares the EMODnet depth with the NDBC depth, and the NDBC position with
#' the ERDDAP position. One value per station:
#'
#' * `"consistent"`: the depths agree and the NDBC position is within 10 km;
#' * `"ndbc_depth_conflicts"`: the depths differ by more than the larger of 10 m
#'   and 10% of the EMODnet depth;
#' * `"ndbc_position_differs"`: the NDBC position is more than 10 km from the
#'   ERDDAP position;
#' * `"ndbc_depth_conflicts_and_position_differs"`: both;
#' * `"ndbc_position_unknown"`: NDBC gives no position, so it cannot be placed;
#' * `"ndbc_depth_not_published"`: NDBC gives no depth;
#' * `"depth_not_available"`: there is no EMODnet depth.
#'
#' @param depth_m EMODnet depth (m).
#' @param depth_ndbc_m NDBC depth (m), `NA` when not published.
#' @param offset_km Distance (km) between the NDBC and ERDDAP positions, `NA`
#'   when NDBC gives none.
#' @return Character vector.
#' @noRd
classify_depth_status <- function(depth_m, depth_ndbc_m, offset_km) {
  tol <- pmax(station_depth_agreement[["abs_m"]], station_depth_agreement[["frac"]] * depth_m)
  conflicts <- abs(depth_m - depth_ndbc_m) > tol
  far <- offset_km > station_ndbc_max_offset_km
  out <- rep("consistent", length(depth_m))
  out[!is.na(conflicts) & conflicts] <- "ndbc_depth_conflicts"
  out[!is.na(far) & far] <- "ndbc_position_differs"
  out[!is.na(conflicts) & conflicts & !is.na(far) & far] <-
    "ndbc_depth_conflicts_and_position_differs"
  out[is.na(offset_km) & out == "consistent"] <- "ndbc_position_unknown"
  out[is.na(depth_ndbc_m)] <- "ndbc_depth_not_published"
  out[is.na(depth_m)] <- "depth_not_available"
  out
}

#' Read the committed station snapshot
#'
#' Adds the columns that follow from the stored numbers, so they have one home:
#' `ndbc_position_offset_km`, `depth_status` and `location` (the compass area).
#'
#' @return Data frame, one row per station, in `station_ids` order.
#' @noRd
read_station_snapshot <- function(path = station_snapshot_path()) {
  if (!nzchar(path) || !file.exists(path)) {
    cli::cli_abort(c(
      "x" = "Station snapshot not found.",
      "i" = "Expected {.file inst/extdata/station_snapshot.csv}.",
      "i" = "Rebuild it with {.file inst/scripts/build_station_snapshot.R}."
    ))
  }
  snap <- utils::read.csv(path, stringsAsFactors = FALSE, na.strings = c("", "NA"))
  required <- c("station_id", "location_ndbc", "lat", "lon", "depth_m", "depth_ndbc_m",
                "ndbc_lat", "ndbc_lon", "position_source", "depth_source",
                "depth_ndbc_source", "location_source", "fetched")
  missing_cols <- setdiff(required, names(snap))
  if (length(missing_cols) > 0) {
    cli::cli_abort(c(
      "x" = "Station snapshot is missing column{?s}: {.val {missing_cols}}.",
      "i" = "Rebuild it with {.file inst/scripts/build_station_snapshot.R}."
    ))
  }
  snap <- snap[match(station_ids, snap$station_id), , drop = FALSE]
  if (anyNA(snap$station_id)) {
    cli::cli_abort(c(
      "x" = "Station snapshot does not cover all of {.val {station_ids}}."
    ))
  }
  snap$ndbc_position_offset_km <- round(
    haversine_distance(snap$lat, snap$lon, snap$ndbc_lat, snap$ndbc_lon), 1
  )
  snap$depth_status <- classify_depth_status(
    snap$depth_m, snap$depth_ndbc_m, snap$ndbc_position_offset_km
  )
  snap$location <- station_area(snap$lat, snap$lon)
  front <- c("station_id", "location", "location_ndbc", "lat", "lon", "depth_m",
             "depth_ndbc_m", "depth_status", "ndbc_position_offset_km")
  snap <- snap[, c(front, setdiff(names(snap), front)), drop = FALSE]
  rownames(snap) <- NULL
  snap
}

#' Station Reference Table With Sources
#'
#' @description
#' Returns the committed snapshot of the five real-time stations, with the
#' source URLs and fetch date of every value. Offline: reads a file shipped with
#' the package.
#'
#' `depth_m` is the EMODnet Bathymetry depth at the ERDDAP position: a modelled
#' seabed depth in metres below Lowest Astronomical Tide, not a measurement by
#' the buoy. `depth_ndbc_m`, `ndbc_lat`, `ndbc_lon` and `location_ndbc` are what
#' the NDBC station page gives, kept as a cross-check. `location` is the
#' compass area from [station_area()] for the ERDDAP position.
#'
#' `depth_status` compares the two depths and positions: `"consistent"`,
#' `"ndbc_depth_conflicts"` (the depths differ by more than the larger of 10 m
#' and 10% of the EMODnet depth), `"ndbc_position_differs"` (the NDBC position is
#' more than 10 km from the ERDDAP one), both of these as
#' `"ndbc_depth_conflicts_and_position_differs"`, `"ndbc_position_unknown"`,
#' `"ndbc_depth_not_published"` or `"depth_not_available"`.
#'
#' @return Data frame with columns `station_id`, `location`, `location_ndbc`,
#'   `lat`, `lon`, `depth_m`, `depth_ndbc_m`, `depth_status`,
#'   `ndbc_position_offset_km`, `ndbc_lat`, `ndbc_lon`, `position_source`,
#'   `depth_source`, `depth_ndbc_source`, `location_source`, `fetched`.
#' @export
#' @examples
#' get_station_reference()[, c("station_id", "lat", "lon", "depth_m", "depth_status")]
get_station_reference <- function() {
  read_station_snapshot()
}

#' Depth Category From Water Depth
#'
#' @description
#' Classifies water depth with stated cut-offs: shallow below 100 m,
#' intermediate from 100 m to below 1000 m, deep from 1000 m. A missing depth
#' is `"Unknown"`, never a guess. The cut-offs are a package convention.
#'
#' @param depth_m Numeric vector of water depths in metres.
#' @return Character vector of category labels.
#' @export
#' @examples
#' station_depth_category(c(72, 155, 3000, NA))
station_depth_category <- function(depth_m) {
  shallow <- station_depth_cutoffs_m[["shallow"]]
  deep <- station_depth_cutoffs_m[["deep"]]
  lab_shallow <- sprintf("Shallow (<%g m)", shallow)
  lab_mid <- sprintf("Intermediate (%g-%g m)", shallow, deep)
  lab_deep <- sprintf("Deep (>=%g m)", deep)
  out <- rep("Unknown", length(depth_m))
  known <- !is.na(depth_m)
  out[known & depth_m < shallow] <- lab_shallow
  out[known & depth_m >= shallow & depth_m < deep] <- lab_mid
  out[known & depth_m >= deep] <- lab_deep
  out
}

#' Parse an ERDDAP Station-Position Response
#'
#' @param text Character: the CSV body of the `distinct()` query (a header row,
#'   a units row, then data rows).
#' @return Data frame `station_id`, `call_sign`, `lon`, `lat` for M2-M6 only.
#' @noRd
parse_erddap_station_positions <- function(text) {
  raw <- utils::read.csv(text = text, stringsAsFactors = FALSE, colClasses = "character")
  needed <- c("station_id", "longitude", "latitude")
  if (!all(needed %in% names(raw))) {
    cli::cli_abort(c(
      "x" = "ERDDAP response lacks column{?s}: {.val {setdiff(needed, names(raw))}}."
    ))
  }
  raw <- raw[raw$station_id %in% station_ids, , drop = FALSE]
  missing_ids <- setdiff(station_ids, raw$station_id)
  if (length(missing_ids) > 0) {
    cli::cli_abort(c(
      "x" = "ERDDAP response has no position for {.val {missing_ids}}."
    ))
  }
  raw <- raw[match(station_ids, raw$station_id), , drop = FALSE]
  is_num <- function(x) grepl("^-?[0-9]+(\\.[0-9]+)?$", x)
  if (!all(is_num(raw$longitude)) || !all(is_num(raw$latitude))) {
    cli::cli_abort(c("x" = "ERDDAP response has a non-numeric position."))
  }
  data.frame(
    station_id = raw$station_id,
    call_sign = if ("CallSign" %in% names(raw)) raw$CallSign else NA_character_,
    lon = as.numeric(raw$longitude),
    lat = as.numeric(raw$latitude),
    stringsAsFactors = FALSE
  )
}

#' Fetch Station Positions From Live ERDDAP
#' @return Data frame as from `parse_erddap_station_positions()`.
#' @noRd
fetch_erddap_station_positions <- function(timeout = 30) {
  resp <- erddap_perform(erddap_station_positions_url, timeout = timeout)
  parse_erddap_station_positions(httr2::resp_body_string(resp))
}

#' Parse an EMODnet Depth Answer
#'
#' The EMODnet Bathymetry `depth_sample` service returns depths as negative
#' numbers (below the datum); `avg` is the mean over the grid cells it used.
#'
#' @param text Character: the JSON body.
#' @return Depth in metres, positive downwards.
#' @noRd
parse_emodnet_depth <- function(text) {
  res <- tryCatch(
    jsonlite::fromJSON(text),
    error = function(e) {
      cli::cli_abort(c(
        "x" = "EMODnet response is not valid JSON.",
        "i" = conditionMessage(e)
      ))
    }
  )
  avg <- res$avg
  if (is.null(avg) || length(avg) != 1L || !is.numeric(avg) || is.na(avg)) {
    cli::cli_abort(c("x" = "EMODnet gave no depth at this position."))
  }
  if (avg >= 0) {
    cli::cli_abort(c(
      "x" = "EMODnet gives {avg} m here, not a seabed depth (land or intertidal)."
    ))
  }
  round(-avg, 1)
}

#' Fetch the EMODnet Depth at One Position
#' @return Depth in metres, positive downwards.
#' @noRd
fetch_emodnet_depth <- function(lat, lon, timeout = 30) {
  resp <- httr2::request(emodnet_depth_url(lat, lon)) |>
    httr2::req_timeout(timeout) |>
    httr2::req_retry(max_tries = 3L) |>
    httr2::req_perform()
  parse_emodnet_depth(httr2::resp_body_string(resp))
}

#' Parse an NDBC Station Page
#'
#' NDBC (the US National Data Buoy Center) lists the Irish buoys, owned by the
#' Irish Department of Transport and maintained by the Marine Institute, with a
#' position descriptor and a water depth.
#'
#' @param html Character: the page HTML (any number of lines).
#' @return List `station_id`, `location`, `depth_m` (`NA` when not published),
#'   `lat`, `lon` (`NA` when absent; decimal degrees, west negative).
#' @noRd
parse_ndbc_station_page <- function(html) {
  page <- paste(html, collapse = "\n")
  title <- regmatches(
    page,
    regexec("<h1>Station\\s+[0-9]+\\s+-\\s+(M[0-9]+)\\s+-\\s+([^<]+?)\\s*</h1>", page, perl = TRUE)
  )[[1]]
  if (length(title) != 3L) {
    cli::cli_abort(c("x" = "Not an NDBC station page: no station heading found."))
  }
  depth <- regmatches(
    page, regexec("Water depth:</b>\\s*([0-9]+(?:\\.[0-9]+)?)\\s*m", page, perl = TRUE)
  )[[1]]
  pos <- regmatches(
    page, regexec("<b>([0-9]+(?:\\.[0-9]+)?) N ([0-9]+(?:\\.[0-9]+)?) W", page, perl = TRUE)
  )[[1]]
  list(
    station_id = title[2],
    location = trimws(title[3]),
    depth_m = if (length(depth) == 2L) as.numeric(depth[2]) else NA_real_,
    lat = if (length(pos) == 3L) as.numeric(pos[2]) else NA_real_,
    lon = if (length(pos) == 3L) -as.numeric(pos[3]) else NA_real_
  )
}

#' Fetch and Parse One NDBC Station Page
#' @noRd
fetch_ndbc_station_page <- function(call_sign, timeout = 30) {
  resp <- httr2::request(ndbc_station_page_url(call_sign)) |>
    httr2::req_timeout(timeout) |>
    httr2::req_retry(max_tries = 3L) |>
    httr2::req_perform()
  parse_ndbc_station_page(httr2::resp_body_string(resp))
}

#' Assemble the Station Snapshot
#'
#' @param positions Data frame from `parse_erddap_station_positions()`.
#' @param ndbc Named list (by station) of results of `parse_ndbc_station_page()`.
#' @param emodnet_depth_m Named numeric vector (by station): EMODnet depth at
#'   the ERDDAP position.
#' @param fetched Date of the fetch.
#' @return Data frame, one row per station, ready to write as CSV. Only fetched
#'   values: what follows from them (offset, status, area) is derived when the
#'   snapshot is read.
#' @noRd
build_station_snapshot <- function(positions, ndbc, emodnet_depth_m, fetched = Sys.Date()) {
  no_depth <- setdiff(positions$station_id, names(emodnet_depth_m)[!is.na(emodnet_depth_m)])
  if (length(no_depth) > 0) {
    cli::cli_abort(c(
      "x" = "No EMODnet depth was given for {.val {no_depth}}.",
      "i" = "The depth is read from EMODnet at the ERDDAP position, so it cannot be left out."
    ))
  }
  rows <- lapply(seq_len(nrow(positions)), function(i) {
    id <- positions$station_id[i]
    page <- ndbc[[id]]
    if (is.null(page)) {
      cli::cli_abort(c("x" = "No NDBC page was given for {.val {id}}."))
    }
    url <- ndbc_station_page_url(positions$call_sign[i])
    data.frame(
      station_id = id,
      location_ndbc = page$location,
      lat = positions$lat[i],
      lon = positions$lon[i],
      depth_m = unname(emodnet_depth_m[[id]]),
      depth_ndbc_m = page$depth_m,
      ndbc_lat = page$lat,
      ndbc_lon = page$lon,
      position_source = erddap_station_positions_url,
      depth_source = emodnet_depth_url(positions$lat[i], positions$lon[i]),
      depth_ndbc_source = url,
      location_source = url,
      fetched = format(as.Date(fetched), "%Y-%m-%d"),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

#' Write the Station Snapshot From Live Sources
#'
#' @description
#' Fetches M2-M6 positions from ERDDAP, the EMODnet depth at each position, and
#' each station's depth, position and place name from its NDBC station page,
#' then writes `inst/extdata/station_snapshot.csv`, and beside it
#' `station_paths.csv`: for every station pair, whether EMODnet elevations sampled
#' along the straight line show land between them. Used by
#' `inst/scripts/build_station_snapshot.R`; run it from a source checkout.
#'
#' @param path Output CSV path.
#' @return The snapshot data frame, invisibly.
#' @export
#' @examples
#' \dontrun{
#' write_station_snapshot("inst/extdata/station_snapshot.csv")
#' }
write_station_snapshot <- function(path = file.path("inst", "extdata", "station_snapshot.csv")) {
  positions <- fetch_erddap_station_positions()
  emodnet <- stats::setNames(
    vapply(seq_len(nrow(positions)), function(i) {
      fetch_emodnet_depth(positions$lat[i], positions$lon[i])
    }, numeric(1)),
    positions$station_id
  )
  ndbc <- stats::setNames(
    lapply(positions$call_sign, fetch_ndbc_station_page),
    positions$station_id
  )
  snap <- build_station_snapshot(positions, ndbc, emodnet, fetched = Sys.Date())
  utils::write.csv(snap, path, row.names = FALSE, na = "")
  cli::cli_alert_success("Wrote {nrow(snap)} stations to {.file {path}}")
  write_station_paths(snap, file.path(dirname(path), "station_paths.csv"))
  invisible(snap)
}

#' Check the Station Snapshot Against Live ERDDAP
#'
#' @description
#' Compares the committed positions with the live ERDDAP positions. Three
#' different outcomes, per station and overall:
#'
#' * `"match"`: the live position is within `tolerance_km` of the snapshot.
#' * `"differs"`: it is farther away. A warning names the stations.
#' * `"could_not_check"`: ERDDAP could not be reached, or did not list the
#'   station. A message says why. This is not a match and not a difference.
#'
#' The check never errors, so it cannot break a storm alert or the pipeline
#' during an outage. Overall result: any `"differs"` outranks
#' `"could_not_check"`, which outranks `"match"`.
#'
#' @param fetch Function returning a data frame with `station_id`, `lat`, `lon`
#'   (default: live ERDDAP). Injectable for tests.
#' @param tolerance_km Largest difference still counted as a match (default 1).
#' @return List with `overall` (one of the three outcomes) and `stations`, a
#'   data frame of `station_id`, `status`, `difference_km`.
#' @export
#' @examples
#' \dontrun{
#' check_station_drift()
#' }
check_station_drift <- function(fetch = fetch_erddap_station_positions,
                                tolerance_km = 1) {
  snap <- read_station_snapshot()
  live <- tryCatch(fetch(), error = function(e) e)

  if (inherits(live, "error")) {
    cli::cli_alert_warning(
      "Could not check station positions against ERDDAP: {conditionMessage(live)}"
    )
    return(list(
      overall = "could_not_check",
      stations = data.frame(
        station_id = snap$station_id,
        status = "could_not_check",
        difference_km = NA_real_,
        stringsAsFactors = FALSE
      )
    ))
  }

  m <- match(snap$station_id, live$station_id)
  diff_km <- ifelse(
    is.na(m), NA_real_,
    haversine_distance(snap$lat, snap$lon, live$lat[m], live$lon[m])
  )
  status <- ifelse(
    is.na(diff_km), "could_not_check",
    ifelse(diff_km > tolerance_km, "differs", "match")
  )
  stations <- data.frame(
    station_id = snap$station_id,
    status = status,
    difference_km = round(diff_km, 2),
    stringsAsFactors = FALSE
  )

  overall <- if (any(status == "differs")) {
    "differs"
  } else if (any(status == "could_not_check")) {
    "could_not_check"
  } else {
    "match"
  }

  if (overall == "differs") {
    bad <- stations[stations$status == "differs", ]
    cli::cli_warn(c(
      "!" = "Station positions in the snapshot differ from live ERDDAP.",
      stats::setNames(
        sprintf("%s: %.1f km (tolerance %g km)", bad$station_id, bad$difference_km, tolerance_km),
        rep("*", nrow(bad))
      ),
      "i" = "Rebuild with {.file inst/scripts/build_station_snapshot.R}."
    ))
  } else if (overall == "could_not_check") {
    missing_ids <- stations$station_id[stations$status == "could_not_check"]
    cli::cli_alert_warning(
      "ERDDAP did not list {.val {missing_ids}}: snapshot not checked for them."
    )
  }

  list(overall = overall, stations = stations)
}

#' Caveat to Show Wherever Depth Is Displayed
#'
#' @description
#' One paragraph, built from the snapshot, saying what the displayed depth is
#' (a modelled seabed depth from EMODnet, below Lowest Astronomical Tide, not a
#' buoy measurement), and, for each station whose NDBC cross-check disagrees,
#' by how much: the NDBC position offset and, for a depth conflict, both depths
#' and the NDBC place name. Numbers come from the data, not from this text.
#'
#' @param ref Data frame from [get_station_reference()].
#' @return Character string.
#' @export
#' @examples
#' station_depth_caveat()
station_depth_caveat <- function(ref = get_station_reference()) {
  parts <- station_depth_meaning
  conflict <- grepl("depth_conflicts", ref$depth_status, fixed = TRUE)
  far <- grepl("position_differs", ref$depth_status, fixed = TRUE)
  if (any(conflict)) {
    c_ref <- ref[conflict, , drop = FALSE]
    parts <- c(parts, paste0(
      "NDBC (the US National Data Buoy Center) publishes a different depth for ",
      paste0(c_ref$station_id, ": ", as.character(c_ref$depth_ndbc_m),
             " m against ", as.character(c_ref$depth_m), " m",
             collapse = "; "),
      ". That depth and its place name (",
      paste0("\"", c_ref$location_ndbc, "\"", collapse = ", "),
      ") may describe a different position of the buoy, so the areas shown here are ",
      "derived from the ERDDAP position, not taken from NDBC."
    ))
  }
  if (any(far)) {
    f_ref <- ref[far, , drop = FALSE]
    parts <- c(parts, paste0(
      "NDBC's own position is more than ", station_ndbc_max_offset_km,
      " km from the ERDDAP position for ",
      paste0(f_ref$station_id, " (", as.character(f_ref$ndbc_position_offset_km),
             " km)", collapse = ", "),
      ", so its depths for these stations are a cross-check only."
    ))
  }
  paste(parts, collapse = " ")
}

#' Station Table and Caption for Display
#'
#' Builds the station table and its caption for the dashboard vignette from the
#' snapshot, so no position, depth or name is typed in a document.
#'
#' @param ref Data frame from [get_station_reference()].
#' @return List with `table` (data frame) and `caption` (character).
#' @noRd
station_display_table <- function(ref = get_station_reference()) {
  cat_label <- station_depth_category(ref$depth_m)
  tbl <- data.frame(
    Station = ref$station_id,
    Area = ref$location,
    Latitude = ref$lat,
    Longitude = ref$lon,
    `Modelled depth (m)` = ref$depth_m,
    `Depth category` = cat_label,
    `NDBC depth (m)` = ref$depth_ndbc_m,
    `NDBC position offset (km)` = ref$ndbc_position_offset_km,
    `Depth check` = ref$depth_status,
    `NDBC place name` = ref$location_ndbc,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  by_cat <- vapply(unique(cat_label), function(lab) {
    paste0(lab, ": ", paste(ref$station_id[cat_label == lab], collapse = ", "))
  }, character(1))
  caption <- paste0(
    "Irish Weather Buoy Network stations. Positions are the ERDDAP positions. ",
    "Fetched ", paste(unique(ref$fetched), collapse = ", "), ". ",
    "Depth categories (", paste(by_cat, collapse = "; "), ") use the cut-offs of ",
    "station_depth_category(). ",
    station_depth_caveat(ref)
  )
  list(table = tbl, caption = caption)
}
