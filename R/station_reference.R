#' Station Reference Data: One Home for Positions, Depths and Names
#'
#' @description
#' The positions, water depths and location names of the five real-time buoys
#' (M2-M6) live in ONE committed file, `inst/extdata/station_snapshot.csv`.
#' It is written by `inst/scripts/build_station_snapshot.R` (which calls
#' [write_station_snapshot()]) from live ERDDAP positions and a cited depth
#' source, never typed by hand. Every row carries its fetch date and the URL of
#' each source.
#'
#' Reading the snapshot never touches the network, so storm alerts and
#' forecasts keep working during an ERDDAP outage. [check_station_drift()]
#' compares the snapshot with live ERDDAP and only ever warns.
#'
#' @name station_reference
#' @keywords internal
NULL

# Cut-offs (metres) for the depth categories. The single home for them: the
# category labels are built from these values. A package convention, not a
# published standard: shallow < 100 m <= intermediate < 1000 m <= deep.
station_depth_cutoffs_m <- c(shallow = 100, deep = 1000)

# Stations the package works with, in display order.
station_ids <- c("M2", "M3", "M4", "M5", "M6")

erddap_station_positions_url <- paste0(
  "https://erddap.marine.ie/erddap/tabledap/IWBNetwork.csv",
  "?station_id,CallSign,longitude,latitude&distinct()"
)

ndbc_station_page_url <- function(call_sign) {
  paste0("https://www.ndbc.noaa.gov/station_page.php?station=", call_sign)
}

#' Path of the committed station snapshot
#' @return Character path, or `""` when the file is not installed.
#' @noRd
station_snapshot_path <- function() {
  system.file("extdata", "station_snapshot.csv", package = "irishbuoys")
}

#' Read the committed station snapshot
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
  required <- c("station_id", "location", "lat", "lon", "depth_m", "depth_status",
                "position_source", "depth_source", "location_source", "fetched")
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
  rownames(snap) <- NULL
  snap
}

#' Station Reference Table With Sources
#'
#' @description
#' Returns the committed snapshot of the five real-time stations, including the
#' status of each depth and the source URLs and fetch date of every value.
#' Offline: reads a file shipped with the package.
#'
#' `depth_status` is `"published"` (a source gives the depth at a position
#' within 10 km of the ERDDAP position), `"published_position_differs"` (a
#' source gives a depth, but for a position more than 10 km from the ERDDAP
#' one, so treat it with care) or `"not_published"` (no depth; `depth_m` is
#' `NA`).
#'
#' @return Data frame with columns `station_id`, `location`, `lat`, `lon`,
#'   `depth_m`, `depth_status`, `depth_source_offset_km`, `position_source`,
#'   `depth_source`, `location_source`, `fetched`.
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
#' @param fetched Date of the fetch.
#' @param max_offset_km A depth is `"published_position_differs"` when its
#'   source places the buoy farther than this from the ERDDAP position.
#' @return Data frame, one row per station, ready to write as CSV.
#' @noRd
build_station_snapshot <- function(positions, ndbc, fetched = Sys.Date(),
                                   max_offset_km = 10) {
  rows <- lapply(seq_len(nrow(positions)), function(i) {
    id <- positions$station_id[i]
    page <- ndbc[[id]]
    if (is.null(page)) {
      cli::cli_abort(c("x" = "No depth-source page was given for {.val {id}}."))
    }
    offset <- if (is.na(page$lat) || is.na(page$lon)) {
      NA_real_
    } else {
      haversine_distance(positions$lat[i], positions$lon[i], page$lat, page$lon)
    }
    status <- if (is.na(page$depth_m)) {
      "not_published"
    } else if (is.na(offset)) {
      cli::cli_abort(c(
        "x" = "The depth source for {.val {id}} gives no position, so the depth cannot be placed."
      ))
    } else if (offset > max_offset_km) {
      "published_position_differs"
    } else {
      "published"
    }
    url <- ndbc_station_page_url(positions$call_sign[i])
    data.frame(
      station_id = id,
      location = page$location,
      lat = positions$lat[i],
      lon = positions$lon[i],
      depth_m = page$depth_m,
      depth_status = status,
      depth_source_offset_km = round(offset, 1),
      position_source = erddap_station_positions_url,
      depth_source = url,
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
#' Fetches M2-M6 positions from ERDDAP and each station's depth and location
#' descriptor from its NDBC station page, then writes
#' `inst/extdata/station_snapshot.csv`. Used by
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
  ndbc <- stats::setNames(
    lapply(positions$call_sign, fetch_ndbc_station_page),
    positions$station_id
  )
  snap <- build_station_snapshot(positions, ndbc, fetched = Sys.Date())
  utils::write.csv(snap, path, row.names = FALSE, na = "")
  cli::cli_alert_success("Wrote {nrow(snap)} stations to {.file {path}}")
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
    `Location (source descriptor)` = ref$location,
    Latitude = ref$lat,
    Longitude = ref$lon,
    `Water Depth (m)` = ref$depth_m,
    `Depth category` = cat_label,
    `Depth status` = ref$depth_status,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  by_cat <- vapply(unique(cat_label), function(lab) {
    paste0(lab, ": ", paste(ref$station_id[cat_label == lab], collapse = ", "))
  }, character(1))
  caption <- paste0(
    "Irish Weather Buoy Network stations. Positions are the ERDDAP positions; ",
    "depths and location descriptors come from the NDBC station pages. ",
    "Fetched ", paste(unique(ref$fetched), collapse = ", "), ". ",
    "Depth categories (", paste(by_cat, collapse = "; "), ") use the cut-offs of ",
    "station_depth_category(). A depth marked published_position_differs comes from a ",
    "source that places the buoy more than 10 km from its ERDDAP position."
  )
  list(table = tbl, caption = caption)
}
