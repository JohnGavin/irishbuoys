# Tests for R/station_reference.R: one home for station positions, depths and
# names (inst/extdata/station_snapshot.csv, written by
# inst/scripts/build_station_snapshot.R from live ERDDAP, the EMODnet
# bathymetry service and the NDBC station pages).

snapshot_file <- function() {
  # system.file() finds the file in a source checkout (load_all) and in the
  # installed package (R CMD check), where tests/ has no inst/ beside it.
  system.file("extdata", "station_snapshot.csv", package = "irishbuoys")
}

read_snapshot_raw <- function() {
  utils::read.csv(snapshot_file(), stringsAsFactors = FALSE)
}

# ERDDAP `distinct()` response shape: header, a units row, then data rows
erddap_fixture <- paste(
  "station_id,CallSign,longitude,latitude",
  ",,degrees_east,degrees_north",
  "Belmullet-AMETS,Belmullet,-10.14221,54.2659",
  "M1,62090,-11.2,53.1266",
  "M2,62091,-5.4302,53.4836",
  "M3,62092,-10.548261,51.215956",
  "M4,62093,-9.999136,54.999967",
  "M4-Archive,62093,-9.0667,54.6667",
  "M5,62094,-6.704336,51.690425",
  "M6,62095,-15.88135,53.07482",
  sep = "\n"
)

ndbc_fixture <- function(title, depth_line,
                         position_line = "<b>53.469 N 5.418 W (53&#176;28'8\" N 5&#176;25'5\" W)</b><br>") {
  paste0(
    "<div><h1>Station 62091  - ", title, "</h1>\n",
    position_line, "\n",
    depth_line, "\n"
  )
}

# EMODnet depth_sample response: depths are negative (below the datum)
emodnet_fixture <- function(avg) {
  sprintf(paste0(
    '{"min":%s,"max":%s,"avg":%s,"stdev":0.0,"elementarySurfaces":1,',
    '"interpolationType":false,"smoothed":%s,"smoothedOffset":0.05,',
    '"reference":{"organisation_id":366,"identifier":"X","type":"CDI",',
    '"metadata_url":"https://cdi-bathymetry.seadatanet.org/report/edmo/366/X"}}'
  ), avg, avg, avg, avg)
}

# Independent reference values for the five stations. They are NOT read from
# the snapshot: the depths are EMODnet depth_sample answers fetched by curl at
# the ERDDAP positions on 2026-12-25; the statuses and areas follow from the
# rules documented in R/station_reference.R. A snapshot value that is edited
# by hand (or a rule that changes) fails these tests.
reference_depth_m <- c(M2 = 90, M3 = 156, M4 = 117, M5 = 69.6, M6 = 3249)
reference_status <- c(
  M2 = "consistent", M3 = "ndbc_position_differs",
  M4 = "ndbc_depth_conflicts", M5 = "ndbc_position_differs",
  M6 = "ndbc_position_differs"
)
reference_area <- c(
  M2 = "East of Ireland", M3 = "South-west of Ireland",
  M4 = "North-west of Ireland", M5 = "South-east of Ireland",
  M6 = "West of Ireland"
)
reference_ndbc_name <- c(
  M2 = "20 NM East of Lambay", M3 = "30 NM Southwest of Mizen Head",
  M4 = "Donegal Bay", M5 = "South East", M6 = "West Coast"
)

# ---- positions come from the snapshot, which came from ERDDAP ---------------

test_that("snapshot file exists and records fetch date and source URLs", {
  expect_true(file.exists(snapshot_file()))
  snap <- read_snapshot_raw()
  expect_equal(sort(snap$station_id), c("M2", "M3", "M4", "M5", "M6"))
  expect_true(all(c("fetched", "position_source", "depth_source",
                    "depth_ndbc_source", "location_source") %in% names(snap)))
  expect_true(all(grepl("^\\d{4}-\\d{2}-\\d{2}$", snap$fetched)))
  expect_true(all(grepl("^https://erddap\\.marine\\.ie/", snap$position_source)))
  expect_true(all(grepl("^https://", snap$depth_source)))
})

test_that("each depth source URL is the EMODnet query for that station's position", {
  snap <- read_snapshot_raw()
  expect_true(all(grepl("^https://rest\\.emodnet-bathymetry\\.eu/depth_sample\\?geom=POINT",
                        snap$depth_source)))
  for (i in seq_len(nrow(snap))) {
    expect_match(snap$depth_source[i], format(snap$lon[i], digits = 10), fixed = TRUE)
    expect_match(snap$depth_source[i], format(snap$lat[i], digits = 10), fixed = TRUE)
  }
  expect_true(all(grepl("^https://www\\.ndbc\\.noaa\\.gov/", snap$depth_ndbc_source)))
})

test_that("get_station_info positions equal the snapshot positions", {
  snap <- read_snapshot_raw()
  info <- get_station_info()
  m <- match(info$station_id, snap$station_id)
  expect_false(anyNA(m))
  expect_equal(info$lat, snap$lat[m])
  expect_equal(info$lon, snap$lon[m])
})

test_that("get_station_info keeps its columns and order", {
  info <- get_station_info()
  expect_named(info, c("station_id", "location", "lat", "lon", "depth_m", "distance_km"))
  expect_equal(info$station_id, c("M2", "M3", "M4", "M5", "M6"))
})

test_that("M2 lies in the Irish Sea and M4 off the north-west coast", {
  info <- get_station_info()
  m2 <- info[info$station_id == "M2", ]
  m4 <- info[info$station_id == "M4", ]
  # Irish Sea box: between Ireland (about 6.2 W) and Britain, 52.5-54.5 N
  expect_true(m2$lat > 52.5 && m2$lat < 54.5)
  expect_true(m2$lon > -6.2 && m2$lon < -4.5)
  # North-west: north of 54.5 N and west of 9 W
  expect_true(m4$lat > 54.5)
  expect_true(m4$lon < -9)
})

test_that("M5 is off the south-east coast and M3 off the south-west", {
  info <- get_station_info()
  m5 <- info[info$station_id == "M5", ]
  m3 <- info[info$station_id == "M3", ]
  expect_true(m5$lat > 51 && m5$lat < 52.5 && m5$lon > -7.5 && m5$lon < -6)
  expect_true(m3$lat > 50.5 && m3$lat < 52 && m3$lon < -10 && m3$lon > -11.5)
})

test_that("known inter-station distances match independent values", {
  # Independent reference: haversine (R = 6371 km) on the ERDDAP positions,
  # computed in separate code (Python), not with haversine_distance().
  d <- station_distance_matrix()
  expect_equal(d["M2", "M5"], 217.2, tolerance = 0.01)
  expect_equal(d["M3", "M6"], 418.4, tolerance = 0.01)
  expect_equal(d["M4", "M6"], 439.5, tolerance = 0.01)
  expect_equal(d["M2", "M4"], 341.3, tolerance = 0.01)
  expect_equal(d["M2", "M6"], 696, tolerance = 0.01)
  expect_equal(d["M5", "M6"], 641, tolerance = 0.01)
})

# ---- offline safety ---------------------------------------------------------

test_that("get_station_info makes no network request", {
  httr2::local_mocked_responses(function(req) {
    stop("network must not be used by get_station_info()")
  })
  expect_no_error(info <- get_station_info())
  expect_equal(nrow(info), 5L)
})

# ---- forecast requests use the right coordinates per station ---------------

query_of <- function(req) httr2::url_parse(req$url)$query

test_that("wind forecast requests carry each station's own coordinates", {
  seen <- list()
  httr2::local_mocked_responses(function(req) {
    q <- query_of(req)
    seen[[length(seen) + 1L]] <<- c(lat = as.numeric(q$latitude), lon = as.numeric(q$longitude))
    httr2::response_json(body = list(hourly = list(
      time = list("2026-12-25T00:00"),
      wind_speed_10m = list(10), wind_gusts_10m = list(15)
    )))
  })
  info <- get_station_info()
  res <- suppressMessages(fetch_all_forecasts(station_info = info, forecast_days = 1))
  got <- do.call(rbind, seen)
  # URL serialisation keeps about 6 significant digits, hence the tolerance
  snap <- read_snapshot_raw()
  m <- match(res$station_id, snap$station_id)
  expect_equal(nrow(got), nrow(info))
  expect_equal(unname(got[, "lat"]), snap$lat[m], tolerance = 1e-5)
  expect_equal(unname(got[, "lon"]), snap$lon[m], tolerance = 1e-5)
  expect_equal(res$station_id, info$station_id)
  # M2 is in the Irish Sea, not at the old south-west position
  m2 <- got[res$station_id == "M2", ]
  expect_gt(m2[["lat"]], 53)
  expect_gt(m2[["lon"]], -6.2)
})

test_that("marine forecast requests carry each station's own coordinates", {
  seen <- list()
  httr2::local_mocked_responses(function(req) {
    q <- query_of(req)
    seen[[length(seen) + 1L]] <<- c(lat = as.numeric(q$latitude), lon = as.numeric(q$longitude))
    httr2::response_json(body = list(hourly = list(
      time = list("2026-12-25T00:00"), wave_height = list(2),
      wave_period = list(8), wind_wave_height = list(1), swell_wave_height = list(1)
    )))
  })
  info <- get_station_info()
  res <- suppressMessages(fetch_all_marine_forecasts(station_info = info, forecast_days = 1))
  got <- do.call(rbind, seen)
  snap <- read_snapshot_raw()
  m <- match(res$station_id, snap$station_id)
  expect_equal(nrow(got), 5L)
  expect_equal(unname(got[, "lat"]), snap$lat[m], tolerance = 1e-5)
  expect_equal(unname(got[, "lon"]), snap$lon[m], tolerance = 1e-5)
  # M4 is off the north-west coast, not the old south-east position
  expect_gt(got[res$station_id == "M4", "lat"], 54.5)
})

# ---- depths: EMODnet at the ERDDAP position, NDBC as a cross-check ----------

test_that("depth_m is the EMODnet depth at the ERDDAP position, not the NDBC depth", {
  ref <- get_station_reference()
  got <- stats::setNames(ref$depth_m, ref$station_id)
  for (id in names(reference_depth_m)) {
    expect_equal(unname(got[[id]]), unname(reference_depth_m[[id]]),
                 tolerance = 1 / reference_depth_m[[id]], label = paste("depth", id))
    expect_true(abs(got[[id]] - reference_depth_m[[id]]) <= 1, label = paste("within 1 m", id))
  }
  # the NDBC depth is kept beside it, as a different column
  expect_equal(ref$depth_ndbc_m[ref$station_id == "M4"], 72)
  expect_false(isTRUE(all.equal(ref$depth_m[ref$station_id == "M4"], 72)))
})

test_that("depth status follows depth agreement and position offset, per station", {
  ref <- get_station_reference()
  got <- stats::setNames(ref$depth_status, ref$station_id)
  expect_equal(got[names(reference_status)], reference_status)
  # M4: the NDBC position is where ERDDAP puts the buoy, but its depth is not
  # the depth there, so it is flagged as conflicting
  m4 <- ref[ref$station_id == "M4", ]
  expect_lt(m4$ndbc_position_offset_km, 1)
  expect_equal(m4$depth_status, "ndbc_depth_conflicts")
})

test_that("stored depth_status is recomputed from the stored numbers", {
  ref <- get_station_reference()
  expect_equal(
    ref$depth_status,
    classify_depth_status(ref$depth_m, ref$depth_ndbc_m, ref$ndbc_position_offset_km)
  )
  # offsets are recomputed from the stored NDBC position, not stored
  expect_equal(
    ref$ndbc_position_offset_km,
    round(haversine_distance(ref$lat, ref$lon, ref$ndbc_lat, ref$ndbc_lon), 1)
  )
})

test_that("classify_depth_status covers every outcome", {
  s <- classify_depth_status(
    depth_m =        c(90, 117,  156, 100, 100, NA, 117, 1000, 1000,  20,   20),
    depth_ndbc_m =   c(95,  72,  155, 100,  NA, 100, 72, 1100, 1101,  29.9, 30.1),
    offset_km =      c(1.8, 0.1, 18,   NA,   1,   1, 20,    1,    1,   1,    1)
  )
  expect_equal(s, c(
    "consistent", "ndbc_depth_conflicts", "ndbc_position_differs",
    "ndbc_position_unknown", "ndbc_depth_not_published", "depth_not_available",
    "ndbc_depth_conflicts_and_position_differs",
    "consistent", "ndbc_depth_conflicts", "consistent", "ndbc_depth_conflicts"
  ))
})

test_that("depth categories use the stated cut-offs", {
  expect_equal(
    station_depth_category(c(50, 99.9, 100, 999.9, 1000, 3000, NA)),
    c("Shallow (<100 m)", "Shallow (<100 m)", "Intermediate (100-1000 m)",
      "Intermediate (100-1000 m)", "Deep (>=1000 m)", "Deep (>=1000 m)", "Unknown")
  )
})

test_that("station depth categories follow the EMODnet depths", {
  ref <- get_station_reference()
  cat_by <- stats::setNames(station_depth_category(ref$depth_m), ref$station_id)
  expect_equal(unname(cat_by[c("M2", "M3", "M4", "M5", "M6")]), c(
    "Shallow (<100 m)", "Intermediate (100-1000 m)", "Intermediate (100-1000 m)",
    "Shallow (<100 m)", "Deep (>=1000 m)"
  ))
})

test_that("every station has a positive numeric depth", {
  ref <- get_station_reference()
  expect_type(ref$depth_m, "double")
  expect_false(anyNA(ref$depth_m))
  expect_true(all(ref$depth_m > 0))
})

# ---- names: areas follow from the position; NDBC names are kept apart -------

test_that("station_area gives the compass sector of a position seen from Ireland", {
  expect_equal(
    station_area(lat = c(55, 51, 53.4, 53.4, 54.5, 52, 52, 54.5),
                 lon = c(-8, -8, -5, -12, -5, -5, -11, -11)),
    c("North of Ireland", "South of Ireland", "East of Ireland", "West of Ireland",
      "North-east of Ireland", "South-east of Ireland", "South-west of Ireland",
      "North-west of Ireland")
  )
})

test_that("station areas match the independent reference", {
  info <- get_station_info()
  loc <- stats::setNames(info$location, info$station_id)
  expect_equal(loc[names(reference_area)], reference_area)
  # an area is never the source's place name
  expect_false(any(loc %in% reference_ndbc_name))
})

test_that("a station's area changes when its position changes", {
  ref <- get_station_reference()
  moved <- ref
  moved$lon[moved$station_id == "M6"] <- -5   # M6 moved to the Irish Sea
  expect_equal(station_area(moved$lat, moved$lon)[moved$station_id == "M6"],
               "East of Ireland")
})

test_that("NDBC place names are kept as the source gave them, in their own column", {
  ref <- get_station_reference()
  got <- stats::setNames(ref$location_ndbc, ref$station_id)
  expect_equal(got[names(reference_ndbc_name)], reference_ndbc_name)
})

# ---- the caveat shown wherever depth is displayed ---------------------------

test_that("the depth caveat states what the depth is and names every flagged station", {
  txt <- station_depth_caveat()
  expect_match(txt, "EMODnet", fixed = TRUE)
  expect_match(txt, "Lowest Astronomical Tide", fixed = TRUE)
  expect_match(txt, "not measured by the buoys", fixed = TRUE)
  ref <- get_station_reference()
  # offsets and depths in the text come from the data
  m4 <- ref[ref$station_id == "M4", ]
  expect_match(txt, paste0("M4: ", m4$depth_ndbc_m, " m against ", m4$depth_m, " m"), fixed = TRUE)
  expect_match(txt, "Donegal Bay", fixed = TRUE)
  for (id in c("M3", "M5", "M6")) {
    off <- ref$ndbc_position_offset_km[ref$station_id == id]
    expect_match(txt, paste0(id, " (", off, " km"), fixed = TRUE)
  }
  expect_false(grepl("M2 (", txt, fixed = TRUE))
})

test_that("the depth caveat changes with the data (it is not typed)", {
  ref <- get_station_reference()
  ref$ndbc_lat[ref$station_id == "M2"] <- ref$lat[ref$station_id == "M2"] + 1
  ref$ndbc_position_offset_km <- round(
    haversine_distance(ref$lat, ref$lon, ref$ndbc_lat, ref$ndbc_lon), 1)
  ref$depth_status <- classify_depth_status(
    ref$depth_m, ref$depth_ndbc_m, ref$ndbc_position_offset_km)
  expect_match(station_depth_caveat(ref), "M2 (111", fixed = TRUE)
  clean <- ref
  clean$ndbc_lat <- clean$lat
  clean$ndbc_lon <- clean$lon
  clean$depth_ndbc_m <- clean$depth_m
  clean$ndbc_position_offset_km <- 0
  clean$depth_status <- "consistent"
  expect_false(grepl("M2 (", station_depth_caveat(clean), fixed = TRUE))
})

test_that("the dashboard table and caption show depth source, datum, offsets and conflicts", {
  out <- station_display_table()
  ref <- get_station_reference()
  expect_equal(out$table$Station, ref$station_id)
  expect_equal(out$table$Area, ref$location)
  expect_equal(out$table$Latitude, ref$lat)
  expect_equal(out$table$`Modelled depth (m)`, ref$depth_m)
  expect_equal(out$table$`NDBC depth (m)`, ref$depth_ndbc_m)
  expect_equal(out$table$`Depth category`, station_depth_category(ref$depth_m))
  expect_equal(out$table$`Depth check`, ref$depth_status)
  expect_equal(out$table$`NDBC place name`, ref$location_ndbc)
  expect_match(out$caption, ref$fetched[1], fixed = TRUE)
  expect_match(out$caption, station_depth_caveat(ref), fixed = TRUE)
})

test_that("documents that display depth carry the caveat from its one home", {
  root <- testthat::test_path("..", "..")
  skip_if_not(dir.exists(file.path(root, "vignettes")), "source tree not available")
  wave <- paste(readLines(file.path(root, "vignettes", "wave_analysis.qmd"), warn = FALSE),
                collapse = "\n")
  dash <- paste(readLines(file.path(root, "vignettes", "dashboard_static.qmd"), warn = FALSE),
                collapse = "\n")
  expect_match(wave, "station_depth_note", fixed = TRUE)
  expect_match(dash, "dash_vignette_station_caption", fixed = TRUE)
})

# ---- snapshot builder pieces (offline fixtures) -----------------------------

test_that("ERDDAP positions are parsed for M2-M6 only, units row dropped", {
  pos <- parse_erddap_station_positions(erddap_fixture)
  expect_equal(pos$station_id, c("M2", "M3", "M4", "M5", "M6"))
  expect_equal(pos$lat[pos$station_id == "M2"], 53.4836)
  expect_equal(pos$lon[pos$station_id == "M4"], -9.999136)
  expect_equal(pos$call_sign, c("62091", "62092", "62093", "62094", "62095"))
  expect_false("M4-Archive" %in% pos$station_id)
})

test_that("ERDDAP parser refuses a response that lacks a station", {
  bad <- sub("M6,62095,-15.88135,53.07482", "", erddap_fixture, fixed = TRUE)
  expect_error(parse_erddap_station_positions(bad), "M6")
})

test_that("EMODnet response is parsed to a positive depth in metres", {
  expect_equal(parse_emodnet_depth(emodnet_fixture(-116.6)), 116.6)
  expect_equal(parse_emodnet_depth(emodnet_fixture(-3249.4)), 3249.4)
})

test_that("EMODnet parser refuses land, no data and malformed answers", {
  expect_error(parse_emodnet_depth(emodnet_fixture(12.5)), "not a seabed depth")
  expect_error(parse_emodnet_depth('{"avg":null}'), "no depth")
  expect_error(parse_emodnet_depth("<html>not json</html>"), "EMODnet")
})

test_that("EMODnet depth URL carries the station position", {
  url <- emodnet_depth_url(54.999967, -9.999136)
  expect_match(url, "^https://rest\\.emodnet-bathymetry\\.eu/depth_sample\\?geom=POINT")
  expect_match(url, "-9.999136", fixed = TRUE)
  expect_match(url, "54.999967", fixed = TRUE)
})

test_that("fetch_emodnet_depth reads the depth through the HTTP layer", {
  seen <- NULL
  httr2::local_mocked_responses(function(req) {
    seen <<- req$url
    httr2::response(status_code = 200,
                    headers = list(`Content-Type` = "application/json"),
                    body = charToRaw(emodnet_fixture(-90)))
  })
  expect_equal(fetch_emodnet_depth(53.4836, -5.4302), 90)
  expect_match(seen, "emodnet-bathymetry", fixed = TRUE)
})

test_that("NDBC page parser reads descriptor, position and depth", {
  page <- ndbc_fixture("M2 - 20 NM East of Lambay", "<b>Water depth:</b> 95 m<br>")
  res <- parse_ndbc_station_page(page)
  expect_equal(res$location, "20 NM East of Lambay")
  expect_equal(res$depth_m, 95)
  expect_equal(res$lat, 53.469)
  expect_equal(res$lon, -5.418)
  page2 <- ndbc_fixture("M6 - West Coast", "<b>Water depth:</b> 3000.1 m<br>")
  expect_equal(parse_ndbc_station_page(page2)$depth_m, 3000.1)
})

test_that("NDBC page parser returns NA depth when none is published", {
  page <- ndbc_fixture("M3 - Somewhere", "<b>Water depth:</b> <br>")
  res <- parse_ndbc_station_page(page)
  expect_true(is.na(res$depth_m))
  expect_equal(res$location, "Somewhere")
  page2 <- ndbc_fixture("M3 - Somewhere", "")
  expect_true(is.na(parse_ndbc_station_page(page2)$depth_m))
})

test_that("NDBC page parser errors on a page that is not a station page", {
  expect_error(parse_ndbc_station_page("<html>not found</html>"),
               "not an NDBC station page", ignore.case = TRUE)
})

test_that("build_station_snapshot uses EMODnet for depth_m and keeps the NDBC values", {
  pos <- parse_erddap_station_positions(erddap_fixture)
  ndbc <- list(
    M2 = list(location = "20 NM East of Lambay", depth_m = 95, lat = 53.469, lon = -5.418),
    M3 = list(location = "30 NM Southwest of Mizen Head", depth_m = 155, lat = 51.130, lon = -10.330),
    M4 = list(location = "Donegal Bay", depth_m = 72, lat = 55.0, lon = -10.0),
    M5 = list(location = "South East", depth_m = NA_real_, lat = 51.41, lon = -6.42),
    M6 = list(location = "West Coast", depth_m = 3000.1, lat = 53.04, lon = -15.53)
  )
  emodnet <- c(M2 = 89.9, M3 = 156, M4 = 116.6, M5 = 69.6, M6 = 3249.4)
  snap <- build_station_snapshot(pos, ndbc, emodnet, fetched = as.Date("2026-12-25"))
  expect_equal(snap$station_id, c("M2", "M3", "M4", "M5", "M6"))
  expect_equal(snap$fetched, rep("2026-12-25", 5))
  expect_equal(snap$depth_m, unname(emodnet))
  expect_equal(snap$depth_ndbc_m, c(95, 155, 72, NA, 3000.1))
  expect_equal(snap$location_ndbc[snap$station_id == "M4"], "Donegal Bay")
  expect_equal(snap$ndbc_lat[snap$station_id == "M3"], 51.13)
  expect_false("depth_status" %in% names(snap))   # derived at read time
  expect_match(snap$depth_source[snap$station_id == "M4"], "-9.999136", fixed = TRUE)
  expect_match(snap$depth_ndbc_source[snap$station_id == "M4"], "62093", fixed = TRUE)
})

test_that("build_station_snapshot refuses a missing EMODnet depth", {
  pos <- parse_erddap_station_positions(erddap_fixture)
  ndbc <- stats::setNames(
    rep(list(list(location = "x", depth_m = 1, lat = 1, lon = 1)), 5), pos$station_id)
  expect_error(
    build_station_snapshot(pos, ndbc, c(M2 = 1, M3 = 1, M4 = 1, M5 = 1)),
    "EMODnet"
  )
})

# ---- drift check: match / differs / could not check ------------------------

live_same <- function() {
  snap <- read_snapshot_raw()
  data.frame(station_id = snap$station_id, lat = snap$lat, lon = snap$lon)
}

test_that("drift check reports match when live positions equal the snapshot", {
  res <- check_station_drift(fetch = live_same)
  expect_equal(res$overall, "match")
  expect_true(all(res$stations$status == "match"))
})

test_that("drift check reports differs, and warns, when a position moved", {
  moved <- function() {
    d <- live_same()
    d$lat[d$station_id == "M2"] <- d$lat[d$station_id == "M2"] + 0.5
    d
  }
  expect_warning(res <- check_station_drift(fetch = moved), "M2")
  expect_equal(res$overall, "differs")
  expect_equal(res$stations$status[res$stations$station_id == "M2"], "differs")
  expect_equal(res$stations$status[res$stations$station_id == "M3"], "match")
})

test_that("drift check reports could_not_check, without error, when ERDDAP is down", {
  down <- function() stop("simulated ERDDAP outage")
  expect_no_error(res <- suppressMessages(check_station_drift(fetch = down)))
  expect_equal(res$overall, "could_not_check")
  expect_true(all(res$stations$status == "could_not_check"))
  expect_message(check_station_drift(fetch = down), "outage")
})

test_that("a station absent from the live answer is could_not_check, not match", {
  partial <- function() live_same()[live_same()$station_id != "M6", ]
  res <- suppressMessages(check_station_drift(fetch = partial))
  expect_equal(res$stations$status[res$stations$station_id == "M6"], "could_not_check")
  expect_equal(res$overall, "could_not_check")
})

test_that("a drift beyond tolerance outranks a missing station", {
  mixed <- function() {
    d <- live_same()
    d$lon[d$station_id == "M5"] <- d$lon[d$station_id == "M5"] + 1
    d[d$station_id != "M6", ]
  }
  expect_warning(res <- suppressMessages(check_station_drift(fetch = mixed)), "M5")
  expect_equal(res$overall, "differs")
})

test_that("a small difference inside the tolerance still matches", {
  tiny <- function() {
    d <- live_same()
    d$lat <- d$lat + 0.001   # about 0.1 km
    d
  }
  res <- check_station_drift(fetch = tiny, tolerance_km = 1)
  expect_equal(res$overall, "match")
})

test_that("the real storm-alert path makes no request to a snapshot source", {
  # Run send_storm_alert() (dry run) with every request mocked. Open-Meteo and
  # Met Eireann answer; ERDDAP, EMODnet and NDBC would be an outage. If the
  # alert path ever needs the live position/depth sources, the hosts below
  # show up and this fails.
  skip_if_not_installed("blastula")
  hosts <- character()
  httr2::local_mocked_responses(function(req) {
    host <- httr2::url_parse(req$url)$hostname
    hosts <<- c(hosts, host)
    if (host == "api.open-meteo.com") {
      return(httr2::response_json(body = list(hourly = list(
        time = list("2026-12-25T00:00", "2026-12-25T01:00"),
        wind_speed_10m = list(45, 46), wind_gusts_10m = list(60, 62)
      ))))
    }
    if (host == "www.met.ie") {
      return(httr2::response(status_code = 200, body = charToRaw("<x>Gale warning</x>")))
    }
    stop("simulated outage of ", host)
  })
  res <- suppressMessages(send_storm_alert(threshold_knots = 41, dry_run = TRUE))
  expect_equal(res$status, "preview")
  expect_setequal(res$stations_affected, c("M2", "M3", "M4", "M5", "M6"))
  expect_false(any(grepl("erddap|emodnet|ndbc", hosts)))
  expect_true(all(hosts %in% c("api.open-meteo.com", "www.met.ie")))
  # the preview names areas a lay reader can follow, not the source's place names
  html <- paste(readLines(res$preview_file, warn = FALSE), collapse = "\n")
  expect_match(html, "East of Ireland", fixed = TRUE)
  expect_match(html, "North-west of Ireland", fixed = TRUE)
  expect_false(grepl("Donegal Bay", html, fixed = TRUE))
  expect_false(grepl("Southwest of Mizen Head", html, fixed = TRUE))
})

test_that("the drift check survives an outage of the live position source", {
  httr2::local_mocked_responses(function(req) stop("outage"))
  res <- suppressMessages(check_station_drift())
  expect_equal(res$overall, "could_not_check")
  expect_no_error(get_station_info())
})

# ---- one-home guard ---------------------------------------------------------

# Files that may not carry a station value typed by hand. Allow-list (reason
# each): vignettes/data/*.json are generated API output, not sources.
find_literals <- function(files, patterns) {
  hits <- character()
  for (f in files) {
    lines <- readLines(f, warn = FALSE)
    for (p in patterns) {
      idx <- grep(p, lines, perl = TRUE)
      if (length(idx) > 0) hits <- c(hits, paste0(basename(f), ":", idx, " [", p, "]"))
    }
  }
  hits
}

test_that("the literal scan can fail (positive control)", {
  tmp <- withr::local_tempfile(fileext = ".R")
  writeLines('lat = c(51.22, 51.22, 51.69, 51.69, 53.07)', tmp)
  expect_length(find_literals(tmp, "51\\.22, 51\\.22"), 1L)
  writeLines('x <- 1', tmp)
  expect_length(find_literals(tmp, "51\\.22, 51\\.22"), 0L)
})

test_that("no station position, depth or old name is typed outside the snapshot", {
  root <- testthat::test_path("..", "..")
  skip_if_not(dir.exists(file.path(root, "vignettes")), "source tree not available")
  files <- c(
    list.files(file.path(root, "R"), pattern = "\\.R$", full.names = TRUE, recursive = TRUE),
    list.files(file.path(root, "vignettes"), pattern = "\\.qmd$", full.names = TRUE),
    list.files(file.path(root, "inst", "articles"), pattern = "\\.qmd$", full.names = TRUE),
    file.path(root, "README.qmd")
  )
  # data_dictionary.R states the coarse latitude/longitude range of the whole
  # database (incl. retired stations); it is documentation of the column, not
  # a station position.
  files <- files[basename(files) != "data_dictionary.R"]
  snap <- read_snapshot_raw()
  fmt <- function(x) format(x, digits = 15, drop0trailing = TRUE)
  values <- unique(c(fmt(snap$lat), fmt(snap$lon)))
  values <- gsub(".", "\\.", values, fixed = TRUE)
  old <- c("51\\.22, 51\\.22", "Southwest Ireland", "Southeast Ireland",
           "Northwest Atlantic", "320 ?km", "3000 ?m depth")
  expect_equal(find_literals(files, c(paste0("(?<![0-9.])", values, "(?![0-9])"), old)),
               character())
})

# Typed distances and lags: a distance (km) or a lag (h) beside a station id in
# a table row, or a number of km in prose, is a second copy of a value that
# station_distance_matrix() computes. Speeds (km/h) are model constants, not
# distances, and are not matched.
typed_distance_patterns <- c(
  "^\\s*\\|\\s*M[2-6]\\s*\\|\\s*[0-9][0-9.,]*\\s*\\|",     # | M5 | 200 | ...
  "\\|\\s*[0-9]+(\\.[0-9]+)?\\s*h\\s*\\|",                # | 3.6 h | 2.4 h |
  "(?<![0-9.])[0-9][0-9,.]*\\s?km(?!/h)",                  # 320 km, 420km
  "[0-9]+\\s?(-|to)\\s?[0-9]+ hours? (later|after|before)"   # peaks 6-12 hours later
)

test_that("the typed-distance scan can fail (positive controls)", {
  tmp <- withr::local_tempfile(fileext = ".qmd")
  writeLines(c("| M5 | 200 | 3.6 h | 2.4 h |", "far away, 320 km offshore",
               "swell at 56 km/h", "| Target | Distance (km) |",
               "M3 and M4 peaked 6-12 hours later"), tmp)
  hits <- find_literals(tmp, typed_distance_patterns)
  # line 1 by the row and lag patterns, line 2 by the km pattern, line 5 by the hours pattern
  expect_length(hits, 4L)
  expect_true(any(grepl(":1 ", hits)))
  expect_true(any(grepl(":2 ", hits)))
  expect_false(any(grepl(":3 ", hits)))   # km/h is not a distance
  expect_false(any(grepl(":4 ", hits)))   # a header is not a typed value
  expect_true(any(grepl(":5 ", hits)))
})

test_that("no station distance or lag is typed in a document", {
  root <- testthat::test_path("..", "..")
  skip_if_not(dir.exists(file.path(root, "vignettes")), "source tree not available")
  files <- c(
    list.files(file.path(root, "vignettes"), pattern = "\\.qmd$", full.names = TRUE),
    list.files(file.path(root, "inst", "articles"), pattern = "\\.qmd$", full.names = TRUE),
    file.path(root, "README.qmd")
  )
  expect_equal(find_literals(files, typed_distance_patterns), character())
})

# A paths table for tests: M6-M2 and M6-M5 cross land, M6-M3 is clear, M6-M4 is unknown
fake_paths <- function() {
  pr <- station_pairs()
  pr$status <- "clear"
  pr$status[pr$from == "M6" | pr$to == "M6"] <- "clear"
  pr$status[(pr$from == "M2" & pr$to == "M6") | (pr$from == "M5" & pr$to == "M6")] <- "land"
  pr$status[pr$from == "M4" & pr$to == "M6"] <- "unknown"
  pr$fetched <- "2026-12-25"
  pr
}

test_that("station pairs are listed once each, in station order", {
  pr <- station_pairs()
  expect_equal(nrow(pr), 10L)
  expect_equal(pr$from[1], "M2")
  expect_equal(pr$to[1], "M3")
  expect_false(any(pr$from == pr$to))
})

test_that("the expected-lag table is computed from the station distances", {
  d <- station_distance_matrix()
  paths <- data.frame(from = c("M2", "M3", "M4", "M5"), to = "M6",
                      status = "clear", stringsAsFactors = FALSE)
  tab <- expected_lag_table(d, from = "M6", periods_s = c(10, 15), paths = paths)
  # order follows the distances, nearest first
  expect_equal(tab$Target, names(sort(d["M6", c("M2", "M3", "M4", "M5")])))
  expect_equal(tab$`Straight-line distance (km)`,
               round(unname(sort(d["M6", c("M2", "M3", "M4", "M5")])), 0))
  # lag = distance / (deep-water group velocity g*T/(4*pi), converted to km/h)
  vg_kmh <- function(T) 9.80665 * T / (4 * pi) * 3.6
  dist <- unname(sort(d["M6", c("M2", "M3", "M4", "M5")]))
  expect_equal(tab$`Lag (T=10 s, h)`, sprintf("%.1f", dist / vg_kmh(10)))
  expect_equal(tab$`Lag (T=15 s, h)`, sprintf("%.1f", dist / vg_kmh(15)))
  # independent spot check, by hand: T = 10 s gives v_g = 7.80 m/s = 28.1 km/h,
  # so a station 421.2 km away is 421.2 / 28.1 = 15.0 h away; T = 15 s gives 42.1 km/h, 10.0 h
  expect_equal(unname(expected_lag_values(421.2, "clear", c(10, 15))[1, ]),
               c(15.0, 10.0), tolerance = 0.01)
  # the sentence beside the table states the same speeds, from the same function
  note <- expected_lag_note(c(10, 15))
  expect_match(note, "T = 10 s: 7.8 m/s (28.1 km/h)", fixed = TRUE)
  expect_match(note, "T = 15 s: 11.7 m/s (42.1 km/h)", fixed = TRUE)
})

test_that("a pair whose line crosses land gets no lag; an unchecked pair gets none either", {
  d <- station_distance_matrix()
  tab <- expected_lag_table(d, from = "M6", periods_s = c(10, 15), paths = fake_paths())
  lag10 <- stats::setNames(tab$`Lag (T=10 s, h)`, tab$Target)
  expect_equal(lag10[["M2"]], "no direct path (land between)")
  expect_equal(lag10[["M5"]], "no direct path (land between)")
  expect_equal(lag10[["M4"]], "unknown (path not checked)")
  expect_match(lag10[["M3"]], "^[0-9]+\\.[0-9]$")
  # the same rule for both periods
  lag15 <- stats::setNames(tab$`Lag (T=15 s, h)`, tab$Target)
  expect_equal(lag15[["M2"]], lag10[["M2"]])
  # a lag is never given for a doubtful line: no status at all is "unknown", not "clear"
  none <- expected_lag_table(d, from = "M6", paths = fake_paths()[0, ])
  expect_true(all(unlist(none[, -(1:2)]) == "unknown (path not checked)"))
})

test_that("the expected-lag summary is derived from the table's data", {
  d <- station_distance_matrix()
  txt <- expected_lag_summary(d, "M6", c(10, 15), paths = fake_paths())
  vg_kmh <- function(T) 9.80665 * T / (4 * pi) * 3.6
  m3 <- d["M6", "M3"]
  expect_match(txt, "stays over water (M3)", fixed = TRUE)
  expect_match(txt, sprintf("between %.1f and %.1f hours", m3 / vg_kmh(15), m3 / vg_kmh(10)),
               fixed = TRUE)
  expect_match(txt, "For M5, M2 the line crosses land", fixed = TRUE)   # nearest first
  expect_match(txt, "For M4 the line could not be checked", fixed = TRUE)
  none <- expected_lag_summary(d, "M6", c(10, 15), paths = fake_paths()[0, ])
  expect_match(none, "No straight line from M6 stays over water", fixed = TRUE)
})

test_that("the group-velocity note has no markdown-active asterisks and names the land check", {
  note <- expected_lag_note(c(10, 15), paths = fake_paths())
  expect_false(grepl("*", note, fixed = TRUE))
  expect_match(note, "straight lines", fixed = TRUE)
  expect_match(note, "EMODnet", fixed = TRUE)
  expect_match(note, "2026-12-25", fixed = TRUE)
})

test_that("one speed is used for a lag: no typed km/h speed in code or documents", {
  root <- testthat::test_path("..", "..")
  skip_if_not(dir.exists(file.path(root, "vignettes")), "source tree not available")
  files <- c(
    list.files(file.path(root, "R"), pattern = "\\.R$", full.names = TRUE, recursive = TRUE),
    list.files(file.path(root, "vignettes"), pattern = "\\.qmd$", full.names = TRUE),
    file.path(root, "README.qmd")
  )
  # data_dictionary.R states a unit conversion (1 knot = 1.852 km/h), not a swell
  # speed. rogue_waves.R has its own propagation default of 30 km/h, a separate
  # model (rogue-wave propagation) that is not changed here.
  files <- files[!basename(files) %in% c("data_dictionary.R", "rogue_waves.R")]
  pat <- "(?<![0-9.])[0-9]+(\\.[0-9]+)? ?km/h"
  expect_equal(find_literals(files, pat), character())
  tmp <- withr::local_tempfile(fileext = ".R")
  writeLines("lag <- dist / 30  # assumes 30 km/h", tmp)
  expect_length(find_literals(tmp, pat), 1L)   # positive control
})

test_that("analyze_station_pairs uses the group velocity and gives no lag over land", {
  times <- seq(as.POSIXct("2024-01-01", tz = "UTC"), by = "hour", length.out = 200)
  set.seed(1)
  dat <- do.call(rbind, lapply(station_ids, function(s) {
    data.frame(time = times, station_id = s, wave_height = rnorm(200, 3, 1))
  }))
  res <- analyze_station_pairs(dat, max_lag = 5)
  paths <- read_station_paths()
  expect_true(all(c("sea_path", "expected_lag_text") %in% names(res)))
  clear <- res[res$sea_path == "clear", ]
  not_clear <- res[res$sea_path != "clear", ]
  expect_true(all(is.na(not_clear$expected_lag)))
  expect_equal(clear$expected_lag,
               round(clear$distance_km / (swell_group_velocity(swell_reference_period_s) * 3.6), 1))
  expect_equal(res$sea_path, station_path_status(paths, res$station1, res$station2))
  expect_true(all(res$expected_lag_text[res$sea_path == "land"] == "no direct path (land between)"))
})

# ---- station paths: land between stations, from EMODnet elevations -------------

test_that("great-circle waypoints run from one position to the other, close together", {
  w <- great_circle_waypoints(53.07482, -15.88135, 53.4836, -5.4302)
  expect_equal(c(w$lat[1], w$lon[1]), c(53.07482, -15.88135), tolerance = 1e-8)
  expect_equal(c(w$lat[nrow(w)], w$lon[nrow(w)]), c(53.4836, -5.4302), tolerance = 1e-8)
  gap <- haversine_distance(w$lat[-nrow(w)], w$lon[-nrow(w)], w$lat[-1], w$lon[-1])
  expect_true(all(gap <= station_path_waypoint_km + 0.5))
  expect_equal(sum(gap), haversine_distance(53.07482, -15.88135, 53.4836, -5.4302), tolerance = 1e-6)
  # two identical positions: a single segment of zero length, no error
  same <- great_circle_waypoints(53, -9, 53, -9)
  expect_equal(nrow(same), 2L)
})

test_that("the profile URL lists every waypoint, longitude first", {
  w <- data.frame(lat = c(53.1, 53.2), lon = c(-15.9, -15.8))
  url <- emodnet_profile_url(w)
  expect_equal(
    url,
    "https://rest.emodnet-bathymetry.eu/depth_profile?geom=LINESTRING(-15.90000%2053.10000,-15.80000%2053.20000)"
  )
})

test_that("a profile is parsed to elevations, null becoming NA, and bad answers are refused", {
  expect_equal(parse_emodnet_profile("[-10.5,-3,null,4.2]"), c(-10.5, -3, NA, 4.2))
  expect_error(parse_emodnet_profile('{"message":"Expect geom of type Point"}'), "not a list")
  expect_error(parse_emodnet_profile("<html>no</html>"), "not valid JSON")
})

test_that("a line is clear only when every sample is below the datum and there are enough", {
  expect_equal(classify_path_elevations(rep(-50, 100), 300)$status, "clear")
  land <- classify_path_elevations(c(rep(-50, 50), 12, rep(-50, 49)), 300)
  expect_equal(land$status, "land")
  expect_equal(land$n_land, 1L)
  expect_equal(land$max_elevation_m, 12)
  expect_equal(classify_path_elevations(c(-50, 0, -50), 10)$status, "land")      # 0 m is not water
  expect_equal(classify_path_elevations(c(-50, NA, -50, rep(-50, 97)), 300)$status, "unknown")
  expect_equal(classify_path_elevations(c(-5, NA, 8), 300)$status, "land")       # land is certain
  expect_equal(classify_path_elevations(numeric(), 300)$status, "unknown")
  expect_equal(classify_path_elevations(NULL, 300)$status, "unknown")
  expect_equal(classify_path_elevations(rep(-50, 3), 300)$status, "unknown")     # too few samples
  expect_equal(classify_path_elevations(rep(NA_real_, 100), 300)$status, "unknown")
})

positions_fixture <- function() {
  data.frame(
    station_id = c("M2", "M3", "M4", "M5", "M6"),
    lat = c(53.4836, 51.215956, 54.999967, 51.690425, 53.07482),
    lon = c(-5.4302, -10.548261, -9.999136, -6.704336, -15.88135)
  )
}

test_that("build_station_paths classifies each pair and fails to unknown, never to clear", {
  pos <- positions_fixture()
  calls <- character()
  fetch <- function(url) {
    calls <<- c(calls, url)
    if (grepl("-15.88135", url, fixed = TRUE) && grepl("-5.43020", url, fixed = TRUE)) {
      return(c(rep(-100, 150), 20, rep(-100, 150)))      # M2-M6 crosses land
    }
    if (grepl("-9.99914", url, fixed = TRUE) && grepl("-6.70434", url, fixed = TRUE)) {
      stop("service unavailable")                         # M4-M5 cannot be fetched
    }
    rep(-100, 400)
  }
  res <- build_station_paths(pos, fetch = fetch, fetched = as.Date("2026-12-25"))
  expect_equal(nrow(res), 10L)
  expect_length(calls, 10L)
  st <- stats::setNames(res$status, paste(res$from, res$to, sep = "-"))
  expect_equal(st[["M2-M6"]], "land")
  expect_equal(st[["M4-M5"]], "unknown")
  expect_equal(st[["M2-M3"]], "clear")
  expect_equal(unique(res$fetched), "2026-12-25")
  expect_true(all(grepl("^https://rest\\.emodnet-bathymetry\\.eu/depth_profile\\?geom=LINESTRING\\(", res$source)))
})

test_that("fetch_emodnet_profile reads the profile through the HTTP layer", {
  seen <- NULL
  httr2::local_mocked_responses(function(req) {
    seen <<- req$url
    httr2::response(status_code = 200,
                    headers = list(`Content-Type` = "application/json"),
                    body = charToRaw("[-5,-6,-7]"))
  })
  expect_equal(fetch_emodnet_profile("https://rest.emodnet-bathymetry.eu/depth_profile?geom=LINESTRING(0%200,1%201)"),
               c(-5, -6, -7))
  expect_match(seen, "depth_profile", fixed = TRUE)
})

test_that("the committed station paths cover every pair, with source and date", {
  raw <- utils::read.csv(system.file("extdata", "station_paths.csv", package = "irishbuoys"),
                         stringsAsFactors = FALSE)
  expect_equal(nrow(raw), 10L)
  expect_true(all(raw$status %in% c("clear", "land", "unknown")))
  expect_true(all(grepl("^https://rest\\.emodnet-bathymetry\\.eu/depth_profile", raw$source)))
  expect_true(all(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", raw$fetched)))
})

test_that("committed verdicts match independent facts: Ireland lies between M6 and M2, M5", {
  paths <- read_station_paths()
  st <- function(a, b) station_path_status(paths, a, b)
  # Independent of the profile service: M6 is west of Ireland and M2 and M5 are on
  # its east and south-east coasts, so a straight line from M6 must cross land
  # (EMODnet point samples above sea level at 53.5 N 8.0 W and 52.2 N 9.0 W,
  # fetched 2026-12-25). M6 to M3 (south-west) and to M4 (north-west) stays at sea.
  expect_equal(st("M6", "M2"), "land")
  expect_equal(st("M6", "M5"), "land")
  expect_equal(st("M6", "M3"), "clear")
  expect_equal(st("M6", "M4"), "clear")
  # M2 (Irish Sea) to M3 (south-west) and M4 (north-west) to M5 (south-east) cross Ireland
  expect_equal(st("M2", "M3"), "land")
  expect_equal(st("M4", "M5"), "land")
})

test_that("stale or missing path data is unknown, never clear (positive controls)", {
  snap <- read_station_snapshot()
  paths <- read_station_paths()
  expect_true(all(paths$status %in% c("clear", "land")))   # the committed file is fresh
  # a station moved since the file was built: the stored source no longer matches
  moved <- snap
  moved$lat[moved$station_id == "M6"] <- moved$lat[moved$station_id == "M6"] + 0.5
  stale <- read_station_paths(snapshot = moved)
  expect_true(all(stale$status[stale$from == "M6" | stale$to == "M6"] == "unknown"))
  expect_true(all(stale$status[stale$from != "M6" & stale$to != "M6"] %in% c("clear", "land")))
  # a missing file: every pair is unknown, with a warning
  expect_warning(none <- read_station_paths(path = file.path(tempdir(), "no_such.csv")), "missing")
  expect_true(all(none$status == "unknown"))
  # a hand-edited verdict that cannot be tied to its source is not trusted
  bad <- withr::local_tempfile(fileext = ".csv")
  raw <- utils::read.csv(station_paths_path(), stringsAsFactors = FALSE)
  raw$source[1] <- "https://example.org/other"
  utils::write.csv(raw, bad, row.names = FALSE)
  edited <- read_station_paths(path = bad)
  expect_equal(edited$status[1], "unknown")
})

test_that("the wave_analysis expected-lag section is generated, not typed", {
  root <- testthat::test_path("..", "..")
  skip_if_not(dir.exists(file.path(root, "vignettes")), "source tree not available")
  txt <- paste(readLines(file.path(root, "vignettes", "wave_analysis.qmd"), warn = FALSE),
               collapse = "\n")
  expect_match(txt, "m6_expected_lag_table", fixed = TRUE)
  expect_match(txt, "m6_expected_lag_summary", fixed = TRUE)
})

# ---- station targets depend on the snapshot file ----------------------------

load_plan_targets <- function(files) {
  env <- new.env(parent = globalenv())
  for (f in files) sys.source(f, envir = env)
  plans <- Filter(is.list, mget(ls(env, pattern = "^plan_"), envir = env))
  # a plan is a list of targets, some of which are themselves lists of targets
  flatten <- function(x) {
    if (inherits(x, "tar_target")) return(list(x))
    unlist(lapply(x, flatten), recursive = FALSE)
  }
  flatten(plans)
}

target_deps <- function(tgts) {
  stats::setNames(lapply(tgts, function(t) t$deps), vapply(tgts, function(t) t$settings$name, ""))
}

reaches <- function(name, deps, goal, seen = character()) {
  if (name == goal) return(TRUE)
  if (name %in% seen) return(FALSE)
  nxt <- intersect(deps[[name]], names(deps))
  any(vapply(nxt, reaches, logical(1), deps = deps, goal = goal, seen = c(seen, name)))
}

station_functions <- c(
  "get_station_info", "get_station_reference", "station_display_table",
  "station_distance_matrix", "analyze_station_pairs", "test_rogue_propagation",
  "compute_extremal_dependence", "fit_spatial_maxstable", "station_depth_caveat",
  "generate_weekly_summary", "compute_data_coverage", "read_station_paths"
)

stations_without_snapshot_dep <- function(deps, goal = "station_snapshot_file") {
  uses <- names(deps)[vapply(deps, function(d) any(station_functions %in% d), logical(1))]
  uses[!vapply(uses, reaches, logical(1), deps = deps, goal = goal)]
}

test_that("the dependency check can fail (positive control)", {
  fake <- list(
    station_snapshot_file = character(),
    good = c("get_station_info", "station_snapshot_file"),
    bad = c("get_station_info"),
    downstream = c("good", "analyze_station_pairs")
  )
  expect_equal(stations_without_snapshot_dep(fake), "bad")
})

test_that("every station-using target depends on the snapshot file", {
  root <- testthat::test_path("..", "..")
  plans <- file.path(root, "R", "tar_plans", c(
    "plan_joint_analysis.R", "plan_storm_alert.R", "plan_dashboard_vignette.R",
    "plan_wave_analysis.R", "plan_spatial_extreme_values.R", "plan_data_validation.R",
    "plan_dashboard.R", "plan_email_report.R", "plan_wave_vignette.R"
  ))
  skip_if_not(all(file.exists(plans)), "source tree not available")
  deps <- target_deps(load_plan_targets(plans))
  expect_true("station_snapshot_file" %in% names(deps))
  tgt <- load_plan_targets(plans)
  file_target <- tgt[[which(names(deps) == "station_snapshot_file")]]
  expect_equal(file_target$settings$format, "file")
  expect_equal(file_target$command$expr[[1]], "inst/extdata/station_snapshot.csv")
  expect_equal(stations_without_snapshot_dep(deps), character())
})

test_that("the pipeline's snapshot file is the file the functions read", {
  root <- testthat::test_path("..", "..")
  skip_if_not(file.exists(file.path(root, "DESCRIPTION")), "source tree not available")
  skip_if_not(dir.exists(file.path(root, "inst", "extdata")), "source tree not available")
  expect_equal(
    normalizePath(station_snapshot_path()),
    normalizePath(file.path(root, "inst", "extdata", "station_snapshot.csv"))
  )
})

# ---- README station list stays one list -------------------------------------

# Lines of the "Available Stations" block that are not list items (blank lines
# and the heading itself aside): a stray sentence splits the list.
readme_stray_lines <- function(lines) {
  start <- grep("^### Available Stations", lines)
  if (length(start) != 1L) return(NA_character_)
  rest <- lines[-seq_len(start)]
  stop_at <- grep("^#", rest)
  block <- if (length(stop_at) > 0) rest[seq_len(stop_at[1] - 1L)] else rest
  block <- block[nzchar(trimws(block))]
  block[!grepl("^- ", block)]
}

test_that("the README stray-line check can fail (positive control)", {
  split_list <- c("### Available Stations", "", "- **M2**: a", "- **M3**: b", "",
                  "Exact positions, depths and their sources: `get_station_reference()`.",
                  "- **M1**: Historical data", "", "### Measured Parameters")
  expect_equal(readme_stray_lines(split_list),
               "Exact positions, depths and their sources: `get_station_reference()`.")
  expect_length(readme_stray_lines(c("### Available Stations", "- a", "- b", "### Next")), 0L)
})

test_that("the README station list is one unbroken list", {
  root <- testthat::test_path("..", "..")
  for (f in c("README.qmd", "README.md")) {
    path <- file.path(root, f)
    skip_if_not(file.exists(path), "source tree not available")
    expect_equal(readme_stray_lines(readLines(path, warn = FALSE)), character(), label = f)
  }
})
