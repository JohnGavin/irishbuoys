# Tests for R/station_reference.R: one home for station positions, depths and
# names (inst/extdata/station_snapshot.csv, written by
# inst/scripts/build_station_snapshot.R from live ERDDAP + a cited depth source).

snapshot_file <- function() {
  testthat::test_path("..", "..", "inst", "extdata", "station_snapshot.csv")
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

ndbc_fixture <- function(title, depth_line) {
  paste0(
    "<div><h1>Station 62091  - ", title, "</h1>\n",
    "<b>53.469 N 5.418 W (53&#176;28'8\" N 5&#176;25'5\" W)</b><br>\n",
    depth_line, "\n"
  )
}

# ---- positions come from the snapshot, which came from ERDDAP ---------------

test_that("snapshot file exists and records fetch date and source URLs", {
  expect_true(file.exists(snapshot_file()))
  snap <- read_snapshot_raw()
  expect_equal(sort(snap$station_id), c("M2", "M3", "M4", "M5", "M6"))
  expect_true(all(c("fetched", "position_source", "depth_source",
                    "location_source") %in% names(snap)))
  expect_true(all(grepl("^\\d{4}-\\d{2}-\\d{2}$", snap$fetched)))
  expect_true(all(grepl("^https://erddap\\.marine\\.ie/", snap$position_source)))
  expect_true(all(grepl("^https://", snap$depth_source)))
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

# ---- depth and names --------------------------------------------------------

test_that("depth categories use the stated cut-offs", {
  expect_equal(
    station_depth_category(c(50, 99.9, 100, 999.9, 1000, 3000, NA)),
    c("Shallow (<100 m)", "Shallow (<100 m)", "Intermediate (100-1000 m)",
      "Intermediate (100-1000 m)", "Deep (>=1000 m)", "Deep (>=1000 m)", "Unknown")
  )
})

test_that("station depth categories follow the depths in the snapshot", {
  ref <- get_station_reference()
  cat_by <- stats::setNames(station_depth_category(ref$depth_m), ref$station_id)
  expect_equal(unname(cat_by["M6"]), "Deep (>=1000 m)")
  expect_false(any(cat_by[c("M2", "M4", "M5")] == "Deep (>=1000 m)"))
})

test_that("location names do not contradict the positions", {
  info <- get_station_info()
  loc <- stats::setNames(info$location, info$station_id)
  # M2 is in the Irish Sea: never described as south-west
  expect_false(grepl("south-?west", loc[["M2"]], ignore.case = TRUE))
  # M4 is off the north-west: never described as south-east
  expect_false(grepl("south-?east", loc[["M4"]], ignore.case = TRUE))
  # M5 is off the south-east coast: never described as west
  expect_false(grepl("^west", loc[["M5"]], ignore.case = TRUE))
})

test_that("get_station_reference records a status for every depth", {
  ref <- get_station_reference()
  expect_true(all(ref$depth_status %in%
    c("published", "published_position_differs", "not_published")))
  expect_false(anyNA(ref$depth_status))
  # a missing depth must be NA, never a guess
  expect_true(all(is.na(ref$depth_m[ref$depth_status == "not_published"])))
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

test_that("NDBC page parser reads descriptor and depth", {
  page <- ndbc_fixture("M2 - 20 NM East of Lambay", "<b>Water depth:</b> 95 m<br>")
  res <- parse_ndbc_station_page(page)
  expect_equal(res$location, "20 NM East of Lambay")
  expect_equal(res$depth_m, 95)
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

test_that("build_station_snapshot assembles rows and flags distant depth sources", {
  pos <- parse_erddap_station_positions(erddap_fixture)
  ndbc <- list(
    M2 = list(location = "20 NM East of Lambay", depth_m = 95, lat = 53.469, lon = -5.418),
    M3 = list(location = "30 NM Southwest of Mizen Head", depth_m = 155, lat = 51.130, lon = -10.330),
    M4 = list(location = "Donegal Bay", depth_m = NA_real_, lat = 55.0, lon = -10.0),
    M5 = list(location = "South East", depth_m = 70, lat = 51.41, lon = -6.42),
    M6 = list(location = "West Coast", depth_m = 3000.1, lat = 53.04, lon = -15.53)
  )
  snap <- build_station_snapshot(pos, ndbc, fetched = as.Date("2026-12-25"))
  expect_equal(snap$station_id, c("M2", "M3", "M4", "M5", "M6"))
  expect_equal(snap$fetched, rep("2026-12-25", 5))
  expect_equal(snap$depth_status[snap$station_id == "M2"], "published")
  expect_equal(snap$depth_status[snap$station_id == "M4"], "not_published")
  # M5: depth source places the buoy about 40 km from the ERDDAP position
  expect_equal(snap$depth_status[snap$station_id == "M5"], "published_position_differs")
  expect_true(is.na(snap$depth_m[snap$station_id == "M4"]))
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

test_that("drift check is not wired to fail the storm-alert path", {
  # storm alerts read get_station_info(), which never touches the network
  httr2::local_mocked_responses(function(req) stop("outage"))
  expect_no_error(get_station_info())
  expect_no_error(suppressMessages(check_station_drift()))
})

# ---- display table and one-home guard ---------------------------------------

test_that("station display table is derived from the snapshot", {
  out <- station_display_table()
  ref <- get_station_reference()
  expect_equal(out$table$Station, ref$station_id)
  expect_equal(out$table$Latitude, ref$lat)
  expect_equal(out$table$`Water Depth (m)`, ref$depth_m)
  expect_equal(out$table$`Depth category`, station_depth_category(ref$depth_m))
  expect_match(out$caption, ref$fetched[1], fixed = TRUE)
  expect_match(out$caption, "M6", fixed = TRUE)
})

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
