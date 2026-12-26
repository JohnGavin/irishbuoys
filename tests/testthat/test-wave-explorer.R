# The page "Explore the waves": the numbers behind it.

# ---- the most likely highest wave --------------------------------------------

test_that("most_likely_hmax is the peak of the distribution of p_hmax_exceedance", {
  for (case in list(c(0.5, 3, 1050), c(5, 7, 3600), c(16, 13, 10800), c(3, 12, 1050))) {
    hs <- case[1]
    density <- function(h, d = 1e-4 * hs) {
      (p_hmax_exceedance(h - d, hs, case[2], case[3]) -
        p_hmax_exceedance(h + d, hs, case[2], case[3])) / (2 * d)
    }
    peak <- stats::optimize(density, c(1, 3) * hs, maximum = TRUE, tol = 1e-8)$maximum
    expect_equal(most_likely_hmax(hs, case[2], case[3]), peak, tolerance = 1e-3)
  }
})

test_that("most_likely_hmax is vectorised, grows with time, and gives NA for unusable input", {
  expect_length(most_likely_hmax(1:3, 7, 3600), 3L)
  expect_gt(most_likely_hmax(5, 7, 10800), most_likely_hmax(5, 7, 1050))
  expect_identical(
    most_likely_hmax(c(0, NA, 5, 5), c(7, 7, 0, 7), c(3600, 3600, 3600, 5)), rep(NA_real_, 4)
  )
  expect_identical(most_likely_hmax(numeric(), 7), numeric())
})

# ---- measured against the model ----------------------------------------------

model_readings <- function(n, factor = 1, id = "M3", from = "2024-01-01") {
  hs <- rep(c(2.5, 4, 6), length.out = n)
  tz <- rep(c(6, 7, 8, 9), length.out = n)
  u <- (sample(n) - 0.5) / n # chance of a higher wave, evenly spread
  a <- formals(p_hmax_exceedance)
  x <- -log(-expm1(log1p(-u) * tz / ib_record_duration_s()))
  data.frame(
    station_id = id, time = as.POSIXct(from, tz = "UTC") + 3600 * seq_len(n),
    wave_height = hs, wave_period = tz, hmax = factor * a$alpha * hs * x^(1 / a$beta)
  )
}
one_type <- function(type) {
  data.frame(
    station_id = "M3", start = as.POSIXct("2020-01-01", tz = "UTC"),
    end = as.POSIXct(NA), record_type = type
  )
}

test_that("readings that follow the model fall in the middle range as often as stated", {
  withr::local_seed(1)
  out <- compare_hmax_with_model(model_readings(4000), one_type("newer"))
  m3 <- out[out$station_id == "M3", ]
  expect_equal(m3$record_type, "newer")
  expect_equal(m3$n, 4000L)
  expect_equal(m3$within_pct, 80, tolerance = 0.005)
  expect_equal(c(m3$below_pct, m3$above_pct), c(10, 10), tolerance = 0.03)
})

test_that("readings above or below the model are told apart (it can go red)", {
  withr::local_seed(1)
  share <- function(factor) {
    compare_hmax_with_model(model_readings(4000, factor), one_type("older"))[1, ]
  }
  expect_gt(share(1.1)$above_pct, 20)
  expect_lt(share(1.1)$below_pct, 5)
  expect_gt(share(0.9)$below_pct, 20)
  expect_lt(share(0.9)$above_pct, 5)
})

test_that("small seas, faults, missing values and unclear records are not used", {
  withr::local_seed(1)
  d <- model_readings(400)
  d$wave_fault <- FALSE
  d$wave_height[1:10] <- 1
  d$hmax[11:20] <- NA
  d$wave_period[21:30] <- 0
  d$wave_fault[31:40] <- TRUE
  out <- compare_hmax_with_model(d, one_type("newer"))
  expect_equal(out$n[1], 360L)
  expect_equal(nrow(compare_hmax_with_model(d, one_type("unclear"))), 0L)
  expect_error(compare_hmax_with_model(d[c("station_id", "time")]), "wave_height")
})

test_that("a type with too few readings gives a count and no shares", {
  out <- compare_hmax_with_model(model_readings(20), one_type("newer"), min_readings = 50)
  expect_equal(out$n, c(20L, 20L))
  expect_true(all(is.na(out$within_pct)))
})

# ---- the data of the page ----------------------------------------------------

test_that("the page's data hold one value per hour, and a gap stays a gap", {
  d <- explorer_fixture_data()
  fix <- explorer_fixture()
  s <- d$series
  expect_equal(s$start + (s$n - 1) * 3600, as.numeric(max(fix$time)))
  for (id in names(s$stations)) for (v in c("hs", "hmax", "wind", "gust")) {
    expect_length(s$stations[[id]][[v]], s$n)
  }
  hs <- s$stations$M3$hs
  expect_true(all(is.na(hs[s$n - 30:26])))
  expect_false(is.na(hs[s$n - 31]))
  # M2 stopped 10 days early
  expect_true(all(is.na(utils::tail(s$stations$M2$wind, 240))))
  expect_false(is.na(utils::tail(s$stations$M2$wind, 241)[1]))
  expect_equal(d$stations$last[d$stations$id == "M2"], as.numeric(max(fix$time)) - 240 * 3600)
})

test_that("a reading left out as a suspected fault is missing, and counted", {
  d <- explorer_fixture_data()
  s <- d$series
  expect_true(is.na(s$stations$M3$hmax[s$n - 10]))
  expect_equal(d$stations$hmax_left_out[d$stations$id == "M3"], 1L)
  expect_equal(d$stations$hmax_left_out[d$stations$id == "M2"], 0L)
  expect_false(any(unlist(s$stations$M3) == 25, na.rm = TRUE))
})

test_that("an old reading outside the window is not in the series", {
  d <- wave_explorer_data(explorer_fixture(400), explorer_periods(), get_station_reference())
  expect_equal(d$series$n, d$settings$history_days * 24 + 1)
})

test_that("positions, limits and model parameters come from their homes", {
  d <- explorer_fixture_data()
  ref <- get_station_reference()
  expect_equal(d$stations$id, ref$station_id)
  expect_equal(d$stations$lat, ref$lat)
  expect_equal(d$stations$lon, ref$lon)
  expect_equal(d$model$alpha, formals(p_hmax_exceedance)$alpha)
  expect_equal(d$model$beta, formals(p_hmax_exceedance)$beta)
  expect_equal(d$model$rogue_ratio, rogue_wave_rule()$ratio)
  expect_equal(d$model$record_s, ib_record_duration_s())
  expect_equal(d$durations_s[1], ib_record_duration_s())
  expect_equal(max(d$durations_s), 3 * 3600)
})

test_that("a buoy without any reading is on the map, and says so", {
  d <- explorer_fixture_data()
  m6 <- d$stations[d$stations$id == "M6", ]
  expect_true(is.na(m6$last))
  expect_true(all(is.na(d$series$stations$M6$hs)))
  expect_match(explorer_html(d), "data-station=\"M6\"", fixed = TRUE)
})

test_that("readings that are not on the hour, repeated hours and no data are errors", {
  fix <- explorer_fixture()
  go <- function(x) wave_explorer_data(x, explorer_periods(), get_station_reference())
  off <- fix
  off$time[5] <- off$time[5] + 60
  expect_error(go(off), "hour")
  expect_error(go(rbind(fix, fix[1, ])), "more than one")
  expect_error(go(fix[0, ]), "No readings")
})

test_that("the recorded periods of each wave height are ranges of the data", {
  fix <- explorer_fixture()
  r <- explorer_fixture_data()$recorded_periods
  at3 <- which(r$hs == 3)
  near <- abs(fix$wave_height - 3) <= 0.25 & !is.na(fix$wave_height)
  expect_equal(c(r$min[at3], r$max[at3], r$n[at3]), c(range(fix$wave_period[near]), sum(near)))
  expect_equal(r$n[r$hs == 0.5], 0L)
  expect_true(is.na(r$min[r$hs == 0.5]))
})

# ---- the pipeline ------------------------------------------------------------

test_that("the page's target reads masked data and has the snapshot upstream", {
  root <- project_root()
  skip_if(is.null(root), "source tree not available")
  edges <- pipeline_graph(root)$edges
  up <- upstream_targets(edges, "wave_explorer")
  expect_true(all(c(
    "analysis_data", "data_version", "station_snapshot_file", "wave_record_periods",
    "wave_explorer_files"
  ) %in% up))
  expect_true("wave_explorer" %in% upstream_targets(edges, "vignette_explore_waves"))
})
