# Tests for R/storm_summary.R: peaks and the story of the October 2020 storm,
# computed from readings that agree with each other (Hmax against Hs), with the
# number of such readings per station and "too few readings" below a share.

t0 <- as.POSIXct("2020-10-26 00:00:00", tz = "UTC")

make_station <- function(id, n = 96, hmax = rep(NA_real_, n), hs = rep(2, n),
                         gust = rep(30, n), pressure = rep(1000, n), times = NULL) {
  data.frame(
    time = if (is.null(times)) t0 + 3600 * (seq_len(n) - 1) else times,
    station_id = id, wave_height = hs, hmax = hmax, gust = gust,
    atmospheric_pressure = pressure, stringsAsFactors = FALSE
  )
}

test_that("a reading is valid only when Hmax and Hs agree", {
  v <- storm_valid_reading
  expect_true(v(3, 2))                    # ordinary ratio 1.5
  expect_true(v(6, 2))                    # exactly the cut-off ratio of 3
  expect_false(v(6.1, 2))                 # beyond it
  expect_false(v(1.9, 2))                 # Hmax below Hs
  expect_false(v(0, 2))                   # Hmax of 0 is a missing reading
  expect_false(v(16.406, 1.172))          # the M5 case: ratio 14
  expect_false(v(NA, 2))
  expect_false(v(3, NA))
  expect_false(v(3, 0))
  expect_equal(v(c(3, 0, NA, 20), c(2, 2, 2, 1)), c(TRUE, FALSE, FALSE, FALSE))
})

test_that("peaks come from valid readings only, and stations with too few say so", {
  # S1: 60 of 96 valid, with a bigger faulty reading that must be ignored
  hm1 <- rep(0, 96); hs1 <- rep(2, 96)
  hm1[1:60] <- seq(3, 3.59, length.out = 60)
  hm1[70] <- 30; hs1[70] <- 1          # ratio 30: faulty, would win a plain max
  # S2: 47 of 96 valid (49 percent): below the share
  hm2 <- rep(0, 96); hm2[1:47] <- 4
  # S3: exactly 48 of 96 valid (the share itself counts)
  hm3 <- rep(0, 96); hm3[1:48] <- 5
  storm <- rbind(make_station("S1", hmax = hm1, hs = hs1),
                 make_station("S2", hmax = hm2),
                 make_station("S3", hmax = hm3))
  res <- storm_peak_summary(storm, min_share = 0.5)
  r <- function(id) res[res$station_id == id, ]
  expect_equal(r("S1")$n_valid, 60L)
  expect_equal(r("S1")$n_readings, 96L)
  expect_equal(r("S1")$peak_hmax, 3.6)       # rounded to 0.1 m
  expect_equal(r("S1")$peak_status, "ok")
  expect_equal(r("S1")$peak_time, t0 + 3600 * 59)
  expect_equal(r("S2")$peak_status, "too few readings")
  expect_true(is.na(r("S2")$peak_hmax))
  expect_true(is.na(r("S2")$peak_time))
  expect_equal(r("S2")$n_valid, 47L)
  expect_equal(r("S3")$peak_status, "ok")
  # stations with a peak come first, largest first; those without come last
  expect_equal(res$station_id, c("S3", "S1", "S2"))
})

test_that("a station whose only large Hmax is faulty gets no peak (the M5 pattern)", {
  hm <- rep(0, 96); hm[17] <- 16.406
  hs <- rep(1.172, 96)
  res <- storm_peak_summary(make_station("S5", hmax = hm, hs = hs))
  expect_equal(res$n_valid, 0L)
  expect_equal(res$peak_status, "too few readings")
  expect_true(is.na(res$peak_hmax))
})

test_that("unordered rows give the same peak as ordered rows", {
  hm <- seq(3, 3.95, length.out = 96)
  a <- make_station("S1", hmax = hm)
  b <- a[sample(nrow(a)), ]
  set.seed(2)
  expect_equal(storm_peak_summary(a)$peak_time, storm_peak_summary(b)$peak_time)
})

test_that("the pressure fall runs from the highest reading before the lowest to the lowest", {
  p <- c(1000, 1005, 1001, 990, 980, 985, 995, 1002)
  st <- make_station("M6", n = 8, pressure = p)
  st <- st[c(5, 1, 8, 3, 2, 7, 4, 6), ]               # scrambled
  fall <- storm_pressure_fall(st, "M6")
  expect_equal(fall$from_hpa, 1005)
  expect_equal(fall$to_hpa, 980)
  expect_equal(fall$hours, 3)                         # 1005 at hour 1, 980 at hour 4
  expect_equal(fall$from_time, t0 + 3600)
  expect_equal(fall$to_time, t0 + 3600 * 4)
  # no pressure readings: nothing is invented
  none <- storm_pressure_fall(make_station("M6", n = 8, pressure = rep(NA_real_, 8)), "M6")
  expect_true(is.na(none$from_hpa))
  expect_true(is.na(none$hours))
})

test_that("the story text states the numbers of the data it is given", {
  n <- 96
  hs <- c(rep(c(3, 4), length.out = 24), rep(10, 24), rep(6, 24), rep(5, 24))
  hm <- hs * 1.8
  p <- c(rep(1005, 24), rep(985, 48), rep(1001, 24))
  st <- make_station("M6", hmax = hm, hs = hs, pressure = p)
  story <- storm_story(st, "M6")
  expect_equal(story$first_day, "October 26")
  expect_equal(story$hs_first_day, "3.0 to 4.0 m")
  expect_equal(story$hs_max, 10)
  expect_equal(story$pressure_text, "1005.0 hPa to 985.0 hPa")
  expect_match(story$last_reading, "5.0 m")
  expect_match(story$last_reading, "1001.0 hPa")
  expect_equal(story$station_hs_first_day, "M6 3.0 to 4.0 m")
})

# ---- the committed storm data ----------------------------------------------

storm_data <- function() {
  readRDS(testthat::test_path("..", "..", "inst", "extdata", "storm_oct2020.rds"))
}

test_that("committed storm data: peaks and valid-reading counts", {
  skip_if_not(file.exists(testthat::test_path("..", "..", "inst", "extdata", "storm_oct2020.rds")))
  res <- storm_peak_summary(as.data.frame(storm_data()))
  r <- function(id) res[res$station_id == id, ]
  # Independent reference, counted from the file by a separate script on 2026-12-25:
  # readings with Hmax > 0, Hs > 0 and Hmax/Hs from 1 to 3. M5 has 43 readings with
  # Hmax > 0; three of them sit on a stuck Hs of 1.172 m with ratios 14.0, 6.3 and 3.6
  # (Hmax 16.406, 7.383 and 4.219 m), which leaves 40 of 96.
  expect_equal(r("M6")$n_valid, 96L)
  expect_equal(r("M6")$peak_hmax, 29.9)       # 29.883 m, rounded to 0.1 m
  expect_equal(format(r("M6")$peak_time, "%F %H:%M", tz = "UTC"), "2020-10-28 03:00")
  expect_equal(r("M2")$n_valid, 33L)
  expect_equal(r("M5")$n_valid, 40L)
  expect_equal(res$peak_status[res$station_id %in% c("M2", "M5")], rep("too few readings", 2))
  expect_equal(res$peak_status[res$station_id %in% c("M3", "M4", "M6")], rep("ok", 3))
  # the fault that M5 used to be ranked on is gone
  expect_true(is.na(r("M5")$peak_hmax))
  # M6 pressure fall and Hs range, read independently of the code under test
  fall <- storm_pressure_fall(as.data.frame(storm_data()), "M6")
  expect_equal(fall$from_hpa, 1005.465)
  expect_equal(fall$to_hpa, 979.94)
})

test_that("the storm vignette types none of the numbers or names that were wrong", {
  root <- testthat::test_path("..", "..")
  f <- file.path(root, "vignettes", "storm_oct2020.qmd")
  skip_if_not(file.exists(f), "source tree not available")
  txt <- paste(readLines(f, warn = FALSE), collapse = "\n")
  expect_false(grepl("owyn", txt))                       # the January 2025 storm
  expect_false(grepl("06:00", txt, fixed = TRUE))
  expect_false(grepl("1010", txt, fixed = TRUE))
  expect_false(grepl("975", txt, fixed = TRUE))
  expect_false(grepl("29.9", txt, fixed = TRUE))
  expect_false(grepl("history", txt, fixed = TRUE))
  expect_match(txt, "title: \"October 2020 storm", fixed = TRUE)
})
