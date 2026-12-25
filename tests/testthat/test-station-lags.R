# Lags between stations: counted in hours, not rows, and with one sign.

# An hourly red-noise signal (each hour keeps 95% of the hour before) and the
# same signal at a second station, `delay` hours later.
lagged_pair <- function(n = 24 * 400, delay = 6, first = "M6", second = "M2",
                        noise = 0.05, seed = 1) {
  set.seed(seed)
  x <- as.numeric(stats::filter(stats::rnorm(n + delay), 0.95, method = "recursive"))
  hours <- as.POSIXct("2021-01-01", tz = "UTC") + 3600 * (seq_len(n) - 1)
  rbind(
    data.frame(time = hours, station_id = first,
               wave_height = x[seq_len(n) + delay] + stats::rnorm(n, 0, noise)),
    data.frame(time = hours, station_id = second,
               wave_height = x[seq_len(n)] + stats::rnorm(n, 0, noise))
  )
}

hour_of <- function(d) as.numeric(difftime(d$time, min(d$time), units = "hours"))

test_that("a 6 h lag is found across a 125 day gap and through patchy reporting", {
  d <- lagged_pair()
  h <- hour_of(d)
  # the second station reports every third hour for 200 days, then both fall
  # silent for 125 days: counting rows, 6 hours is 2 rows
  patchy <- d$station_id == "M2" & h < 24 * 200 & h %% 3 != 0
  silent <- h >= 24 * 200 & h < 24 * 325
  res <- cross_correlation_stations(d[!patchy & !silent, ], "M6", "M2")
  expect_equal(abs(res$optimal_lag), 6)
  expect_gt(res$max_correlation, 0.95)
})

test_that("missing values and missing rows give the same lags", {
  d <- lagged_pair()
  gone <- hour_of(d) %% 7 == 0
  as_na <- d
  as_na$wave_height[gone] <- NA
  a <- cross_correlation_stations(d[!gone, ], "M6", "M2")
  b <- cross_correlation_stations(as_na, "M6", "M2")
  expect_equal(a$ccf, b$ccf)
  expect_equal(a$n_pairs, b$n_pairs)
})

test_that("each lag reports its pairs, and a lag with too few is refused", {
  d <- lagged_pair()
  # both stations report every third hour: only lags of 3, 6, ... have pairs
  d <- d[hour_of(d) %% 3 == 0, ]
  res <- cross_correlation_stations(d, "M6", "M2", max_lag = 12)
  expect_length(res$n_pairs, 25)
  expect_identical(res$lag_hours, -12:12)
  on_step <- res$lag_hours %% 3 == 0
  expect_true(all(res$n_pairs[!on_step] == 0))
  expect_true(all(is.na(res$ccf[!on_step])))
  expect_true(all(res$n_pairs[on_step] >= lag_min_pairs))
  expect_false(anyNA(res$ccf[on_step]))
  expect_equal(abs(res$optimal_lag), 6)
  expect_equal(res$n_pairs_optimal, res$n_pairs[res$lag_hours == res$optimal_lag])
})

test_that("a lag just under the minimum number of pairs is refused, just over is kept", {
  d <- lagged_pair(n = lag_min_pairs + 3)
  res <- cross_correlation_stations(d, "M6", "M2", max_lag = 6)
  # n hours give n - |lag| pairs
  expect_equal(res$n_pairs, lag_min_pairs + 3 - abs(-6:6))
  expect_equal(is.na(res$ccf), abs(-6:6) > 3)
})

test_that("two readings in one hour stop, and readings off the hour are left out", {
  d <- lagged_pair(n = 24 * 60)
  expect_error(cross_correlation_stations(rbind(d, d[1, ]), "M6", "M2"), "more than one")
  extra <- d
  extra$time <- extra$time + 1800
  extra$wave_height <- 99
  expect_message(
    res <- cross_correlation_stations(rbind(d, extra), "M6", "M2"), "off the hour"
  )
  expect_equal(res$ccf, cross_correlation_stations(d, "M6", "M2")$ccf)
})
