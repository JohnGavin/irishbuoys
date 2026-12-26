# The annual trend: within station, whole years only, the year as the unit.

# Hourly readings with a winter peak. `level` is the station's own mean,
# `per_decade` a true linear change, `noise` slow weather (days, not hours).
hourly_station <- function(station, years, level = 3, per_decade = 0, noise = 0.3,
                           months = 1:12) {
  time <- seq(as.POSIXct(paste0(min(years), "-01-01"), tz = "UTC"),
              as.POSIXct(paste0(max(years), "-12-31 23:00"), tz = "UTC"), by = "hour")
  n <- length(time)
  slow <- as.numeric(stats::filter(stats::rnorm(n), 0.98, method = "recursive")) * sqrt(1 - 0.98^2)
  day <- as.numeric(format(time, "%j", tz = "UTC"))
  elapsed <- as.numeric(difftime(time, time[1], units = "days")) / 3652.5
  d <- data.frame(
    time = time, station_id = station,
    wave_height = level + cos(2 * pi * day / 365.25) + per_decade * elapsed + noise * slow
  )
  d[as.integer(format(time, "%Y", tz = "UTC")) %in% years &
      as.integer(format(time, "%m", tz = "UTC")) %in% months, ]
}

test_that("a calm station joining late is not a falling trend", {
  set.seed(1)
  d <- rbind(hourly_station("M6", 2010:2021, level = 4),
             hourly_station("M2", 2016:2021, level = 1))
  res <- calculate_annual_trends(d)
  expect_lt(abs(res$estimate_per_decade), 0.2)
  expect_true(res$ci_low < 0 && res$ci_high > 0)
})

test_that("a part year is left out, however high its winter months", {
  set.seed(2)
  whole <- hourly_station("M3", 2010:2020)
  part <- hourly_station("M3", 2021, level = 6, months = 1:5)
  a <- calculate_annual_trends(whole)
  b <- calculate_annual_trends(rbind(whole, part))
  expect_equal(b$estimate_per_decade, a$estimate_per_decade)
  expect_equal(b$n_years, 11)
  expect_equal(b$last_year, 2020)
  # the published yearly table still shows it, marked as having no whole station
  expect_equal(b$annual_stats$n_whole_stations[b$annual_stats$year == 2021], 0)
})

test_that("a known change over a long enough record is recovered and published", {
  set.seed(3)
  d <- rbind(hourly_station("M3", 2008:2021, per_decade = 0.5),
             hourly_station("M5", 2008:2021, level = 2, per_decade = 0.5))
  res <- calculate_annual_trends(d)
  expect_true(res$trend_supported)
  expect_true(res$ci_low < 0.5 && res$ci_high > 0.5)
  expect_equal(res$trend_per_decade, res$estimate_per_decade)
  expect_false(is.na(res$p_value))
})

test_that("a short record gives an estimate and interval but no trend", {
  set.seed(4)
  res <- calculate_annual_trends(hourly_station("M3", 2015:2021, per_decade = 3))
  expect_false(res$trend_supported)
  expect_true(is.na(res$trend_per_decade) && is.na(res$p_value) && is.na(res$r_squared))
  expect_true(res$ci_low < 3 && res$ci_high > 3)
  expect_match(res$note, "too short", fixed = TRUE)
  expect_match(res$note, "7 whole years", fixed = TRUE)
})

test_that("coverage decides which months and years count", {
  set.seed(5)
  d <- hourly_station("M3", 2015:2019)
  mon <- as.integer(format(d$time, "%m", tz = "UTC"))
  yr <- as.integer(format(d$time, "%Y", tz = "UTC"))
  keep <- stats::runif(nrow(d)) < 0.5
  # three thin months lose 2017; two thin months do not lose 2018
  d <- d[!(yr == 2017 & mon %in% 1:3 & !keep) & !(yr == 2018 & mon %in% 1:2 & !keep), ]
  monthly <- monthly_station_means(d)
  used <- unique(monthly$year[monthly$used])
  expect_equal(sort(used), c(2015, 2016, 2018, 2019))
  expect_equal(sum(monthly$used & monthly$year == 2018), 10)
})

test_that("years that no station links are not compared", {
  set.seed(6)
  d <- rbind(hourly_station("M2", 2010:2012, level = 1), hourly_station("M6", 2013:2015, level = 4))
  res <- calculate_annual_trends(d)
  expect_true(is.na(res$estimate_per_decade))
  expect_match(res$note, "No change can be estimated", fixed = TRUE)
})

test_that("the interval keeps its level when months are correlated and stations share weather", {
  set.seed(7)
  grid <- expand.grid(month = 1:12, year = 2010:2016, station_id = c("M3", "M4", "M5"))
  grid$used <- TRUE
  sims <- replicate(400, {
    shared <- as.numeric(stats::arima.sim(list(ar = 0.5), 84))
    grid$mean <- rep(shared, 3) + stats::rnorm(nrow(grid), 0, 0.3)
    fit <- fit_year_effects(year_effects(grid))
    naive <- stats::confint(stats::lm(mean ~ I(year + month / 12), grid))[2, ]
    c(fit$ci_low < 0 && fit$ci_high > 0, naive[1] < 0 && naive[2] > 0)
  })
  covered <- rowMeans(sims)
  expect_gt(covered[1], 0.9)
  expect_lt(covered[2], 0.8)  # treating months as independent is what fails
})

test_that("Mann-Kendall does not call weather a trend, whatever the row order", {
  set.seed(8)
  d <- hourly_station("M3", 2010:2021)
  res <- mann_kendall_test(d)
  expect_equal(res$n_years, 12)
  expect_equal(res$trend_direction, "not established")
  expect_gt(res$p_value, 0.01)
  expect_equal(mann_kendall_test(d[sample(nrow(d)), ]), res)
  # readings that are only slow weather, no trend: false alarms stay rare
  alarms <- replicate(20, mann_kendall_test(hourly_station("M3", 2010:2019))$p_value < 0.05)
  expect_lte(sum(alarms), 4)
})

test_that("Mann-Kendall names a direction only from a long enough record", {
  set.seed(9)
  short <- mann_kendall_test(hourly_station("M3", 2015:2021, per_decade = 5))
  expect_equal(short$tau, 1)
  expect_equal(short$trend_direction, "not established")
  long <- mann_kendall_test(hourly_station("M3", 2010:2021, per_decade = -5))
  expect_equal(long$trend_direction, "decreasing")
})

test_that("the note leads with the estimate and interval and avoids 'significant'", {
  set.seed(10)
  short <- calculate_annual_trends(hourly_station("M3", 2015:2021))
  long <- calculate_annual_trends(hourly_station("M3", 2008:2021, per_decade = 1))
  for (res in list(short, long)) {
    expect_match(res$note, sprintf("Fitted change in wave height: %+.2f m per decade (95%% interval %+.2f to %+.2f)",
                                   res$estimate_per_decade, res$ci_low, res$ci_high), fixed = TRUE)
    expect_true(startsWith(res$note, "Fitted change"))
    expect_false(grepl("significan", res$note, ignore.case = TRUE))
  }
})

test_that("both API endpoints carry the interval, the note and the old field names", {
  set.seed(11)
  short <- calculate_annual_trends(hourly_station("M3", 2015:2021))
  out <- generate_api_trends(list(), short, short)$data$annual_trends$wave
  expect_true(all(c("trend_per_decade", "p_value", "r_squared", "estimate_per_decade",
                    "ci_low", "ci_high", "n_years", "trend_supported", "note") %in% names(out)))
  expect_true(is.na(out$trend_per_decade))
  expect_equal(out$estimate_per_decade, round(short$estimate_per_decade, 4))
  json <- jsonlite::toJSON(out, auto_unbox = TRUE, na = "null")
  expect_match(json, "\"trend_per_decade\":null", fixed = TRUE)
})

test_that("both API endpoints publish the interval the right way round", {
  trend <- function(low, est, high) {
    list(note = "n", trend_supported = FALSE, trend_per_decade = NA_real_, p_value = NA_real_,
         r_squared = NA_real_, estimate_per_decade = est, ci_low = low, ci_high = high,
         conf_level = 0.95, n_years = 7, first_year = 2019, last_year = 2025)
  }
  wave <- trend(-0.8, -0.19, 0.42)
  wind <- trend(-2.53, -0.17, 2.19)
  trends <- generate_api_trends(list(), wave, wind)$data$annual_trends
  means <- list(monthly = 1, seasonal = 1)
  seasonal <- eval_target("plan_api.R", "plan_api", "api_seasonal", list(
    seasonal_means_wave = means, seasonal_means_wind = means,
    annual_trends_wave = wave, annual_trends_wind = wind
  ))$data$annual_trends
  for (endpoint in list(trends, seasonal)) {
    expect_equal(unlist(endpoint$wave[c("ci_low", "estimate_per_decade", "ci_high")]),
                 c(ci_low = -0.8, estimate_per_decade = -0.19, ci_high = 0.42))
    expect_equal(unlist(endpoint$wind[c("ci_low", "estimate_per_decade", "ci_high")]),
                 c(ci_low = -2.53, estimate_per_decade = -0.17, ci_high = 2.19))
  }
})

test_that("a trend is published from exactly 10 whole years, and not from 9", {
  set.seed(12)
  ten <- hourly_station("M3", 2010:2019, per_decade = 5)
  nine <- ten[format(ten$time, "%Y", tz = "UTC") != "2019", ]

  res <- calculate_annual_trends(ten)
  expect_equal(res$n_years, 10)
  expect_true(res$trend_supported)
  expect_equal(res$trend_per_decade, res$estimate_per_decade)
  mk <- mann_kendall_test(ten)
  expect_equal(mk$n_years, 10)
  expect_equal(mk$trend_direction, "increasing")

  short <- calculate_annual_trends(nine)
  expect_equal(short$n_years, 9)
  expect_false(short$trend_supported)
  expect_equal(mann_kendall_test(nine)$trend_direction, "not established")
})
