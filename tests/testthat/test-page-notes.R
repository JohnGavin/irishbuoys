# Sentences on the pages that are written from the data.

trend_with <- function(years, stations, variable = "wave_height") {
  list(variable = variable, year_effects = data.frame(
    year = years, effect = 0, n_stations = as.integer(stations)
  ))
}

test_that("thin_years_note names the years that rest on one or two stations", {
  txt <- thin_years_note(trend_with(2019:2022, c(2, 1, 5, 4)))
  expect_match(txt, "For wave height, 2019 rests on two stations and 2020 on one station", fixed = TRUE)
  expect_no_match(txt, "2021|2022")
  one <- thin_years_note(trend_with(2019:2021, c(5, 1, 5), "wind_speed"))
  expect_match(one, "For wind speed, 2020 rests on one station", fixed = TRUE)
  expect_match(one, "that year says more about that station", fixed = TRUE)
  expect_equal(thin_years_note(trend_with(2019:2021, c(5, 4, 3))), "")
})

test_that("the page with the annual change shows that note", {
  path <- test_path("..", "..", "vignettes", "api-usage.qmd")
  skip_if_not(file.exists(path), "source tree not available")
  lines <- readLines(path, warn = FALSE)
  uses <- grep('safe_tar_read("thin_years_text")', lines, fixed = TRUE)
  at <- function(h) match(h, lines)
  expect_true(any(uses > at("### Annual trends") & uses < at("## Correlations {#correlations}")))
  expect_true(any(uses > at("## Trends {#trends}") & uses < at("## Extremes {#extremes}")))
})

test_that("rogue_share_note and typical_ratios are computed from the data", {
  d <- data.frame(
    wave_height = c(rep(4, 100), rep(1, 100)), hmax = c(rep(9, 5), rep(6, 95), rep(3, 100)),
    wind_speed = c(rep(10, 100), rep(2, 100)), gust = c(rep(16, 20), rep(12, 80), rep(4, 100))
  )
  txt <- rogue_share_note(d)
  expect_match(txt, "are 5.0% of the readings with Hs of at least 2 m", fixed = TRUE)
  expect_match(txt, "are 60.0% of the readings with wind, and 20.0% of those with wind of 5 kn or more",
               fixed = TRUE)
  expect_equal(typical_ratios(d), list(wave = "1.5 to 1.5", gust = "1.2 to 1.6"))
  none <- d[0, ]
  expect_match(rogue_share_note(none), "no readings", fixed = TRUE)
  expect_equal(typical_ratios(none)$wave, "not known")
})
