# One home for the Beaufort scale: knots_to_beaufort() in R/storm_alert.R.
# Buoy wind speed and gust are in knots (ERDDAP metadata, get_data_dictionary()).

# Lower edge (knots) of Beaufort force 1 to 12 (World Meteorological
# Organization scale in knots); force 0 is everything below the first edge.
bf_lower_edges <- c(1, 4, 7, 11, 17, 22, 28, 34, 41, 48, 56, 64)

test_that("every Beaufort class edge falls in its own class", {
  for (k in seq_along(bf_lower_edges)) {
    edge <- bf_lower_edges[k]
    expect_equal(knots_to_beaufort(edge), k, info = paste("edge", edge))
    expect_equal(knots_to_beaufort(edge - 0.1), k - 1L, info = paste("just below", edge))
  }
  expect_equal(knots_to_beaufort(0), 0L)
  expect_equal(knots_to_beaufort(200), 12L)
})

test_that("21 kn is Beaufort 5 (fresh breeze)", {
  expect_equal(knots_to_beaufort(21), 5L)
  expect_equal(beaufort_to_description(knots_to_beaufort(21)), "Fresh Breeze")
})

test_that("a missing wind speed is a missing Beaufort number, not hurricane force", {
  expect_true(is.na(knots_to_beaufort(NA)))
  expect_true(is.na(knots_to_beaufort(NA_real_)))
  expect_equal(knots_to_beaufort(c(21, NA, 50)), c(5L, NA, 10L))
  expect_type(knots_to_beaufort(c(21, NA)), "integer")
})

test_that("knots_to_beaufort rejects text", {
  expect_error(knots_to_beaufort("21"), "numeric")
})

test_that("the buoy wind unit in the data dictionary is knots", {
  dict <- get_data_dictionary()
  expect_equal(dict$units[dict$variable == "WindSpeed"], "knots")
  expect_equal(dict$units[dict$variable == "Gust"], "knots")
})

test_that("buoy_wind_beaufort aborts when the dictionary unit is not knots", {
  dict <- get_data_dictionary()
  expect_equal(buoy_wind_beaufort(21, dict), 5L)

  bad <- dict
  bad$units[bad$variable == "WindSpeed"] <- "m/s"
  expect_error(buoy_wind_beaufort(21, bad), "knots")

  # a dictionary with no WindSpeed row cannot confirm the unit
  expect_error(buoy_wind_beaufort(21, dict[dict$variable != "WindSpeed", ]), "WindSpeed")
})

test_that("Beaufort groups on the rogue-wave plot are cut on knots", {
  lv <- irishbuoys:::.ib_beaufort_levels
  grp <- irishbuoys:::beaufort_group(knots_to_beaufort(c(21, 22, 40, 41, 48, 56, 64, NA)))
  expect_equal(as.character(grp), c(lv[1], lv[2], lv[3], lv[3], lv[4], lv[5], lv[6], NA))
})

test_that("create_plot_wind_beaufort puts 21 kn in the Beaufort 0-5 group", {
  skip_if_not_installed("plotly")
  rc <- data.frame(
    time = as.POSIXct("2024-01-01", tz = "UTC") + 3600 * 1:3,
    station_id = "M2",
    wind_speed = c(21, 30, 50),
    rogue_ratio = 2.1, hmax = 5, wave_height = 2.4
  )
  p <- plotly::plotly_build(create_plot_wind_beaufort(rc))
  traces <- vapply(p$x$data, function(d) as.character(d$name), character(1))
  lv <- irishbuoys:::.ib_beaufort_levels
  expect_true(lv[1] %in% traces)   # 21 kn
  expect_true(lv[2] %in% traces)   # 30 kn (Beaufort 7)
  expect_true(lv[4] %in% traces)   # 50 kn (Beaufort 10)
  expect_false(lv[3] %in% traces)  # nothing in 8-9
})

test_that("the wind categories of the rogue-wave conditions are in knots", {
  cats <- irishbuoys:::wind_category_kn(c(2, 8, 16, 21, 30, 50, NA))
  expect_false(any(grepl("m/s", cats, fixed = TRUE), na.rm = TRUE))
  expect_true(all(grepl("kn", cats[!is.na(cats)], fixed = TRUE)))
  expect_equal(unname(cats[4]), unname(cats[3]))   # 21 kn and 16 kn: both light-moderate
  expect_true(is.na(cats[7]))
})

test_that("the Beaufort table on the page is built from the same edges", {
  tab <- beaufort_scale_table()
  expect_true(all(c("Beaufort", "Description", "Wind speed (kn)", "Sea state") %in% names(tab)))
  expect_false(any(grepl("m/s", unlist(tab), fixed = TRUE)))
  # the Beaufort 10 row starts where knots_to_beaufort() starts class 10
  row10 <- tab[tab$Beaufort == "10", ]
  expect_match(row10[["Wind speed (kn)"]], "^48")
  expect_equal(knots_to_beaufort(48), 10L)
})

test_that("no Beaufort class edge is typed outside storm_alert.R", {
  # The old m/s edges, and any second copy of the knot edges, must not return.
  root <- testthat::test_path("..", "..")
  files <- c(
    list.files(file.path(root, "R"), pattern = "\\.R$", full.names = TRUE, recursive = TRUE),
    list.files(file.path(root, "vignettes"), pattern = "\\.qmd$", full.names = TRUE)
  )
  skip_if(length(files) == 0, "source tree not available")
  txt <- vapply(files, function(f) paste(readLines(f, warn = FALSE), collapse = "\n"), "")
  expect_false(any(grepl("10.7, 17.1, 24.4", txt, fixed = TRUE)))
  expect_false(any(grepl("28.4, 32.6", txt, fixed = TRUE)))
})
