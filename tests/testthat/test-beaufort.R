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

# ---- one home for the edges ----

test_that("every classification moves when the one home moves", {
  winds <- c(2, 8, 16, 21, 30, 50, 60, 70)
  ev <- tibble::tibble(
    station_id = "M2", time = as.POSIXct("2026-12-25", tz = "UTC") + 3600 * seq_along(winds),
    wind_speed_kn = winds, wind_gust_kn = winds
  )
  look <- function() {
    list(
      number = knots_to_beaufort(winds),
      buoy = irishbuoys:::buoy_wind_beaufort(winds),
      band = irishbuoys:::wind_category_kn(winds),
      group = as.character(irishbuoys:::beaufort_group(knots_to_beaufort(winds))),
      table = beaufort_scale_table()[["Wind speed (kn)"]],
      events = detect_storm_events(ev, threshold_knots = 1)$beaufort
    )
  }
  before <- look()
  # every edge 1000 kn higher: all of these winds are force 0
  local_mocked_bindings(.ib_beaufort_edges_kn = bf_lower_edges + 1000)
  after <- look()
  expect_equal(after$number, rep(0L, length(winds)))
  expect_equal(after$buoy, after$number)
  expect_equal(after$events, after$number)
  expect_length(unique(after$band), 1L)
  expect_length(unique(after$group), 1L)
  expect_false(any(after$table %in% before$table))
})

# Numeric constants of an expression: every call c(<numbers>) in it, evaluated.
typed_vectors <- function(x) {
  if (is.function(x)) {
    return(c(typed_vectors(body(x)), typed_vectors(as.list(formals(x)))))
  }
  if (is.call(x)) {
    is_c <- identical(x[[1]], quote(c)) && length(x) > 1 &&
      all(vapply(as.list(x)[-1], is.numeric, logical(1)))
    if (is_c) {
      return(list(as.numeric(unlist(as.list(x)[-1]))))
    }
  }
  if (is.call(x) || is.expression(x) || is.pairlist(x) || is.list(x)) {
    return(unlist(lapply(as.list(x), function(e) if (missing(e)) NULL else typed_vectors(e)),
                  recursive = FALSE))
  }
  if (is.numeric(x) && length(x) > 1L) list(as.numeric(x)) else NULL
}

# Does a vector hold four or more neighbouring edges of the scale, in knots or
# in m/s (the unit of the old, wrong copy)?
holds_edges <- function(v) {
  ms <- c(0.3, 1.6, 3.4, 5.5, 8.0, 10.8, 13.9, 17.2, 20.8, 24.5, 28.5, 32.7)
  v <- v[is.finite(v)]
  any(vapply(list(bf_lower_edges, ms), function(edges) {
    any(vapply(seq_len(length(edges) - 3L), function(i) {
      all(vapply(edges[i:(i + 3L)], function(e) any(abs(v - e) <= 0.11), logical(1)))
    }, logical(1)))
  }, logical(1)))
}

test_that("no second copy of the Beaufort edges exists in the package or the pipeline", {
  # the search itself works on data and on code
  expect_true(any(vapply(typed_vectors(function(x) cut(x, c(28, 34, 41, 48, 56))), holds_edges, NA)))
  expect_true(holds_edges(c(-Inf, 10.7, 13.8, 17.1, 20.7, 24.4, Inf)))
  expect_false(holds_edges(c(1, 5, 10, 20, 50, 100)))

  ns <- asNamespace("irishbuoys")
  objects <- mget(ls(ns, all.names = TRUE), envir = ns)
  objects <- objects[!startsWith(names(objects), ".__")]
  holders <- names(Filter(function(o) any(vapply(typed_vectors(o), holds_edges, NA)), objects))
  expect_equal(holders, ".ib_beaufort_edges_kn")

  plans <- list.files(plan_dir(), pattern = "[.]R$", full.names = TRUE)
  skip_if(length(plans) == 0, "plan files are not in this checkout")
  in_plans <- vapply(plans, function(f) {
    any(vapply(typed_vectors(parse(f, keep.source = FALSE)), holds_edges, NA))
  }, logical(1))
  expect_equal(basename(plans[in_plans]), character())
})

test_that("no page types the old Beaufort edges in m/s", {
  files <- list.files(testthat::test_path("..", "..", "vignettes"), pattern = "[.]qmd$", full.names = TRUE)
  skip_if(length(files) == 0, "source tree not available")
  txt <- vapply(files, function(f) paste(readLines(f, warn = FALSE), collapse = "\n"), "")
  expect_false(any(grepl("10.7, 17.1, 24.4", txt, fixed = TRUE)))
  expect_false(any(grepl("28.4, 32.6", txt, fixed = TRUE)))
})
