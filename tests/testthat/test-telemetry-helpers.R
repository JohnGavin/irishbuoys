# The telemetry page: metrics of the pipeline, which said "NA seconds".

metrics <- function(meta, current = meta$name) pipeline_run_metrics(meta, current)
meta <- function(...) {
  d <- data.frame(
    name = c("buoy_data", "plot_telemetry_x", "plot_x", "odd"),
    bytes = c(2 * 1024^2, 10, 1024^2, NA), seconds = c(60, 1, 5, NA),
    time = as.POSIXct("2026-12-20 10:00:00", tz = "UTC") + 0:3,
    error = c(NA, NA, "no data", NA), parent = NA_character_
  )
  utils::modifyList(d, list(...))
}

test_that("the metrics are added up from the metadata of the store", {
  m <- metrics(meta())
  expect_equal(m$timing$total_runtime_sec, 66)
  expect_equal(m$timing$avg_runtime_sec, 22)
  expect_equal(m$timing$max_runtime_sec, 60)
  expect_equal(m$timing$last_run, as.POSIXct("2026-12-20 10:00:03", tz = "UTC"))
  expect_equal(m$status, data.frame(status = c("completed", "errored"), n_targets = c(3L, 1L)))
  expect_equal(m$by_plan$plan[1], "TOTAL")
  expect_equal(m$by_plan$n_targets[1], 4L)
  expect_equal(sum(m$by_plan$n_targets[-1]), 4L)
  expect_equal(m$by_plan$total_mb[1], 3)
  expect_equal(m$by_target$plan, c("data_acquisition", "telemetry", "wave_analysis", "other"))
  expect_false(anyNA(m$by_plan))
})

test_that("a target that was deleted from the pipeline is not counted, a branch is", {
  m <- metrics(meta(), c("buoy_data", "odd"))
  expect_equal(m$by_target$target, c("buoy_data", "odd"))
  expect_equal(m$timing$total_runtime_sec, 60)
  expect_equal(m$status, data.frame(status = "completed", n_targets = 2L)) # the error was of a deleted one
  branches <- meta(parent = c(NA, NA, "plots", NA))
  expect_equal(metrics(branches, c("buoy_data", "plots"))$by_target$target, c("buoy_data", "plot_x"))
  expect_null(metrics(meta(), "nothing_left"))
})

test_that("no recorded run is NULL, never NA seconds", {
  expect_null(pipeline_run_metrics(NULL, "a"))
  expect_null(metrics(meta()[0, ]))
  expect_null(metrics(meta(seconds = rep(NA_real_, 4))))
})

test_that("the tables hold the largest and the slowest targets", {
  skip_if_not_installed("DT")
  m <- metrics(meta())
  expect_equal(pipeline_top_table(m, "bytes", 2)$x$data$target, c("buoy_data", "plot_x"))
  expect_equal(pipeline_top_table(m, "seconds", 2)$x$data$target, c("buoy_data", "plot_x"))
  expect_equal(pipeline_plan_table(m)$x$data$plan[1], "TOTAL")
  expect_equal(pipeline_plan_table(m)$x$options$order, list()) # the TOTAL row stays first
})

test_that("a target cannot read the metadata of its own pipeline, so the page does", {
  skip_on_cran()
  skip_if_not_installed("targets")
  dir <- withr::local_tempdir()
  withr::local_dir(dir)
  writeLines(c(
    "library(targets)",
    "list(tar_target(a, 1), tar_target(b, {",
    "  a",
    "  tryCatch(nrow(tar_meta()), error = function(e) conditionMessage(e))",
    "}))"
  ), "_targets.R")
  targets::tar_make(callr_function = NULL, reporter = "silent")
  expect_match(targets::tar_read(b), "unsupported") # why the page said NA seconds
  read_metrics <- function() {
    pipeline_run_metrics(
      targets::tar_meta(targets_only = TRUE),
      targets::tar_manifest(fields = "name", callr_function = NULL)$name
    )
  }
  m <- read_metrics()
  expect_equal(m$by_plan$n_targets[1], 2L)
  expect_false(anyNA(m$timing))
  # the store keeps the metadata of a deleted target; the page does not count it
  writeLines(c("library(targets)", "list(tar_target(a, 1))"), "_targets.R")
  targets::tar_make(callr_function = NULL, reporter = "silent")
  expect_equal(nrow(targets::tar_meta(targets_only = TRUE)), 2L)
  expect_equal(read_metrics()$by_target$target, "a")
})

test_that("no target of the telemetry plan reads the pipeline metadata", {
  uses <- vapply(plan_targets("plan_telemetry.R"), function(t) {
    "tar_meta" %in% all.names(t$command$expr)
  }, NA)
  expect_equal(names(uses)[uses], character())
})

test_that("the stated period of the telemetry page comes from the data", {
  day <- function(x) as.POSIXct(x, tz = "UTC")
  s <- eval_target("plan_telemetry.R", "plan_telemetry", "telemetry_summary", list(
    telemetry_db_file_size = list(size_mb = 1), telemetry_commit_frequency = list(n_commits = 2L),
    telemetry_station_coverage = data.frame(
      earliest_observation = day(c("2020-01-01", "2019-01-21")),
      latest_observation = day(c("2026-12-20", "2026-06-01")), total_observations = 1:2
    )
  ))
  expect_equal(s$data_from, day("2019-01-21"))
  expect_equal(s$data_to, day("2026-12-20"))
  path <- testthat::test_path("..", "..", "vignettes", "telemetry.qmd")
  skip_if_not(file.exists(path), "source tree not available")
  expect_no_match(readLines(path, warn = FALSE), "to\", format(Sys.Date", fixed = TRUE)
})

test_that("hover text says a missing reading in words", {
  expect_equal(.hover_value(c(12.34, NA), 1, "kn"), c("12.3 kn", "no usable reading"))
  skip_if_not_installed("plotly")
  events <- data.frame(
    time = as.POSIXct("2024-01-01", tz = "UTC") + (1:4) * 3600, station_id = rep(c("M2", "M3"), 2),
    hmax = 9, wave_height = c(4, 4, NA, 4), rogue_ratio = 2.2, wind_speed = c(NA, 20, 20, 20),
    gust = c(30, NA, 30, 30), gust_ratio = 1.6
  )
  plots <- list(
    create_plot_rogue_all(events), create_plot_rogue_by_station(events),
    create_plot_rogue_gusts_all(events), create_plot_rogue_gusts_by_station(events)
  )
  for (p in plots) {
    text <- unlist(lapply(plotly::plotly_build(p)$x$data, function(t) t$text))
    expect_no_match(text, "\\bNA\\b")
  }
})
