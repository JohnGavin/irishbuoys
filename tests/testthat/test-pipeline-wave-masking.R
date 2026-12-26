# The pipeline must leave suspect wave readings out of what it publishes. These
# tests run the target commands of the plan files on a small database, so taking
# the masking out of a plan fails them (irishbuoys#114, review of PR #126).

wave_plans <- c(
  "plan_wave_analysis.R", "plan_dashboard.R", "plan_dashboard_vignette.R",
  "plan_quality_control.R", "plan_wave_vignette.R", "plan_api.R"
)

# M2: the real fault of October 2026 (162 repeated records, Hmax to 22 m).
# M4: a wave record repeated once, with a would-be rogue wave in it.
# M5: calm sea with Hmax 0.
# M6: one genuine rogue wave, and one in a sea below 2 m, which is none; an Hs
#     too steep for its period, and one of exactly 0.
# M3: hours with wind and no wave reading.
masking_db <- function(env = parent.frame()) {
  m2 <- read_m2_fault_fixture()
  n <- nrow(m2)
  i <- seq_len(n)
  sea <- function(station, hs = 2.2 + 0.3 * sin(i / 3)) {
    data.frame(
      time = m2$time, station_id = station, wave_height = hs, hmax = 1.6 * hs,
      wave_period = 6 + sin(i / 5), tp = 9 + sin(i / 7),
      mean_wave_direction = 200 + i / 10, thtp = 205 + i / 9, sprtp = 30 + i / 8,
      qc_flag = 0L
    )
  }
  m2 <- cbind(m2[names(m2) != "qc_flag"], tp = NA_real_, mean_wave_direction = NA_real_,
              thtp = NA_real_, sprtp = NA_real_, qc_flag = 0L)
  m4 <- sea("M4")
  m4[51, c("wave_height", "wave_period", "tp", "mean_wave_direction", "thtp", "sprtp")] <-
    m4[50, c("wave_height", "wave_period", "tp", "mean_wave_direction", "thtp", "sprtp")]
  m4$wave_height[50:51] <- 2.4
  m4$hmax[51] <- 5.5
  m5 <- sea("M5", hs = 0.3 + 0.01 * (i %% 7))
  m5$hmax[i %% 10 == 0] <- 0
  m6 <- sea("M6")
  m6$wave_height[40] <- 4
  m6$hmax[40] <- 9
  m6$wave_height[80] <- 1.5
  m6$hmax[80] <- 3.6
  m6[120, c("wave_height", "hmax", "wave_period")] <- c(15.703, NA, 5.977)
  m6[130, c("wave_height", "hmax")] <- 0
  m3 <- sea("M3")
  m3[1:60, c("wave_height", "hmax", "wave_period")] <- NA_real_
  make_obs_db(rbind(m2, m3, m4, m5, m6), env = env)
}

per_station <- paste0("analysis_per_station_M", 2:6)

test_that("analysis_data leaves out Hmax in fault episodes and Hs in repeated records", {
  out <- run_targets(c(per_station, "analysis_data"), wave_plans, masking_db(),
                     values = list(data_update = NULL, data_version = NULL))
  a <- out$analysis_data
  m2 <- a[a$station_id == "M2", ]
  raw <- read_m2_fault_fixture()
  expect_equal(max(raw$hmax), 21.719)             # what the fault reported
  expect_lt(max(m2$hmax, na.rm = TRUE), 10)       # what is published
  expect_equal(sum(is.na(m2$wave_height)), 162L)  # the repeated 2.695 m
  expect_equal(max(m2$hmax_raw), 21.719)
  expect_equal(sum(m2$wave_height_raw == 2.695), sum(raw$wave_height == 2.695))
  # two hours with directions recorded are enough
  m4 <- a[a$station_id == "M4", ]
  expect_equal(which(m4$wave_stuck), 50:51)
  expect_equal(which(is.na(m4$wave_height)), 50:51)
  # calm zeros are missing Hmax, not faults
  m5 <- a[a$station_id == "M5", ]
  expect_false(any(m5$wave_fault))
  expect_equal(sum(is.na(m5$hmax)), sum(m5$hmax_raw == 0))
  expect_false(anyNA(m5$wave_height))
  # an impossible height and a height of 0, with their periods
  m6 <- a[a$station_id == "M6", ]
  expect_equal(which(is.na(m6$wave_height)), c(120L, 130L))
  expect_equal(which(is.na(m6$wave_period)), c(120L, 130L))
  expect_equal(max(m6$wave_height, na.rm = TRUE), 4)
  expect_equal(max(m6$wave_height_raw), 15.703)
})

test_that("an hour with wind and no wave reading counts in the wind results", {
  out <- run_targets(c(per_station, "analysis_data"), wave_plans, masking_db(),
                     values = list(data_update = NULL, data_version = NULL))
  m3 <- out$analysis_data[out$analysis_data$station_id == "M3", ]
  expect_equal(nrow(m3), nrow(read_m2_fault_fixture()))
  expect_equal(sum(is.na(m3$wave_height)), 60L)
  expect_equal(sum(!is.na(m3$wind_speed)), nrow(m3))
})

test_that("both pages list the same rogue waves and state the same counts", {
  out <- run_targets(
    c(per_station, "analysis_data", "rogue_wave_events", "wave_fault_summary",
      "wave_vignette_fault_note", "dashboard_buoy_data", "dash_vignette_rogue"),
    wave_plans, masking_db(),
    values = list(data_update = NULL, data_version = NULL)
  )
  # the one genuine rogue wave: not the fault, not the repeat, not the small sea
  expect_equal(nrow(out$rogue_wave_events), 1L)
  expect_equal(out$rogue_wave_events$hmax, 9)
  shown <- out$dash_vignette_rogue$rogue_waves
  expect_equal(nrow(shown), 1L)
  expect_equal(shown$Station, "M6")
  expect_equal(sum(is_rogue_wave(out$analysis_data$hmax, out$analysis_data$wave_height)), 1L)
  # one count, whichever table it is taken from
  counts <- c("station_id", "n_hmax_left_out", "n_rogue_left_out", "n_hs_left_out", "n_hmax_floor")
  dash <- summarise_wave_faults(out$dashboard_buoy_data)
  expect_equal(out$wave_fault_summary[counts], dash[counts])
  expect_gt(sum(dash$n_rogue_left_out), 0L)
  expect_match(out$wave_vignette_fault_note,
               paste(sum(dash$n_hmax_left_out), "Hmax readings"), fixed = TRUE)
})

test_that("the dashboard data leave the fault out of the records", {
  out <- run_targets("dashboard_buoy_data", wave_plans, masking_db(),
                     values = list(data_update = NULL, data_version = NULL))
  d <- out$dashboard_buoy_data
  expect_equal(max(d$hmax, na.rm = TRUE), 9)
  expect_equal(max(d$hmax_raw, na.rm = TRUE), 21.719)
  expect_equal(sum(is.na(d$wave_height[d$station_id == "M2"])), 162L)
})

test_that("the published Parquet file marks faults and keeps every reading", {
  db <- masking_db()
  # the target writes below docs/ of the working directory
  plans <- lapply(wave_plans, plan_targets)
  dir <- withr::local_tempdir()
  env <- new.env(parent = asNamespace("irishbuoys"))
  env$connect_duckdb <- function(...) irishbuoys::connect_duckdb(db_path = db)
  env$data_version <- NULL
  command <- do.call(c, plans)$api_bulk_parquet$command$expr
  run <- eval(call("function", NULL, as.call(c(quote(`{`), as.list(command)))), env)
  path <- withr::with_dir(dir, normalizePath(suppressMessages(run())))
  p <- as.data.frame(arrow::read_parquet(path))
  expect_true(all(c("wave_fault", "wave_fault_reason", "wave_stuck", "wave_hs_fault") %in% names(p)))
  expect_equal(max(p$hmax, na.rm = TRUE), 21.719)
  expect_equal(sum(p$wave_stuck), 164L)
  # the published advice gives the published figures
  p$hmax[p$wave_fault | p$wave_fault_reason %in% "hmax_floor"] <- NA
  expect_equal(max(p$hmax, na.rm = TRUE), 9)
  expect_equal(max(p$wave_height, na.rm = TRUE), 15.703)
  expect_equal(max(p$wave_height[!p$wave_hs_fault], na.rm = TRUE), 4)
  # and the data dictionary describes each added column
  expect_true(all(setdiff(names(p), names(fill_obs_columns(data.frame(time = 1, station_id = "M2")))) %in%
                    get_data_dictionary()$variable))
})
