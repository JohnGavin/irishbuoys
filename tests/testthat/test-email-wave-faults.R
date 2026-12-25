# The weekly email must not report a sensor fault as a rogue wave (irishbuoys#114),
# and must say how many readings it left out.

# The real M2 fault rows (2026-10-22 12:00 to 2026-10-25 12:00), moved in time
# so that the last row is 12:00 UTC yesterday, plus well-behaved rows for the
# other stations over the same hours.
fault_week_rows <- function() {
  m2 <- read_m2_fault_fixture()
  m2 <- m2[m2$time <= as.POSIXct("2026-10-25 12:00", tz = "UTC"), ]
  shift <- (as.POSIXct(Sys.Date() - 1, tz = "UTC") + 12 * 3600) - max(m2$time)
  m2$time <- m2$time + shift
  others <- do.call(rbind, lapply(c("M3", "M4", "M5", "M6"), function(s) {
    i <- seq_along(m2$time)
    hs <- 2.2 + 0.3 * sin(i / 3)
    data.frame(time = m2$time, station_id = s, wave_height = hs,
               hmax = 1.6 * hs, wave_period = 6 + sin(i / 5), qc_flag = 1L)
  }))
  m2$qc_flag <- 1L
  rbind(m2[, names(others)], others)
}

fault_week_summary <- function(env = parent.frame()) {
  db <- make_obs_db(fault_week_rows(), env = env)
  suppressMessages(generate_weekly_summary(db_path = db))
}

test_that("the M2 fault is not reported as rogue waves, and the count left out is stated", {
  res <- fault_week_summary()
  ev <- res$extreme_events
  expect_equal(sum(ev$event_type == "Rogue Wave" & ev$station_id == "M2"), 0L)
  # the six rows the original email listed: 11:00, 14:00 to 18:00
  ex <- res$suspect_readings
  expect_equal(ex$n_rogue_excluded[ex$station_id == "M2"], 6L)
  expect_equal(sum(ex$n_rogue_excluded[ex$station_id != "M2"]), 0L)
  expect_gt(ex$n_flagged[ex$station_id == "M2"], 6L)
})

test_that("the highest Hmax of the week leaves the fault rows out, Hs is untouched", {
  res <- fault_week_summary()
  m2 <- res$current_week[res$current_week$station_id == "M2", ]
  expect_lt(m2$max_hmax, 10)            # not 21.7 m
  expect_equal(m2$max_wave_height, 3.633)  # peak Hs of the week: 2026-10-23 11:00
})

test_that("the email text names the count and does not list the fault rows", {
  html <- create_email_summary(fault_week_summary())$html_str
  expect_match(html, "6 readings in suspected sensor-fault episodes were left out of the rogue-wave table",
               fixed = TRUE)
  expect_no_match(html, "21.7", fixed = TRUE)
  expect_match(html, "Highest single wave (Hmax)", fixed = TRUE)
})

test_that("genuine rogue waves of the same week still reach the email", {
  rows <- fault_week_rows()
  # a clean rogue wave at M6: Hs 4, Hmax 9 (ratio 2.25), in ordinary sea
  i <- which(rows$station_id == "M6")[30]
  rows$wave_height[i] <- 4
  rows$hmax[i] <- 9
  db <- make_obs_db(rows)
  res <- suppressMessages(generate_weekly_summary(db_path = db))
  ev <- res$extreme_events[res$extreme_events$event_type == "Rogue Wave", ]
  expect_equal(nrow(ev), 1L)
  expect_equal(ev$station_id, "M6")
  expect_equal(ev$value, 9)
})

test_that("no fault, no note", {
  t <- week_times(days = 3)
  i <- seq_along(t)
  hs <- 2.2 + 0.3 * sin(i / 3)
  rows <- do.call(rbind, lapply(get_station_info()$station_id, function(s) {
    data.frame(time = t, station_id = s, wave_height = hs, hmax = 1.6 * hs,
               wave_period = 6 + sin(i / 5))
  }))
  res <- suppressMessages(generate_weekly_summary(db_path = make_obs_db(rows)))
  expect_equal(sum(res$suspect_readings$n_flagged), 0L)
  html <- create_email_summary(res)$html_str
  expect_no_match(html, "sensor-fault", fixed = TRUE)
  # an older summary object without the element still renders
  res$suspect_readings <- NULL
  expect_no_match(create_email_summary(res)$html_str, "sensor-fault", fixed = TRUE)
})

test_that("the rule text in the email is built from the shared constants", {
  rules <- irishbuoys:::.wave_fault_rules
  rules$max_hmax_hs_ratio <- 2.5
  testthat::local_mocked_bindings(.wave_fault_rules = rules, .package = "irishbuoys")
  expect_match(irishbuoys:::wave_fault_rule_text(), "Hmax/Hs above 2.5", fixed = TRUE)
})
