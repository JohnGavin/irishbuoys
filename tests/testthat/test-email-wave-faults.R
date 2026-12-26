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

# The false Hmax of the fixture, and a pattern for the two ways the email prints
# a wave height: "21.7 m" in the station block, a cell of its own in a table.
# Never the bare number: "21.7h" is also the age of the newest reading at about
# 09:42 UTC.
false_hmax <- function() {
  rows <- fault_week_rows()
  max(rows$hmax[rows$station_id == "M2"], na.rm = TRUE)
}

printed_hmax <- function(x) {
  esc <- function(txt) gsub(".", "\\.", txt, fixed = TRUE)
  paste0("\\b", esc(round(x, 2)), " m\\b|<td>", esc(email_format_num(x)), "</td>")
}

test_that("the email text names the count and does not list the fault rows", {
  html <- create_email_summary(fault_week_summary())$html_str
  expect_match(html, "6 readings in suspected sensor-fault episodes were left out of the rogue-wave table",
               fixed = TRUE)
  expect_no_match(html, printed_hmax(false_hmax()))
  expect_match(html, "Highest single wave (Hmax)", fixed = TRUE)
})

test_that("the search for the false Hmax finds a wave height and not an age in hours", {
  res <- fault_week_summary()
  bad <- false_hmax()
  html <- function(s) create_email_summary(s)$html_str
  aged <- res
  aged$ingestion_stats$staleness_hours <- round(bad, 1) # the clock at about 09:42 UTC
  expect_match(html(aged), paste0(round(bad, 1), "h STALE"), fixed = TRUE)
  expect_no_match(html(aged), printed_hmax(bad))
  in_block <- in_table <- res
  in_block$current_week$max_hmax[in_block$current_week$station_id == "M2"] <- bad
  expect_match(html(in_block), printed_hmax(bad))
  in_table$extreme_events <- data.frame(
    station_id = "M2", time = Sys.time(), event_type = "Rogue Wave", value = bad, hs = 3
  )
  expect_match(html(in_table), printed_hmax(bad))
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

# ---- Hs of a repeated record, and the rule of the whole package --------------

# Five days of ordinary sea at every station; `days_ago` moves it back in time.
ordinary_rows <- function(days_ago = 0) {
  t <- week_times(days = 5) - days_ago * 86400
  i <- seq_along(t)
  do.call(rbind, lapply(all_station_ids(), function(s) {
    hs <- 2.2 + 0.3 * sin(i / 3)
    data.frame(
      time = t, station_id = s, wave_height = hs, hmax = 1.6 * hs,
      wave_period = 6 + sin(i / 5), tp = 9 + sin(i / 7),
      mean_wave_direction = 200 + i / 10, thtp = 205 + i / 9, sprtp = 30 + i / 8,
      qc_flag = 0L
    )
  }))
}

# The wave record of one station repeated unchanged for `n` hours, at Hs 9 m.
repeat_record <- function(rows, station = "M4", from = 40, n = 6, hmax = 14) {
  at <- which(rows$station_id == station)[from + seq_len(n) - 1L]
  record <- c("wave_period", "tp", "mean_wave_direction", "thtp", "sprtp")
  rows[at, record] <- rows[at[1], record]
  rows$wave_height[at] <- 9
  rows$hmax[at] <- hmax
  rows
}

weekly <- function(rows, env = parent.frame()) {
  suppressMessages(generate_weekly_summary(db_path = make_obs_db(rows, env = env)))
}

test_that("a record repeated for 6 hours is left out of the averages and the high-wave list", {
  clean <- weekly(ordinary_rows())
  res <- weekly(repeat_record(ordinary_rows()))
  expect_equal(sum(res$extreme_events$event_type == "High Waves"), 0L)
  m4 <- res$current_week[res$current_week$station_id == "M4", ]
  expect_lt(m4$max_wave_height, 2.6)
  expect_equal(m4$avg_wave_height, clean$current_week$avg_wave_height[3], tolerance = 0.02)
  expect_lt(m4$max_hmax, 5)
  s <- res$suspect_readings
  expect_equal(s$n_hs_left_out, c(0L, 0L, 6L, 0L, 0L))
  html <- create_email_summary(res)$html_str
  expect_match(html, "6 Hs readings left out of the Hs figures", fixed = TRUE)
  expect_no_match(create_email_summary(clean)$html_str, "left out of the Hs figures", fixed = TRUE)
})

test_that("a real high wave is still listed", {
  rows <- ordinary_rows()
  at <- which(rows$station_id == "M6")[50]
  rows$wave_height[at] <- 9
  rows$hmax[at] <- 14
  rows$wave_period[at] <- 11
  ev <- weekly(rows)$extreme_events
  expect_equal(ev$station_id[ev$event_type == "High Waves"], "M6")
  expect_equal(ev$value[ev$event_type == "High Waves"], 9)
})

test_that("an Hs too steep for any sea, or of exactly 0, stays out of the Hs figures", {
  rows <- ordinary_rows()
  at <- which(rows$station_id == "M6")[c(50, 60)]
  rows$wave_height[at] <- c(9, 0)
  rows$hmax[at] <- NA
  res <- weekly(rows)
  expect_equal(sum(res$extreme_events$event_type == "High Waves"), 0L)
  expect_lt(res$current_week$max_wave_height[res$current_week$station_id == "M6"], 2.6)
  expect_equal(res$suspect_readings$n_hs_left_out, c(0L, 0L, 0L, 0L, 2L))
  expect_match(create_email_summary(res)$html_str,
               "2 Hs readings left out of the Hs figures (an unchanged repeat", fixed = TRUE)
})

test_that("the previous week and the usual values leave repeated records out too", {
  now <- ordinary_rows()
  clean <- weekly(rbind(now, ordinary_rows(7), ordinary_rows(364)))
  res <- weekly(rbind(now, repeat_record(ordinary_rows(7), n = 40),
                      repeat_record(ordinary_rows(364), n = 40)))
  at <- function(d) d[d$station_id == "M4", ]
  expect_lt(at(res$previous_week)$max_wave_height, 2.6)
  expect_equal(at(res$previous_week)$avg_wave_height, at(clean$previous_week)$avg_wave_height,
               tolerance = 0.05)
  expect_equal(nrow(res$historical), 5L)
  expect_lt(at(res$historical)$p95_wave_height, 2.6)
  change <- at(res$week_over_week)$wave_change_pct
  expect_lt(abs(change), 5)
})

test_that("a repeat that began before the week is seen from its start", {
  # two records on each side of the start of the week: only together are they
  # the four rows that prove a repeat when two of the four columns are recorded
  start <- as.POSIXct(Sys.Date() - 7, tz = "UTC")
  t <- start + 3600 * (-30:30)
  i <- seq_along(t)
  hs <- 2.2 + 0.3 * sin(i / 3)
  rows <- data.frame(time = t, station_id = "M4", wave_height = hs, hmax = 1.6 * hs,
                     wave_period = 6 + sin(i / 5), tp = 9 + sin(i / 7),
                     mean_wave_direction = 200 + i / 10, qc_flag = 0L)
  at <- which(t >= start - 2 * 3600 & t < start + 2 * 3600)
  rows[at, c("wave_period", "tp", "mean_wave_direction")] <-
    rows[at[1], c("wave_period", "tp", "mean_wave_direction")]
  rows$wave_height[at] <- 9
  rows$hmax[at] <- 14
  res <- weekly(rows)
  expect_equal(sum(res$extreme_events$event_type == "High Waves"), 0L)
  expect_equal(res$suspect_readings$n_hs_left_out[3], 2L)
})

test_that("a week with no wave reading shows N/A, not -Inf or NaN", {
  rows <- ordinary_rows()
  m2 <- rows$station_id == "M2"
  rows$wave_height[m2] <- NA
  rows$hmax[m2] <- NA
  expect_no_warning(res <- weekly(rows))
  w <- res$current_week[res$current_week$station_id == "M2", ]
  expect_equal(c(w$avg_wave_height, w$max_wave_height, w$max_hmax), rep(NA_real_, 3))
  html <- create_email_summary(res)$html_str
  expect_match(html, "Average Wave Height: N/A", fixed = TRUE)
  expect_no_match(html, "Inf m|NaN")
})

test_that("the email applies and words the one rogue-wave rule", {
  rows <- ordinary_rows()
  at <- which(rows$station_id == "M6")[50]
  rows$wave_height[at] <- 2     # exactly 2 m counts
  rows$hmax[at] <- 4.5
  res <- weekly(rows)
  expect_equal(sum(res$extreme_events$event_type == "Rogue Wave"), 1L)
  words <- "times (the )?Hs,? and Hs at least 2 m"
  expect_match(create_email_summary(res)$html_str, words)
  # the sentence of a quiet week
  expect_match(create_email_summary(weekly(ordinary_rows()))$html_str, words)
  # both follow the home
  changed <- irishbuoys:::.rogue_wave_rule
  changed$min_hs <- 3
  local_mocked_bindings(.rogue_wave_rule = changed, .package = "irishbuoys")
  expect_equal(sum(weekly(rows)$extreme_events$event_type == "Rogue Wave"), 0L)
  expect_match(create_email_summary(weekly(ordinary_rows()))$html_str, "Hs at least 3 m", fixed = TRUE)
})
