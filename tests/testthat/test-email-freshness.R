# The email freshness guard (irishbuoys#113): the age of a station is the age
# of its newest observation over ALL time, not of the newest one inside the
# report window; a station with no observation is stale; the guard stops the
# email when more than half of the stations are stale, and nothing else.

stale_stats <- function(ages_hours) {
  tibble::tibble(
    station_id = paste0("M", seq_along(ages_hours) + 1L),
    latest = Sys.time() - ages_hours * 3600
  )
}

test_that("more than half of the stations stale stops the email", {
  # 3 of 5 stale: more than half
  expect_error(
    validate_email_freshness(stale_stats(c(1, 2, 200, 200, 200))),
    "3 of 5 stations"
  )
  # exactly half is not more than half: warns, does not stop
  expect_warning(
    validate_email_freshness(stale_stats(c(1, 2, 200, 200))),
    "2/4 stations"
  )
  # one stale station of five: warns
  expect_warning(
    validate_email_freshness(stale_stats(c(1, 2, 3, 4, 200))),
    "1/5 stations"
  )
})

test_that("a station with no observation at all counts as stale", {
  stats <- tibble::tibble(
    station_id = c("M2", "M3", "M4"),
    latest = as.POSIXct(c(NA, NA, NA), tz = "UTC") + c(0, 0, 0)
  )
  stats$latest[1] <- Sys.time() - 3600
  # two of three have no observation: more than half
  expect_error(validate_email_freshness(stats), "no observation")
  stats$latest[2] <- Sys.time() - 3600
  # one of three has none: warns, and names it
  expect_warning(validate_email_freshness(stats), "M4")
})

test_that("the weekly summary measures age from the newest observation ever", {
  # M2, M3, M5, M6 report this week; M4 stopped 200 days ago
  t <- week_times(days = 3)
  fresh <- do.call(rbind, lapply(c("M2", "M3", "M5", "M6"), function(s) {
    data.frame(time = t, station_id = s, wave_height = 2 + 0.2 * sin(seq_along(t)),
               wave_period = 7 + sin(seq_along(t) / 2))
  }))
  old_end <- as.POSIXct(Sys.Date() - 200, tz = "UTC")
  old <- data.frame(
    time = seq(old_end - 5 * 24 * 3600, old_end, by = "hour"),
    station_id = "M4", wave_height = 2, wave_period = 7
  )
  old$wave_height <- 2 + 0.2 * sin(seq_len(nrow(old)))
  old$wave_period <- 7 + sin(seq_len(nrow(old)) / 2)
  db <- make_obs_db(rbind(fresh, old))

  res <- suppressWarnings(suppressMessages(generate_weekly_summary(db_path = db)))
  ing <- res$ingestion_stats
  m4 <- ing[ing$station_id == "M4", ]
  expect_equal(m4$new_records, 0L)
  expect_equal(as.Date(m4$latest), as.Date(old_end))        # newest ever, not NA
  expect_gt(m4$staleness_hours, 199 * 24)
  expect_true(m4$staleness_alert)
  expect_true(all(ing$staleness_hours[ing$station_id != "M4"] < 96))

  # the guard accepts it (one of five stale) with a warning that names M4
  expect_warning(validate_email_freshness(ing), "M4")

  # the email shows M4 as an outage computed from the data
  html <- paste(as.character(create_email_summary(res)), collapse = "")
  expect_match(html, "No observation from M4 since", fixed = TRUE)
  expect_match(html, format(old_end, "%Y-%m-%d"), fixed = TRUE)
  expect_match(html, "200 days", fixed = TRUE)
})

test_that("200-day-old data at most stations stops the email but not the summary", {
  old_end <- as.POSIXct(Sys.Date() - 200, tz = "UTC")
  tt <- seq(old_end - 5 * 24 * 3600, old_end, by = "hour")
  rows <- do.call(rbind, lapply(c("M2", "M3", "M4", "M5", "M6"), function(s) {
    data.frame(time = tt, station_id = s,
               wave_height = 2 + 0.2 * sin(seq_along(tt)),
               wave_period = 7 + sin(seq_along(tt) / 2))
  }))
  db <- make_obs_db(rows)
  # building the summary (and so the site and the rest of the pipeline) works
  res <- suppressWarnings(suppressMessages(generate_weekly_summary(db_path = db)))
  expect_equal(nrow(res$ingestion_stats), 5L)
  expect_true(all(res$ingestion_stats$staleness_alert))
  # the email gate refuses
  expect_error(validate_email_freshness(res$ingestion_stats), "ALL stations")
})

test_that("the email target turns a refused gate into a status, not a failed pipeline", {
  src <- paste(readLines(test_path("..", "..", "R", "tar_plans", "plan_email_report.R")),
               collapse = "\n")
  expect_match(src, "blocked_stale", fixed = TRUE)
  expect_match(src, "tryCatch", fixed = TRUE)
})
