# The storm alert has two triggers, each with its own limit in one home
# (R/storm_alert.R): sustained wind of 48 knots or more, or gusts of 64 knots or
# more. No test here uses the network.

no_limits_env <- function(env = parent.frame()) {
  withr::local_envvar(
    c(STORM_ALERT_THRESHOLD_KNOTS = NA, STORM_ALERT_GUST_THRESHOLD_KNOTS = NA), .local_envir = env
  )
}

# One row per hour; the time is fixed, so no clock value can match a number
gust_fc <- function(wind, gust, id = "M2") {
  tibble::tibble(
    station_id = id, time = as.POSIXct("2026-12-25 12:00", tz = "UTC") + 3600 * seq_along(wind),
    wind_speed_kn = wind, wind_gust_kn = gust, hours_asked = length(wind),
    forecast_fetched_at = Sys.time()
  )
}

gust_html <- function(fc, ...) {
  skip_if_not_installed("blastula")
  paste(as.character(create_storm_alert_email(detect_storm_events(fc, ...), all_forecasts = fc, ...)), collapse = "")
}

# ---- the rule ----

test_that("either limit alone triggers, and a value exactly at a limit counts", {
  no_limits_env()
  ev <- detect_storm_events(gust_fc(wind = c(47.9, 48, 40, 50), gust = c(63.9, 50, 64, 70)))
  expect_equal(ev$wind_speed_kn, c(48, 40, 50))
  expect_equal(ev$is_gust_driven, c(FALSE, TRUE, FALSE)) # TRUE: by the gust alone
  # gusts of 48 to 63 kn, which are common, do not trigger
  expect_equal(nrow(detect_storm_events(gust_fc(rep(40, 2), c(48, 62)))), 0L)
})

test_that("a missing gust or a missing sustained wind leaves the other trigger working", {
  no_limits_env()
  ev <- detect_storm_events(gust_fc(wind = c(50, 40, NA, NA, NA), gust = c(NA, NA, 70, 50, NA)))
  expect_equal(ev$wind_speed_kn, c(50, NA))
  expect_equal(ev$is_gust_driven, c(FALSE, TRUE)) # never NA
})

test_that("each limit has its own argument and environment variable", {
  no_limits_env()
  fc <- gust_fc(wind = c(30, 30), gust = c(45, 55))
  expect_equal(nrow(detect_storm_events(fc, threshold_knots = 34)), 0L) # gusts keep their own limit
  expect_equal(nrow(detect_storm_events(fc, gust_threshold_knots = 50)), 1L)
  expect_equal(nrow(detect_storm_events(fc, gust_threshold_knots = 50, use_gusts = FALSE)), 0L)
  withr::local_envvar(STORM_ALERT_GUST_THRESHOLD_KNOTS = "44")
  expect_equal(nrow(detect_storm_events(fc)), 2L)
  withr::local_envvar(STORM_ALERT_GUST_THRESHOLD_KNOTS = "0")
  expect_warning(got <- detect_storm_events(fc), "STORM_ALERT_GUST_THRESHOLD_KNOTS")
  expect_equal(nrow(got), 0L)
})

# ---- one home, and text that cannot drift from it ----

test_that("the limits are 48 and 64 knots, and every statement of the rule has these numbers", {
  no_limits_env()
  expect_equal(storm_alert_threshold(), 48)
  expect_equal(storm_alert_gust_threshold(), 64)
  rule <- storm_alert_rule_text()
  expect_equal(rule, "sustained wind of 48 knots or more (Beaufort 10) or gusts of 64 knots or more")
  expect_match(get_variable_docs("Gust")$use_in_this_package, rule, fixed = TRUE)
  root <- test_path("..", "..")
  skip_if_not(file.exists(file.path(root, "README.qmd")), "source tree not available")
  # typed or generated copies: a changed constant makes these fail
  for (f in c("README.qmd", "README.md", "man/detect_storm_events.Rd", "man/send_storm_alert.Rd",
              "man/storm_alert.Rd")) {
    text <- gsub("[[:space:]]+", " ", paste(readLines(file.path(root, f), warn = FALSE), collapse = " "))
    expect_match(text, rule, fixed = TRUE, info = f)
  }
})

test_that("a changed limit changes the rule, the email and the dictionary", {
  no_limits_env()
  local_mocked_bindings(.storm_alert_default_gust_threshold_kn = 70)
  expect_equal(nrow(detect_storm_events(gust_fc(40, 66))), 0L)
  html <- gust_html(gust_fc(40, 72))
  expect_match(html, "gusts of 70 knots or more", fixed = TRUE)
  expect_no_match(html, "64 k", fixed = TRUE)
  expect_match(get_variable_docs("Gust")$use_in_this_package, "gusts of 70 knots", fixed = TRUE)
})

test_that("nothing still says that gusts do not trigger the alert", {
  root <- test_path("..", "..")
  skip_if_not(file.exists(file.path(root, "README.qmd")), "source tree not available")
  files <- c(
    list.files(file.path(root, "R"), "\\.R$", full.names = TRUE),
    list.files(file.path(root, "man"), "\\.Rd$", full.names = TRUE),
    list.files(file.path(root, "vignettes"), "\\.qmd$", full.names = TRUE),
    file.path(root, "README.qmd"), workflow_file("storm-alert.yml")
  )
  old <- "[Gg]usts (never|do not|are shown for information)|information only"
  expect_true(grepl(old, "(gusts do not count)")) # positive control
  hits <- Filter(function(f) any(grepl(old, readLines(f, warn = FALSE))), files)
  expect_equal(basename(as.character(hits)), character())
})

# ---- the email ----

test_that("an email triggered by gusts alone does not claim storm-force sustained wind", {
  no_limits_env()
  fc <- gust_fc(wind = c(42, 44), gust = c(60, 66))
  html <- gust_html(fc)
  expect_match(html, "Storm Alert: Gusts of 64 Knots or More Forecast", fixed = TRUE)
  expect_no_match(html, "Storm Force Winds Forecast", fixed = TRUE)
  expect_match(html, "<strong>Gusts only at M2:</strong>", fixed = TRUE)
  expect_match(html, "9 (Strong Gale)", fixed = TRUE)
  expect_no_match(html, "10 (Storm)", fixed = TRUE)
  expect_match(html, ">gusts</td>", fixed = TRUE)
  subject <- storm_alert_subject(detect_storm_events(fc), as.Date("2026-12-26"))
  expect_equal(subject, "STORM ALERT: gusts of 66 kn forecast at M2 - 26 Dec 2026")
})

test_that("the email says per station which limit was reached, when first and for how long", {
  no_limits_env()
  fc <- dplyr::bind_rows(
    gust_fc(c(40, 50, 52), c(55, 60, 62), "M2"),  # wind only: 2 hours, first at 14:00
    gust_fc(c(40, 41, 42), c(66, 64, 50), "M3"),  # gusts only: 2 hours, first at 13:00
    gust_fc(c(47, 49, 40), c(65, 70, 50), "M4"),  # both: wind 1 hour, gusts 2
    gust_fc(c(10, 10, 10), c(15, 15, 15), "M5")   # calm
  )
  html <- gust_html(fc)
  row_of <- function(id) {
    cells <- regmatches(html, regexpr(paste0(">", id, "</td>.*?</tr>"), html, perl = TRUE))
    trimws(gsub("<[^>]+>", "", strsplit(cells, "</td>", fixed = TRUE)[[1]]))
  }
  # columns: area, triggered by, first hour, wind, gust, Beaufort, wind hours, gust hours
  expect_equal(sub(".*>", "", row_of("M2")[c(3, 4, 8, 9)]),
               c("sustained wind", "Fri 25 Dec 14:00 UTC", "2", "0"))
  expect_equal(row_of("M3")[c(3, 4, 8, 9)], c("gusts", "Fri 25 Dec 13:00 UTC", "0", "2"))
  expect_equal(row_of("M4")[c(3, 4, 8, 9)],
               c("sustained wind and gusts", "Fri 25 Dec 13:00 UTC", "1", "2"))
  expect_equal(row_of("M5")[c(8, 9)], c("0", "0"))
  expect_match(html, "3 of 4 stations reach a limit", fixed = TRUE)
  expect_match(html, "Storm Alert: Storm Force Winds Forecast", fixed = TRUE)
  expect_match(html, "<strong>Gusts only at M3:</strong>", fixed = TRUE)
  # the subject gives no station a wind that is not forecast there
  expect_equal(storm_alert_subject(detect_storm_events(fc), as.Date("2026-12-26")),
               "STORM ALERT: Beaufort 10 forecast at M2/M4, gusts of 66 kn forecast at M3 - 26 Dec 2026")
})

test_that("a station with gusts but no sustained wind is in the table, without Inf or NA", {
  no_limits_env()
  fc <- dplyr::bind_rows(gust_fc(c(NA, NA), c(66, 50), "M2"), gust_fc(c(50, 20), c(NA, NA), "M3"))
  expect_no_warning(html <- gust_html(fc))
  expect_match(html, ">M2</td>", fixed = TRUE)
  expect_no_match(html, "Inf|>NA<|NA \\(NA|NA kn")
  # the calm half of either station could not be checked, and the email says so
  expect_match(html, "No complete forecast for M2, M3, M4, M5, M6", fixed = TRUE)
})

# ---- what was not checked ----

test_that("a station without gusts was only half checked: not an all-clear", {
  fc <- do.call(rbind, lapply(all_station_ids(), function(s) gust_fc(rep(20, 5), rep(30, 5), s)))
  expect_equal(stations_without_forecast(fc), character())
  fc$wind_gust_kn[fc$station_id == "M3"] <- NA
  expect_equal(stations_without_forecast(fc), "M3")
  fc$wind_speed_kn[fc$station_id == "M5"] <- NA
  expect_equal(stations_without_forecast(fc), c("M3", "M5"))
})

test_that("one hour without a gust in the answer of the service does not lose the station", {
  httr2::local_mocked_responses(function(req) {
    httr2::response(headers = "Content-Type: application/json", body = charToRaw(paste0(
      '{"hourly": {"time": ["2026-12-25T00:00", "2026-12-25T01:00", "2026-12-25T02:00"], ',
      '"wind_speed_10m": [45, null, 47], "wind_gusts_10m": [null, 66, 62]}}'
    )))
  })
  expect_no_warning(fc <- fetch_open_meteo_forecast(53, -5, "M2"))
  expect_equal(fc$wind_speed_kn, c(45, NA, 47))
  expect_equal(fc$wind_gust_kn, c(NA, 66, 62))
})

test_that("send_storm_alert() and the pipeline alert on gusts alone", {
  skip_if_not_installed("blastula")
  no_limits_env()
  fc <- do.call(rbind, lapply(all_station_ids(), function(s) gust_fc(44, 66, s)))
  local_mocked_bindings(
    fetch_all_forecasts = function(...) fc, fetch_met_eireann_warnings = function(...) NULL
  )
  res <- suppressMessages(send_storm_alert(dry_run = TRUE))
  expect_equal(res$status, "preview")
  expect_equal(res$n_storms, 5L)
  expect_equal(suppressMessages(send_storm_alert(dry_run = TRUE, gust_threshold_knots = 999))$status, "no_storms")

  subjects <- character()
  local_mail_recorder()
  local_mocked_bindings(
    smtp_send = function(..., subject) subjects <<- c(subjects, subject), .package = "blastula"
  )
  sent <- suppressMessages(eval_target("plan_storm_alert.R", "plan_storm_alert", "storm_alert_sent", list(
    storm_events = detect_storm_events(fc), storm_station_info = get_station_info(),
    storm_forecasts = fc, met_warnings = NULL, forecast_rogue_summary = NULL
  )))
  expect_equal(sent$status, "sent")
  expect_match(subjects, "^STORM ALERT: gusts of 66 kn forecast at M2/M3/M4/M5/M6 - ")
})

# ---- the words follow the rule that was applied ----

test_that("send_storm_alert() words the email with the gust limit it was given", {
  skip_if_not_installed("blastula")
  no_limits_env()
  local_mocked_bindings(
    fetch_all_forecasts = function(...) gust_fc(40, 58), fetch_met_eireann_warnings = function(...) NULL
  )
  res <- suppressMessages(send_storm_alert(dry_run = TRUE, gust_threshold_knots = 50))
  html <- paste(readLines(res$preview_file, warn = FALSE), collapse = " ")
  expect_match(html, "gusts of 50 knots or more", fixed = TRUE)
  expect_match(html, "Hours at or above 50 kn (gusts)", fixed = TRUE)
  expect_no_match(html, "64 k", fixed = TRUE)
})

test_that("an alert made without gusts does not name gusts as a trigger", {
  no_limits_env()
  skip_if_not_installed("blastula")
  fc <- gust_fc(wind = c(50, 40), gust = c(70, 72))
  ev <- detect_storm_events(fc, use_gusts = FALSE)
  html <- paste(as.character(create_storm_alert_email(ev, all_forecasts = fc)), collapse = "")
  expect_match(html, ">sustained wind</td>", fixed = TRUE)
  expect_no_match(html, "sustained wind and gusts", fixed = TRUE)
  expect_no_match(html, "or gusts of", fixed = TRUE)
  expect_no_match(html, "(gusts)", fixed = TRUE)
  expect_match(html, "gusts are shown but do not count", fixed = TRUE)
  # a missing gust is then no gap in the check
  fc$wind_gust_kn <- NA
  html <- paste(as.character(create_storm_alert_email(ev, all_forecasts = fc)), collapse = "")
  expect_match(html, "No complete forecast for M3, M4, M5, M6.", fixed = TRUE)
  # with gusts counted, the same hours name both
  expect_match(gust_html(gust_fc(c(50, 40), c(70, 72))), "sustained wind and gusts", fixed = TRUE)
})

test_that("a value just under a limit is not shown as the limit", {
  no_limits_env()
  fc <- dplyr::bind_rows(gust_fc(50, 60, "M2"), gust_fc(47.96, 63.96, "M3"), gust_fc(20.04, 30, "M4"))
  html <- gust_html(fc)
  cells <- function(id) {
    row <- regmatches(html, regexpr(paste0(">", id, "</td>.*?</tr>"), html, perl = TRUE))
    trimws(gsub("<[^>]+>", "", strsplit(row, "</td>", fixed = TRUE)[[1]]))[5:7]
  }
  expect_equal(cells("M3"), c("47.96", "63.96", "9 (Strong Gale)"))
  expect_equal(cells("M4"), c("20", "30", "5 (Fresh Breeze)")) # one decimal is enough here
  expect_match(html, "Highest gust 63.96 kn", fixed = TRUE)
  # at or above a limit, a number is not shown below it either
  expect_equal(knots_shown(64.04, 64.03), 64.04)
  expect_equal(knots_shown(64, 64), 64)
  expect_equal(knots_shown(64.3, 64), 64.3)
})
