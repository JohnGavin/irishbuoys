# The sentences about how often the data is refreshed are made from the cron line
# of data-update.yml, in one place (R/update_schedule.R).

test_that("a cron line is put into words", {
  says <- function(cron, ...) cron_in_words(cron, ...)
  expect_equal(says("0 6 */2 * *"), "every second day")
  expect_equal(says("0 6 */2 * *", times = TRUE), "every second day (odd days of the month) at 06:00 UTC")
  expect_equal(says("0 6 * * *", times = TRUE), "every day at 06:00 UTC")
  expect_equal(says("30 5,17 * * *", times = TRUE), "every 12 hours at 05:30, 17:30 UTC")
  expect_equal(says("0 0,6,12,18 * * *", times = TRUE), "every 6 hours at 00:00, 06:00, 12:00, 18:00 UTC")
  expect_equal(says("0 */6 * * *"), "every 6 hours")
  expect_equal(says("0 6,8 * * *"), "2 times a day")
  expect_equal(says("0 * * * *", times = TRUE), "every hour")
  expect_equal(says("0 6 */5 * *"), "every 5 days")
})

test_that("a line it cannot read is 'on a schedule', never a guess", {
  for (cron in list(NA_character_, "", "0 6", "0 6 1-7 * *", "0 6 * * 1", "0 6 1 1 *", "*/5 * * * *",
                    "0 25 * * *", "0 6-8 * * *", "0 6,18 */2 * *", "0 6 */0 * *", "x y z * *")) {
    expect_equal(cron_in_words(cron), "on a schedule", info = cron)
    expect_equal(cron_in_words(cron, times = TRUE), "on a schedule", info = cron)
  }
})

test_that("the cron line is read from the workflow, as the YAML parser reads it", {
  parsed <- workflow_triggers(read_workflow("data-update.yml"))$schedule[[1]]$cron
  expect_equal(buoy_update_cron(workflow_file("data-update.yml")), parsed)
  expect_equal(buoy_update_cron(), parsed) # found without being told where
  f <- withr::local_tempfile(lines = c("on:", "  schedule:", "    # - cron: '1 1 * * *'",
                                       "    - cron: 0 7 * * *  # each morning"))
  expect_equal(buoy_update_cron(f), "0 7 * * *")
  expect_equal(buoy_update_cron(file.path(tempdir(), "absent.yml")), NA_character_)
  expect_equal(buoy_update_cron(withr::local_tempfile(lines = "on: push")), NA_character_)
})

test_that("the API states the real schedule, and follows a changed one", {
  yml <- workflow_file("data-update.yml")
  skip_if_not(file.exists(yml), "source tree not available")
  said <- "Scheduled for every second day (odd days of the month) at 06:00 UTC, often starts several hours later"
  target <- function(path) {
    eval_target("plan_api.R", "plan_api", "api_update_schedule", list(src_ci_workflow = path))
  }
  expect_equal(target(yml), said)
  expect_equal(generate_api_sources()$data$update_frequency, said)
  changed <- withr::local_tempfile(lines = sub("0 6 */2 * *", "0 9 * * *", readLines(yml), fixed = TRUE))
  expect_equal(target(changed), "Scheduled for every day at 09:00 UTC, often starts several hours later")
  # an installed package has no workflow file: no time is invented
  expect_equal(buoy_update_text(NA_character_), "On a schedule")
})

test_that("the storm email follows a changed schedule", {
  skip_if_not_installed("blastula")
  local_mocked_bindings(buoy_update_cron = function(...) "0 9 * * *")
  fc <- data.frame(station_id = "M2", time = Sys.time() + 3600 * 1:24, wind_speed_kn = 52,
                   wind_gust_kn = 60, forecast_fetched_at = Sys.time())
  withr::local_envvar(c(STORM_ALERT_THRESHOLD_KNOTS = NA))
  html <- paste(as.character(create_storm_alert_email(detect_storm_events(fc), all_forecasts = fc)), collapse = "")
  expect_match(html, "buoy data update scheduled for every day at 09:00 UTC, often starts", fixed = TRUE)
  expect_no_match(html, "every second day", fixed = TRUE)
})

test_that("the storm email names the storm check's own schedule, and says that it runs late", {
  skip_if_not_installed("blastula")
  cron <- workflow_triggers(read_workflow("storm-alert.yml"))$schedule[[1]]$cron
  expect_equal(buoy_update_cron(workflow = "storm-alert.yml"), cron)
  fc <- data.frame(station_id = "M2", time = Sys.time() + 3600 * 1:24, wind_speed_kn = 52,
                   wind_gust_kn = 60, forecast_fetched_at = Sys.time())
  withr::local_envvar(c(STORM_ALERT_THRESHOLD_KNOTS = NA))
  html <- paste(as.character(create_storm_alert_email(detect_storm_events(fc), all_forecasts = fc)), collapse = "")
  expect_match(html, paste0(
    "Storm check: scheduled for ", cron_in_words(cron, times = TRUE), ", often starts several hours later"
  ), fixed = TRUE)
  expect_no_match(html, "daily at", fixed = TRUE)
})

test_that("nothing published types a schedule of its own", {
  root <- test_path("..", "..")
  skip_if_not(dir.exists(file.path(root, "vignettes")), "source tree not available")
  files <- c(
    list.files(file.path(root, "R"), "\\.R$", full.names = TRUE),
    list.files(file.path(root, "R", "tar_plans"), "\\.R$", full.names = TRUE),
    list.files(file.path(root, "vignettes"), "\\.qmd$", full.names = TRUE),
    file.path(root, "README.qmd"), workflow_file("data-update.yml")
  )
  typed <- "(updat|built|refresh)[^.]{0,40}(daily|hourly|every (day|hour|[0-9]+ hours|second day|other day))|6-hourly|every 6 hours \\("
  expect_true(all(grepl(typed, c("Updated every 6 hours", "updated 6-hourly by CI",
                                 "Data updates: Every 6 hours via", "updated daily from ERDDAP"),
                        ignore.case = TRUE))) # positive control
  hits <- unlist(lapply(files, function(f) {
    l <- readLines(f, warn = FALSE)
    at <- setdiff(grep(typed, l, ignore.case = TRUE), grep("^\\s*#( |$)", l))
    if (length(at)) paste0(basename(f), ":", at, ": ", trimws(l[at]))
  }))
  expect_equal(as.character(hits), character())
})
