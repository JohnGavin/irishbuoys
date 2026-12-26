# The storm alert must not say "no storm" when it could not look, must not
# mail an old forecast as a new one, and must say what the numbers are.
# No test here uses the network.

# A 24-hour forecast for the given stations, fetched `age_h` hours ago
station_fc <- function(ids, wind = 20, age_h = 0) {
  dplyr::bind_rows(lapply(ids, function(s) {
    tibble::tibble(
      station_id = s, time = Sys.time() + 3600 * seq_len(24),
      wind_speed_kn = wind, wind_gust_kn = wind + 10, hours_asked = 24,
      forecast_fetched_at = Sys.time() - age_h * 3600
    )
  }))
}

send_with <- function(fc, ...) {
  withr::local_envvar(c(STORM_ALERT_THRESHOLD_KNOTS = NA))
  local_mocked_bindings(
    fetch_all_forecasts = function(...) fc,
    fetch_met_eireann_warnings = function(...) NULL
  )
  suppressMessages(send_storm_alert(dry_run = TRUE, ...))
}

alert_html <- function(fc, ...) {
  withr::local_envvar(c(STORM_ALERT_THRESHOLD_KNOTS = NA))
  email <- create_storm_alert_email(detect_storm_events(fc), all_forecasts = fc, ...)
  paste(as.character(email), collapse = "")
}

# ---- stations without a forecast ----

test_that("no storm among the stations that answered is 'incomplete', not 'no_storms'", {
  res <- send_with(station_fc(c("M2", "M3", "M5")))
  expect_equal(res$status, "incomplete")
  expect_equal(res$stations_missing, c("M4", "M6"))
  expect_equal(res$n_storms, 0)
  # a station that answered with no wind values is missing too
  fc <- station_fc(all_station_ids())
  fc$wind_speed_kn[fc$station_id == "M6"] <- NA
  expect_equal(send_with(fc)$stations_missing, "M6")
})

test_that("every station answered and none is stormy: no_storms", {
  res <- send_with(station_fc(all_station_ids()))
  expect_equal(res$status, "no_storms")
  expect_equal(res$stations_missing, character())
})

test_that("a storm with a station missing is still sent, and the email names the station", {
  skip_if_not_installed("blastula")
  fc <- station_fc(c("M2", "M3", "M5", "M6"), wind = 52)
  res <- send_with(fc)
  expect_equal(res$status, "preview")
  expect_equal(res$stations_missing, "M4")
  html <- paste(readLines(res$preview_file, warn = FALSE), collapse = " ")
  expect_match(html, "No complete forecast for M4", fixed = TRUE)
  expect_no_match(alert_html(station_fc(all_station_ids(), wind = 52)), "No complete forecast for", fixed = TRUE)
})

# ---- a forecast with too few hours ----

# The answer of Open-Meteo to a request for 7 days, for every station; `f` changes
# the wind, the gusts or the number of hours of M4
week_answer <- function(f = identity) {
  hours <- format(as.POSIXct("2026-12-25", tz = "UTC") + 3600 * 0:167, "%Y-%m-%dT%H:%M")
  full <- list(time = as.list(hours), wind_speed_10m = as.list(rep(20, 168)),
               wind_gusts_10m = as.list(rep(30, 168)))
  m4 <- get_station_info()
  m4 <- m4$lat[m4$station_id == "M4"]
  function(req) {
    is_m4 <- abs(as.numeric(httr2::url_parse(req$url)$query$latitude) - m4) < 0.001
    # NULL is an hour without a value, which the service sends as null
    body <- jsonlite::toJSON(list(hourly = if (is_m4) f(full) else full), auto_unbox = TRUE, null = "null")
    httr2::response(headers = "Content-Type: application/json", body = charToRaw(body))
  }
}

check_with <- function(f) {
  withr::local_envvar(c(STORM_ALERT_THRESHOLD_KNOTS = NA, STORM_ALERT_GUST_THRESHOLD_KNOTS = NA))
  local_mocked_bindings(fetch_met_eireann_warnings = function(...) NULL)
  httr2::with_mocked_responses(week_answer(f), suppressMessages(send_storm_alert(dry_run = TRUE)))
}

only_first <- function(series, n) {
  function(h) {
    h[[series]][seq_len(168) > n] <- list(NULL)
    h
  }
}

test_that("a forecast for 24 of the 168 hours is not a complete one", {
  expect_equal(check_with(identity)$status, "no_storms")
  for (series in c("wind_speed_10m", "wind_gusts_10m")) {
    res <- check_with(only_first(series, 24))
    expect_equal(res$status, "incomplete", info = series)
    expect_equal(res$stations_missing, "M4", info = series)
  }
  # the service answers with fewer hours and no nulls
  short <- check_with(function(h) lapply(h, function(x) x[1:24]))
  expect_equal(short[c("status", "stations_missing")], list(status = "incomplete", stations_missing = "M4"))
})

test_that("a few missing hours do not lose a station; the limit is one share of the hours asked for", {
  expect_equal(.storm_forecast_min_hours_share, 0.9)
  expect_equal(formals(fetch_all_forecasts)$forecast_days, .storm_forecast_days)
  for (series in c("wind_speed_10m", "wind_gusts_10m")) {
    expect_equal(check_with(only_first(series, 167))$status, "no_storms", info = series)
    expect_equal(check_with(only_first(series, 152))$status, "no_storms", info = series) # 90.5%
    expect_equal(check_with(only_first(series, 151))$status, "incomplete", info = series) # 89.9%
  }
  # the same hour twice is one hour
  fc <- station_fc("M2")
  expect_equal(stations_without_forecast(rbind(fc[1:12, ], fc[1:12, ]), data.frame(station_id = "M2")), "M2")
  # a table that does not say how many hours were asked for: the usual 7 days
  fc$hours_asked <- NULL
  expect_no_warning(got <- stations_without_forecast(fc, data.frame(station_id = "M2")))
  expect_equal(got, "M2")
})

test_that("a storm in the hours that did come is still an alert, and the station is named", {
  skip_if_not_installed("blastula")
  res <- check_with(function(h) {
    h$wind_speed_10m[[5]] <- 55
    only_first("wind_speed_10m", 24)(h)
  })
  expect_equal(res$status, "preview")
  expect_equal(res[c("n_storms", "stations_affected", "stations_missing")],
               list(n_storms = 1L, stations_affected = "M4", stations_missing = "M4"))
  html <- paste(readLines(res$preview_file, warn = FALSE), collapse = " ")
  expect_match(html, "No complete forecast for M4", fixed = TRUE)
  expect_match(html, "fewer than 90% of the hours asked for", fixed = TRUE)
})

# ---- the workflow ----

# Run the real script of the `alert` step with a stand-in for nix-shell, which
# leaves the files that the R code in the step would leave.
run_alert_step <- function(status, n_storms, missing = "") {
  skip_on_os("windows")
  wf <- read_workflow("storm-alert.yml")
  step <- Filter(function(s) identical(s$id, "alert"), workflow_steps(wf, "storm-check"))[[1]]
  dir <- withr::local_tempdir()
  writeLines(c(
    "#!/usr/bin/env bash",
    if (is.null(status)) {
      "exit 1" # R stopped before it wrote anything
    } else {
      c(paste("echo", status, "> storm_status.txt"),
        paste("echo", n_storms, "> storm_count.txt"),
        paste("echo", shQuote(missing), "> storm_missing.txt"))
    }
  ), file.path(dir, "nix-shell"))
  Sys.chmod(file.path(dir, "nix-shell"), "0755")
  writeLines(step$run, file.path(dir, "step.sh"))
  out <- withr::with_dir(dir, withr::with_envvar(
    c(PATH = paste0(dir, ":", Sys.getenv("PATH")), GITHUB_OUTPUT = file.path(dir, "out")),
    suppressWarnings(system2("bash", c("-e", "step.sh"), stdout = TRUE, stderr = TRUE))
  ))
  list(exit = attr(out, "status") %||% 0L, log = out, outputs = readLines(file.path(dir, "out")))
}

test_that("an incomplete check fails the workflow step with an error that names the stations", {
  res <- run_alert_step("incomplete", 0, "M4, M6")
  expect_equal(res$exit, 1L)
  expect_true(any(grepl("^::error.*M4, M6", res$log)))
  expect_true("status=incomplete" %in% res$outputs)
  expect_true("storms_detected=false" %in% res$outputs)
})

test_that("a complete check passes; a storm with a missing station warns and goes on", {
  calm <- run_alert_step("no_storms", 0)
  expect_equal(calm$exit, 0L)
  expect_false(any(grepl("^::(error|warning)", calm$log)))
  storm <- run_alert_step("sent", 12, "M4")
  expect_equal(storm$exit, 0L)
  expect_true(any(grepl("^::warning.*M4", storm$log)))
  expect_true("storms_detected=true" %in% storm$outputs)
})

test_that("a storm whose email was not sent turns the job red and says why", {
  # missing Gmail secrets: send_storm_alert() can only save a preview
  res <- run_alert_step("preview", 9)
  expect_equal(res$exit, 1L)
  expect_true(any(grepl("^::error.*NOT sent.*9 storm hours.*Gmail secrets are missing", res$log)))
  # the outputs are there all the same, so the data update still starts
  expect_true(all(c("status=preview", "storms_detected=true") %in% res$outputs))
  # the mail server refused, and a status that the file does not know
  for (status in c("error", "stale_forecast", "surprise")) {
    res <- run_alert_step(status, 9)
    expect_equal(res$exit, 1L, info = status)
    expect_true(any(grepl(paste0("^::error.*", status), res$log)), info = status)
    expect_true("storms_detected=true" %in% res$outputs, info = status)
  }
})

test_that("R code that stops early is an error, not a calm day", {
  res <- run_alert_step(NULL, NULL)
  expect_equal(res$exit, 1L)
  expect_true("status=error" %in% res$outputs)
})

test_that("a storm starts the data update also when its email failed", {
  steps <- workflow_steps(read_workflow("storm-alert.yml"), "storm-check")
  trigger <- Filter(function(s) grepl("gh workflow run data-update.yml", s$run %||% ""), steps)[[1]]
  # without a status function GitHub skips a step after a failed one
  expect_match(trigger[["if"]], "!cancelled()", fixed = TRUE)
  expect_match(trigger[["if"]], "storms_detected == 'true'", fixed = TRUE)
})

test_that("without credentials a storm is a preview locally, and nothing is sent", {
  skip_if_not_installed("blastula")
  sends <- local_mail_recorder()
  withr::local_envvar(c(GMAIL_USERNAME = "", GMAIL_APP_PASSWORD = "", STORM_ALERT_THRESHOLD_KNOTS = NA))
  local_mocked_bindings(
    fetch_all_forecasts = function(...) station_fc(all_station_ids(), wind = 52),
    fetch_met_eireann_warnings = function(...) NULL
  )
  res <- suppressMessages(send_storm_alert())
  expect_equal(res$status, "preview")
  expect_true(file.exists(res$preview_file))
  expect_equal(sends(), 0L)
})

test_that("the R code in the step writes every file the shell part reads", {
  wf <- read_workflow("storm-alert.yml")
  step <- Filter(function(s) identical(s$id, "alert"), workflow_steps(wf, "storm-check"))[[1]]
  # the text between Rscript -e ' and '" is what R gets, with \$ and \" unescaped
  code <- sub("(?s).*Rscript -e '(.*?)'\".*", "\\1", step$run, perl = TRUE)
  code <- gsub("\\\\([$\"])", "\\1", code)
  code <- sub("devtools::load_all()", "", code, fixed = TRUE)
  withr::local_dir(withr::local_tempdir())
  env <- list2env(list(send_storm_alert = function() {
    list(status = "incomplete", n_storms = 0, stations_affected = character(),
         stations_missing = c("M4", "M6"))
  }), parent = asNamespace("irishbuoys"))
  capture.output(eval(parse(text = code), env))
  expect_equal(readLines("storm_status.txt"), "incomplete")
  expect_equal(readLines("storm_count.txt"), "0")
  expect_equal(readLines("storm_missing.txt"), "M4, M6")
})

# ---- the pipeline target ----

run_storm_target <- function(fc) {
  withr::local_envvar(c(STORM_ALERT_THRESHOLD_KNOTS = NA))
  suppressWarnings(suppressMessages(eval_target("plan_storm_alert.R", "plan_storm_alert", "storm_alert_sent", list(
    storm_events = detect_storm_events(fc), storm_station_info = get_station_info(),
    storm_forecasts = fc, met_warnings = NULL, forecast_rogue_summary = NULL
  ))))
}

test_that("the pipeline does not say no_storms when forecasts are missing", {
  sends <- local_mail_recorder()
  expect_equal(run_storm_target(station_fc(all_station_ids()))$status, "no_storms")
  some <- run_storm_target(station_fc(c("M2", "M3")))
  expect_equal(some$status, "incomplete")
  expect_equal(some$stations_missing, c("M4", "M5", "M6"))
  none <- run_storm_target(station_fc(character()) |> dplyr::bind_rows(station_fc("M2")[0, ]))
  expect_equal(none$status, "incomplete")
  expect_equal(sends(), 0L)
})

test_that("an old forecast is never mailed as a new one", {
  skip_if_not_installed("blastula")
  sends <- local_mail_recorder()
  old <- run_storm_target(station_fc(all_station_ids(), wind = 55, age_h = 30))
  expect_equal(old$status, "stale_forecast")
  expect_equal(sends(), 0L)
  # a forecast with no fetch time could be of any age
  undated <- station_fc(all_station_ids(), wind = 55)
  undated$forecast_fetched_at <- NULL
  expect_equal(run_storm_target(undated)$status, "stale_forecast")
  # one old station among fresh ones is enough
  mixed <- dplyr::bind_rows(
    station_fc(c("M2", "M3", "M4", "M5"), wind = 55), station_fc("M6", wind = 55, age_h = 30)
  )
  expect_equal(run_storm_target(mixed)$status, "stale_forecast")
  expect_equal(sends(), 0L)
  expect_equal(run_storm_target(station_fc(all_station_ids(), wind = 55))$status, "sent")
  expect_equal(sends(), 1L)
})

test_that("whatever rebuilds the storm targets also fetches a new forecast", {
  skip_if_not_installed("targets")
  plan <- normalizePath(file.path(plan_dir(), "plan_storm_alert.R"), mustWork = FALSE)
  skip_if_not(file.exists(plan), "plan files are not in this checkout")
  withr::local_dir(withr::local_tempdir())
  # the real plan with small stand-ins for the package functions
  stubs <- c(
    get_station_info = "function() data.frame(station_id = 'M2')",
    fetch_all_forecasts = "function(...) { cat('x', file = 'fetches', append = TRUE); data.frame(station_id = 'M2', t = Sys.time()) }",
    detect_storm_events = "function(...) data.frame(station_id = 'M2')[0, , drop = FALSE]",
    fetch_all_marine_forecasts = "function(...) 1",
    summarise_forecast_rogue_risk = "function(...) 1",
    fetch_met_eireann_warnings = "function(...) 1",
    create_storm_alert_email = "function(...) 1",
    storm_alert_subject = "function(...) 1",
    stations_without_forecast = "function(...) character()",
    storm_forecast_is_stale = "function(...) FALSE",
    ib_gmail_user = "function() ''",
    ib_gmail_pass = "function() ''"
  )
  write_pipeline <- function(fns) {
    writeLines(c(
      "library(targets)",
      paste(names(fns), "<-", fns),
      sprintf("source('%s')", plan),
      "list(tar_target(station_snapshot_file, 1), plan_storm_alert)"
    ), "_targets.R")
  }
  fetches <- function() nchar(paste(readLines("fetches", warn = FALSE), collapse = ""))
  make <- function(fns) {
    write_pipeline(fns)
    targets::tar_make(reporter = "silent")
    fetches()
  }
  n <- make(stubs)
  expect_equal(n, 1L)
  expect_equal(make(stubs), 1L) # nothing changed: no new forecast, so no second email
  for (f in c("detect_storm_events", "create_storm_alert_email", "storm_alert_subject", "summarise_forecast_rogue_risk",
              "fetch_met_eireann_warnings", "fetch_all_marine_forecasts")) {
    changed <- stubs
    changed[[f]] <- sub(") ", ") { NULL; ", paste(changed[[f]], "}"), fixed = TRUE)
    n <- n + 1L
    expect_equal(make(changed), n, info = f)
    n <- make(stubs)
  }
})

# ---- the threshold ----

test_that("only a positive number is a threshold; anything else warns and gives the default", {
  resolve <- function(x) storm_alert_threshold(x)
  withr::local_envvar(c(STORM_ALERT_THRESHOLD_KNOTS = NA))
  for (bad in list(0, -5, NA, NA_real_, NaN, Inf, "34", "abc", c(34, 48), numeric(), TRUE)) {
    expect_warning(got <- resolve(bad), "threshold", info = deparse(bad))
    expect_equal(got, 48, info = deparse(bad))
  }
  expect_silent(expect_equal(resolve(34), 34))
  expect_silent(expect_equal(resolve(NULL), 48))
})

test_that("the environment variable is held to the same rule", {
  for (bad in c("0", "0.0", "-5", "NA", "abc", "48kn", " ", "1e999", strrep("9", 400))) {
    withr::with_envvar(c(STORM_ALERT_THRESHOLD_KNOTS = bad), {
      expect_warning(got <- storm_alert_threshold(), "STORM_ALERT_THRESHOLD_KNOTS", info = bad)
      expect_equal(got, 48, info = bad)
      # so a calm forecast does not raise an alarm
      calm <- suppressWarnings(detect_storm_events(station_fc("M2", wind = 5)))
      expect_equal(nrow(calm), 0L, info = bad)
    })
  }
  withr::with_envvar(c(STORM_ALERT_THRESHOLD_KNOTS = " 34.5 "), {
    expect_silent(expect_equal(storm_alert_threshold(), 34.5))
  })
})

# ---- the wording ----

test_that("the email describes the wind values as Open-Meteo documents them", {
  skip_if_not_installed("blastula")
  html <- alert_html(station_fc(all_station_ids(), wind = 52))
  # https://open-meteo.com/en/docs: wind_speed_10m "Instant",
  # wind_gusts_10m "maximum of the preceding hour"
  expect_no_match(html, "hourly mean", fixed = TRUE)
  expect_match(html, "instantaneous", fixed = TRUE)
  expect_match(html, "maximum of the preceding hour", fixed = TRUE)
})

test_that("the email gives the real schedule of the buoy data", {
  skip_if_not_installed("blastula")
  html <- alert_html(station_fc(all_station_ids(), wind = 52))
  expect_no_match(html, "every 6 hours", fixed = TRUE)
  expect_match(html, "Buoy data update: scheduled for every second day (odd days of the month) at 06:00 UTC", fixed = TRUE)
  expect_match(html, "buoy data update scheduled for every second day", fixed = TRUE)
})
