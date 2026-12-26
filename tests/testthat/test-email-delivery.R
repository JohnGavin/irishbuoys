# What happened to the weekly email, and does anybody hear about it?
# The real `email_sent` target runs here with a recorder in place of the mail
# server; the scripts of data-update.yml run on a real targets store.

# `last` is the date of the last weekly email, as data-update.yml reads it
run_email_target <- function(ages, last = "none", period = weekly_email_cover(last)[c("start", "end")]) {
  withr::local_envvar(WEEKLY_EMAIL_LAST_SENT = last)
  suppressWarnings(suppressMessages(eval_target(
    "plan_email_report.R", "plan_email_report", "email_sent",
    list(
      email_summary_data = list(ingestion_stats = if (length(ages)) ages_stats(ages), period = period),
      email_html = htmltools::HTML("<p>body</p>")
    )
  )))
}

# ---- the gate in email_sent ----

test_that("fresh data is sent, once", {
  sends <- local_mail_recorder()
  res <- run_email_target(c(10, 10, 10, 10, 10))
  expect_equal(res$status, "sent")
  expect_equal(sends(), 1L)
})

test_that("one silent station does not stop the email", {
  sends <- local_mail_recorder()
  expect_equal(run_email_target(c(10, 10, 6500, 10, 10))$status, "sent")
  expect_equal(sends(), 1L)
})

test_that("stale data is refused: nothing is sent and the pipeline goes on", {
  sends <- local_mail_recorder()
  for (ages in list(c(200, 200, 6500, 10, 10), rep(500, 5), numeric())) {
    res <- run_email_target(ages) # an error here would stop the site too
    expect_equal(res$status, "blocked_stale")
    expect_true(nzchar(res$reason))
  }
  expect_equal(sends(), 0L)
})

test_that("a mail server that refuses gives the status error, not a failed pipeline", {
  sends <- local_mail_recorder(fail = "535 Username and Password not accepted: someone@example.org")
  res <- run_email_target(c(10, 10, 10, 10, 10))
  expect_equal(res$status, "error")
  expect_equal(sends(), 1L)
})

test_that("an email that is not due, or whose last date is unknown, is not sent", {
  sends <- local_mail_recorder()
  today <- format(Sys.time(), "%Y-%m-%d", tz = "UTC")
  res <- run_email_target(rep(10, 5), last = today)
  expect_equal(res$status, "not_due")
  # stale data in a week without an email is not a refused email
  expect_equal(run_email_target(rep(500, 5), last = today)$status, "not_due")
  for (last in c("unknown", "", "2099-01-01")) {
    res <- run_email_target(rep(10, 5), last = last)
    expect_equal(res$status, "held_unknown", info = last)
    expect_true(nzchar(res$reason))
  }
  expect_equal(sends(), 0L)
})

test_that("a report for other days than those due now is held, so no day is lost at midnight", {
  sends <- local_mail_recorder()
  last <- format(utc_today() - 9, "%Y-%m-%d")
  right <- weekly_email_cover(last)[c("start", "end")]
  # made just before midnight UTC, or left from an earlier run, or for 7 days only
  for (wrong in list(lapply(right, `-`, 1), list(start = right$end - 6, end = right$end), NULL)) {
    res <- run_email_target(rep(10, 5), last = last, period = wrong)
    expect_equal(res$status, "held_period")
    expect_true(nzchar(res$reason))
  }
  expect_equal(sends(), 0L)
  expect_equal(run_email_target(rep(10, 5), last = last)$status, "sent")
  expect_equal(sends(), 1L)
})

test_that("the subject gives the days of the report", {
  subjects <- character()
  local_mail_recorder()
  local_mocked_bindings(smtp_send = function(..., subject) subjects <<- c(subjects, subject), .package = "blastula")
  run_email_target(rep(10, 5), last = format(utc_today() - 9, "%Y-%m-%d"))
  expect_equal(subjects, paste0("Irish Buoy Network Report: 9 days to ", format(utc_today() - 1, "%B %d, %Y")))
})

test_that("a dry run renders the preview whatever the record says, and sends nothing", {
  sends <- local_mail_recorder()
  withr::local_envvar(IRISHBUOYS_DRY_RUN = "true")
  for (last in c("none", "unknown", format(Sys.time(), "%Y-%m-%d", tz = "UTC"))) {
    expect_equal(run_email_target(rep(10, 5), last = last)$status, "preview", info = last)
  }
  expect_equal(sends(), 0L)
})

# ---- one rule for "stale" ----

test_that("the freshness verdict separates healthy, one silent, most stale and all stale", {
  verdict <- function(ages) email_freshness(ages_stats(ages))$verdict
  expect_equal(verdict(c(10, 10, 10, 10, 10)), "fresh")
  expect_equal(verdict(c(10, 10, 6500, 10, 10)), "some_stale")
  expect_equal(verdict(c(480, 480, 6500, 10, 10)), "most_stale")
  expect_equal(verdict(c(480, 480, 6500, 480, 480)), "all_stale")
  expect_equal(email_freshness(NULL)$verdict, "no_data")
  expect_equal(email_freshness(ages_stats(numeric()))$verdict, "no_data")
})

test_that("the guard refuses exactly when the verdict says so", {
  refused <- function(ages) {
    inherits(
      tryCatch(suppressWarnings(validate_email_freshness(ages_stats(ages))), error = identity),
      "error"
    )
  }
  for (n_stale in 0:5) {
    ages <- c(rep(480, n_stale), rep(10, 5 - n_stale))
    expect_equal(refused(ages), email_freshness(ages_stats(ages))$refused, info = n_stale)
  }
})

# ---- the status that leaves the pipeline ----

test_that("only a result of this run counts, whatever it says", {
  withr::local_envvar(c(GITHUB_RUN_ID = "77", GITHUB_RUN_ATTEMPT = "2", WEEKLY_EMAIL_LAST_SENT = "none"))
  now <- as.POSIXct("2026-12-26 23:59:30", tz = "UTC")
  got <- function(...) email_delivery_status(list(..., reason = "r", time = now, run = "77-2"))
  expect_equal(got(status = "sent")[c("status", "sent_on")], list(status = "sent", sent_on = "2026-12-26"))
  for (s in c("not_due", "held_unknown", "held_period", "blocked_stale", "error", "preview")) {
    expect_equal(got(status = s)[c("status", "sent_on")], list(status = s, sent_on = ""), info = s)
    # left in the cache by an earlier run, or by an earlier attempt
    for (run in list("76-1", "77-1", NULL)) {
      old <- list(status = s, reason = "r", time = now, run = run)
      expect_equal(email_delivery_status(old)$status, "not_run", info = s)
    }
  }
  expect_equal(email_delivery_status(list(status = "sent", time = now, run = "76-1"))$status, "not_run")
  # sent, but the day is lost: it cannot be recorded, so it is not called sent
  expect_equal(email_delivery_status(list(status = "sent", run = "77-2"))$status, "unknown")
  for (odd in list(NULL, "sent", list(), list(status = NA), list(status = "banana", run = "77-2"))) {
    expect_equal(email_delivery_status(odd)$status, "unknown")
  }
})

test_that("a run that failed before the email in a week without one is 'not_due', not a failure", {
  withr::local_envvar(c(GITHUB_RUN_ID = "77", WEEKLY_EMAIL_LAST_SENT = format(Sys.time(), "%Y-%m-%d", tz = "UTC")))
  expect_equal(email_delivery_status(NULL)$status, "not_due")
  expect_equal(email_delivery_status(list(status = "sent", time = Sys.time(), run = "1-1"))$status, "not_due")
  withr::local_envvar(WEEKLY_EMAIL_LAST_SENT = "unknown")
  expect_equal(email_delivery_status(NULL)$status, "unknown")
})

test_that("the reason is one line and never repeats the mail server's words", {
  now <- Sys.time()
  err <- email_delivery_status(
    list(status = "error", error = "535 refused for someone@example.org\nline 2", time = now,
         run = weekly_email_run_id())
  )
  expect_no_match(err$reason, "example.org", fixed = TRUE) # goes into a public issue
  local_mail_recorder()
  blocked <- email_delivery_status(run_email_target(rep(500, 5)))
  expect_match(blocked$reason, "ALL stations", fixed = TRUE)
  expect_match(blocked$reason, "M2, M3, M4, M5, M6", fixed = TRUE)
  expect_no_match(blocked$reason, "\n", fixed = TRUE)
})

# ---- the scripts data-update.yml runs ----

# A targets store that holds the given values of email_sent / email_summary_data
email_store <- function(sent, stats, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  saveRDS(list(sent = sent, summary = list(ingestion_stats = stats)), file.path(dir, "v.rds"))
  writeLines(c(
    "library(targets)",
    "list(",
    "  tar_target(email_sent, readRDS('v.rds')$sent),",
    "  tar_target(email_summary_data, readRDS('v.rds')$summary)",
    ")"
  ), file.path(dir, "_targets.R"))
  withr::with_dir(dir, targets::tar_make(reporter = "silent"))
  file.path(dir, "_targets")
}

run_email_script <- function(script, store) {
  withr::local_envvar(WEEKLY_EMAIL_LAST_SENT = "none")
  path <- testthat::test_path("..", "..", "scripts", script)
  skip_if_not(dir.exists(dirname(path)), "scripts/ is not in this checkout")
  out <- withr::local_tempfile(.local_envir = parent.frame())
  log <- suppressWarnings(system2(
    file.path(R.home("bin"), "Rscript"), c(shQuote(normalizePath(path)), "--store", shQuote(store)),
    stdout = TRUE, stderr = TRUE,
    env = c(
      paste0("GITHUB_OUTPUT=", out),
      paste0("IRISHBUOYS_ROOT=", shQuote(normalizePath(testthat::test_path("..", ".."))))
    )
  ))
  list(
    exit = attr(log, "status") %||% 0L, log = log,
    outputs = if (file.exists(out)) readLines(out) else character()
  )
}

test_that("email_status.R hands the status and reason to the workflow", {
  skip_if_not_installed("targets")
  now <- Sys.time()
  blocked <- run_email_script("email_status.R", email_store(
    list(status = "blocked_stale", reason = "ALL stations\nhave stale data", time = now,
         run = weekly_email_run_id()),
    ages_stats(rep(500, 5))
  ))
  expect_equal(blocked$exit, 0L)
  expect_equal(blocked$outputs, c("status=blocked_stale", "reason=ALL stations have stale data", "sent_on="))

  sent <- run_email_script("email_status.R", email_store(
    list(status = "sent", to = "someone@example.org", time = now, run = weekly_email_run_id()),
    ages_stats(rep(5, 5))
  ))
  expect_equal(sent$outputs[c(1, 3)],
               c("status=sent", paste0("sent_on=", format(now, "%Y-%m-%d", tz = "UTC"))))
  expect_no_match(paste(c(sent$log, sent$outputs), collapse = " "), "example.org", fixed = TRUE)

  none <- run_email_script("email_status.R", withr::local_tempdir())
  expect_equal(none$exit, 0L) # the site must still deploy
  expect_equal(none$outputs[1], "status=unknown")
})

test_that("check_email_freshness.R warns for stale data and not for one silent station", {
  skip_if_not_installed("targets")
  run <- function(ages) {
    run_email_script("check_email_freshness.R", email_store(list(status = "sent"), ages_stats(ages)))
  }
  one_silent <- run(c(10, 10, 6500, 10, 10))
  old <- run(c(480, 480, 6500, 480, 480))
  expect_false(any(grepl("::warning", one_silent$log, fixed = TRUE)))
  expect_true(any(grepl("M4", one_silent$log, fixed = TRUE)))
  expect_true(any(grepl("::warning.*all 5 stations", old$log)))
  expect_equal(c(one_silent$exit, old$exit), c(0L, 0L)) # a warning does not stop the site
})
