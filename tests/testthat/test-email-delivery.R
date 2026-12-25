# What happened to the weekly email, and does anybody hear about it?
# The real `email_sent` target runs here with a recorder in place of the mail
# server; the scripts of data-update.yml run on a real targets store.

run_email_target <- function(ages) {
  suppressWarnings(suppressMessages(eval_target(
    "plan_email_report.R", "plan_email_report", "email_sent",
    list(
      email_summary_data = list(ingestion_stats = if (length(ages)) ages_stats(ages)),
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

test_that("only an email that was sent in this run counts as sent", {
  now <- Sys.time()
  status <- function(x) email_delivery_status(x, now = now)$status
  expect_equal(status(list(status = "sent", time = now - 600)), "sent")
  # the target was not run again: an old result is not a new email
  expect_equal(status(list(status = "sent", time = now - 10 * 86400)), "not_run")
  expect_equal(status(list(status = "sent")), "not_run")
  expect_equal(status(list(status = "blocked_stale", reason = "r", time = now)), "blocked_stale")
  expect_equal(status(list(status = "error", error = "x", time = now)), "error")
  expect_equal(status(list(status = "preview", time = now)), "preview")
  for (odd in list(NULL, "sent", list(), list(status = NA), list(status = "banana", time = now))) {
    expect_equal(status(odd), "unknown")
  }
})

test_that("the reason is one line and never repeats the mail server's words", {
  now <- Sys.time()
  err <- email_delivery_status(
    list(status = "error", error = "535 refused for someone@example.org\nline 2", time = now), now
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
    list(status = "blocked_stale", reason = "ALL stations\nhave stale data", time = now),
    ages_stats(rep(500, 5))
  ))
  expect_equal(blocked$exit, 0L)
  expect_equal(blocked$outputs, c("status=blocked_stale", "reason=ALL stations have stale data"))

  sent <- run_email_script("email_status.R", email_store(
    list(status = "sent", to = "someone@example.org", time = now), ages_stats(rep(5, 5))
  ))
  expect_equal(sent$outputs[1], "status=sent")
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
