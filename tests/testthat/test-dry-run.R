# Dry-run guard for the pipeline's two mail-sending targets.
#
# data-update.yml sets IRISHBUOYS_DRY_RUN and also withholds the Gmail
# secrets. This is the second lock: even if a credential reached the process,
# a dry run must not be able to send.

test_that("ib_dry_run() is off when unset or exactly 'false', on otherwise", {
  off <- list(NA_character_, "", "false", "FALSE", " false ")
  for (v in off) {
    withr::with_envvar(c(IRISHBUOYS_DRY_RUN = v), {
      expect_false(ib_dry_run(), info = paste0("value: [", v, "]"))
    })
  }
  # Anything else is a dry run, including values nobody planned for.
  for (v in c("true", "TRUE", "1", "yes", "banana", "0")) {
    withr::with_envvar(c(IRISHBUOYS_DRY_RUN = v), {
      expect_true(ib_dry_run(), info = paste0("value: [", v, "]"))
    })
  }
})

test_that("Gmail credentials are withheld in a dry run, passed through otherwise", {
  env <- c(GMAIL_USERNAME = "someone@example.org", GMAIL_APP_PASSWORD = "pw")
  withr::with_envvar(c(env, IRISHBUOYS_DRY_RUN = "true"), {
    expect_identical(ib_gmail_user(), "")
    expect_identical(ib_gmail_pass(), "")
  })
  withr::with_envvar(c(env, IRISHBUOYS_DRY_RUN = "false"), {
    expect_identical(ib_gmail_user(), "someone@example.org")
    expect_identical(ib_gmail_pass(), "pw")
  })
  withr::with_envvar(c(env, IRISHBUOYS_DRY_RUN = NA_character_), {
    expect_identical(ib_gmail_user(), "someone@example.org")
  })
})

plan_dir <- function() testthat::test_path("..", "..", "R", "tar_plans")

test_that("the mail targets read credentials only through the guarded helpers", {
  for (f in c("plan_email_report.R", "plan_storm_alert.R")) {
    path <- file.path(plan_dir(), f)
    skip_if_not(file.exists(path), "plan files are not in this checkout")
    code <- readLines(path, warn = FALSE)
    code <- code[!grepl("^\\s*#", code)]
    expect_false(any(grepl("Sys.getenv\\(\"GMAIL_", code)), info = f)
    expect_true(any(grepl("ib_gmail_user\\(\\)", code)), info = f)
  }
})

# Evaluate the real command of one target with stubbed upstream values.
eval_target <- function(plan_file, plan_name, target, stubs) {
  skip_if_not_installed("targets")
  path <- file.path(plan_dir(), plan_file)
  skip_if_not(file.exists(path), "plan files are not in this checkout")
  env <- new.env(parent = globalenv())
  sys.source(path, env)
  tgt <- Filter(function(t) identical(t$settings$name, target), env[[plan_name]])
  stopifnot(length(tgt) == 1L)
  expr <- tgt[[1]]$command$expr[[1]]
  eval(expr, list2env(stubs, parent = asNamespace("irishbuoys")))
}

test_that("email_sent does not error without Gmail secrets: it saves a preview", {
  stubs <- list(
    email_summary_data = list(
      ingestion_stats = data.frame(station_id = "M3", latest = Sys.time())
    ),
    email_html = htmltools::HTML("<p>preview body</p>")
  )
  withr::with_envvar(
    c(GMAIL_USERNAME = NA_character_, GMAIL_APP_PASSWORD = NA_character_,
      IRISHBUOYS_DRY_RUN = "true"), {
      res <- eval_target("plan_email_report.R", "plan_email_report", "email_sent", stubs)
      expect_equal(res$status, "preview")
      expect_true(file.exists(res$preview))
    }
  )
})

test_that("email_sent cannot send in a dry run even when credentials are present", {
  stubs <- list(
    email_summary_data = list(
      ingestion_stats = data.frame(station_id = "M3", latest = Sys.time())
    ),
    email_html = htmltools::HTML("<p>preview body</p>")
  )
  withr::with_envvar(
    c(GMAIL_USERNAME = "someone@example.org", GMAIL_APP_PASSWORD = "pw",
      IRISHBUOYS_DRY_RUN = "true"), {
      res <- eval_target("plan_email_report.R", "plan_email_report", "email_sent", stubs)
      expect_equal(res$status, "preview") # never "sent", never an SMTP attempt
    }
  )
})

test_that("storm_alert_sent cannot send in a dry run even when credentials are present", {
  skip_if_not_installed("blastula")
  events <- data.frame(
    station_id = "M3", beaufort = 9L, time = Sys.time(),
    stringsAsFactors = FALSE
  )
  stubs <- list(
    storm_events = events,
    storm_station_info = data.frame(station_id = "M3"),
    storm_forecasts = events,
    met_warnings = NULL,
    forecast_rogue_summary = NULL,
    create_storm_alert_email = function(...) htmltools::HTML("<p>storm</p>")
  )
  withr::with_envvar(
    c(GMAIL_USERNAME = "someone@example.org", GMAIL_APP_PASSWORD = "pw",
      IRISHBUOYS_DRY_RUN = "true"), {
      res <- eval_target("plan_storm_alert.R", "plan_storm_alert", "storm_alert_sent", stubs)
      expect_equal(res$status, "preview")
    }
  )
})
