# data-update.yml: an email that was refused or failed is reported.
#   update-data   step `email` reads the status and publishes it as a job output
#   email-alert   a small job with issues: write runs scripts/email_alert.sh
# The script runs here for real, with a fake `gh` first on PATH.

run_email_alert <- function(status, reason = "r", open_issue = FALSE) {
  skip_on_os("windows")
  if (!nzchar(Sys.which("jq"))) skip("jq is not installed")
  script <- testthat::test_path("..", "..", "scripts", "email_alert.sh")
  skip_if_not(dir.exists(dirname(script)), "scripts/ is not in this checkout")
  bin <- withr::local_tempdir()
  log <- file.path(bin, "calls.log")
  body <- file.path(bin, "body.txt")
  issues <- if (open_issue) {
    '[{"number":7,"author":{"login":"app/github-actions"}}]'
  } else {
    "[]"
  }
  writeLines(c(
    "#!/usr/bin/env bash",
    sprintf('echo "$@" >> %s', shQuote(log)),
    "jqexpr=''; prev=''",
    'for a in "$@"; do',
    '  if [ "$prev" = "--jq" ]; then jqexpr="$a"; fi',
    sprintf('  if [ "$prev" = "--body-file" ]; then cat "$a" > %s; fi', shQuote(body)),
    '  prev="$a"',
    "done",
    sprintf("if [ \"$1 $2\" = 'issue list' ]; then echo '%s' | jq -r \"$jqexpr\"; fi", issues),
    "if [ \"$1 $2\" = 'issue view' ]; then echo false; fi",
    "exit 0"
  ), file.path(bin, "gh"))
  Sys.chmod(file.path(bin, "gh"), "0755")
  out <- withr::with_envvar(c(
    PATH = paste0(bin, ":", Sys.getenv("PATH")), RUNNER_TEMP = bin,
    GITHUB_REPOSITORY = "o/r", GITHUB_SERVER_URL = "https://example.org", GITHUB_RUN_ID = "1",
    GITHUB_STEP_SUMMARY = file.path(bin, "summary.md"),
    EMAIL_STATUS = status, EMAIL_REASON = reason
  ), suppressWarnings(system2("bash", shQuote(normalizePath(script)), stdout = TRUE, stderr = TRUE)))
  list(
    exit = attr(out, "status") %||% 0L, out = out,
    calls = if (file.exists(log)) readLines(log) else character(),
    body = if (file.exists(body)) readLines(body) else character()
  )
}

test_that("a refused, failed, missing or unknown email raises an error and an issue", {
  for (status in c("blocked_stale", "error", "preview", "not_run", "unknown", "", "banana")) {
    res <- run_email_alert(status)
    expect_equal(res$exit, 0L, info = status)
    expect_true(any(grepl("^::error", res$out)), info = status)
    expect_true(any(grepl("^issue create .*--label email-not-sent,bug", res$calls)), info = status)
    expect_false(any(grepl("^issue close", res$calls)), info = status)
  }
})

test_that("the issue says why, and text in the reason is not run as shell code", {
  res <- run_email_alert("blocked_stale", "3 of 5 stations $(touch pwned) `id`")
  expect_true(any(grepl("3 of 5 stations $(touch pwned) `id`", res$body, fixed = TRUE)))
  # a refusal and a failed send do not read the same
  expect_false(identical(res$body[1], run_email_alert("error", "x")$body[1]))
})

test_that("a sent email closes the open issue and raises nothing", {
  res <- run_email_alert("sent", open_issue = TRUE)
  expect_equal(res$exit, 0L)
  expect_true(any(grepl("^issue close 7", res$calls)))
  expect_false(any(grepl("::error", res$out, fixed = TRUE)))
  expect_false(any(grepl("^issue create", run_email_alert("sent")$calls)))
})

# ---- the wiring ----

test_that("the status reaches a job of its own that a dry run never starts", {
  wf <- read_workflow("data-update.yml")
  step <- Filter(function(s) identical(s$id, "email"), workflow_steps(wf, "update-data"))
  expect_length(step, 1L)
  expect_match(step[[1]]$run, "scripts/email_status.R", fixed = TRUE)
  expect_true(step[[1]][["continue-on-error"]]) # the site deploys whatever this step does
  outputs <- wf$jobs[["update-data"]]$outputs
  expect_equal(outputs$email_status, "${{ steps.email.outputs.status }}")
  expect_equal(outputs$email_reason, "${{ steps.email.outputs.reason }}")

  job <- wf$jobs[["email-alert"]]
  expect_equal(job$permissions, list(contents = "read", issues = "write"))
  expect_match(job[["if"]], "needs.mode.outputs.dry_run == 'false'", fixed = TRUE)
  expect_match(job[["if"]], "always()", fixed = TRUE) # also when a later step failed
  expect_setequal(unlist(job$needs), c("mode", "update-data"))
  alert <- Filter(function(s) grepl("email_alert.sh", s$run %||% "", fixed = TRUE), job$steps)
  expect_length(alert, 1L)
  # through the environment, never pasted into the shell text
  expect_equal(alert[[1]]$env$EMAIL_STATUS, "${{ needs.update-data.outputs.email_status }}")
  expect_equal(alert[[1]]$env$EMAIL_REASON, "${{ needs.update-data.outputs.email_reason }}")
  expect_no_match(alert[[1]]$run, "${{", fixed = TRUE)
  expect_false("email-alert" %in% unlist(wf$jobs[["deploy-pages"]]$needs))
})

test_that("the freshness step runs the shared rule and carries no rule of its own", {
  wf <- read_workflow("data-update.yml")
  step <- Filter(
    function(s) identical(s$name, "Verify email data freshness"),
    workflow_steps(wf, "update-data")
  )
  expect_length(step, 1L)
  expect_match(step[[1]]$run, "scripts/check_email_freshness.R", fixed = TRUE)
  expect_no_match(step[[1]]$run, "difftime", fixed = TRUE)
})
