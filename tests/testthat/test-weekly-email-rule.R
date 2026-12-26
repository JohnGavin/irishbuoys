# The weekly email is sent at most once in 7 days (R/weekly_email_rule.R). The
# record of the last one is a git tag on the remote (scripts/weekly_email_record.sh),
# because a CI runner keeps nothing and the targets cache is not a record.

day <- as.Date("2026-12-26")

# ---- the decision ----

test_that("it is due after 7 days, not before, and when none was ever sent", {
  verdict <- function(last) weekly_email_due(last, today = day)$verdict
  expect_equal(verdict("none"), "due")
  expect_equal(verdict("2026-12-19"), "due")     # exactly 7 days
  expect_equal(verdict("2026-12-20"), "not_due") # 6 days
  expect_equal(verdict("2026-12-26"), "not_due") # a second run on the same day
  expect_equal(verdict("2026-10-01"), "due")     # missed weeks: one email, now
  expect_match(weekly_email_due("2026-12-20", day)$reason, "sent on 2026-12-20.*due from 2026-12-27")
})

test_that("a record that cannot be read is 'unknown', never 'due' or 'not_due'", {
  for (bad in list("unknown", "", NA_character_, NULL, "2026-02-31", "yesterday", "2026-12-27",
                   c("2026-12-01", "2026-12-02"), 20260101)) {
    expect_equal(weekly_email_due(bad, today = day)$verdict, "unknown", info = deparse(bad))
  }
  # nobody asked: a local run, or a step that did not run
  withr::local_envvar(WEEKLY_EMAIL_LAST_SENT = NA)
  expect_equal(weekly_email_due()$verdict, "unknown")
})

# Days on which data-update.yml starts by its cron line (odd days of the month)
cron_days <- function(from = "2026-01-01", to = "2027-12-31") {
  d <- seq(as.Date(from), as.Date(to), by = "day")
  d[as.integer(format(d, "%d")) %% 2L == 1L]
}

simulate_sends <- function(runs, fails = as.Date(character())) {
  last <- "none"
  sent <- as.Date(character())
  for (r in as.list(runs)) {
    if (weekly_email_due(last, today = r)$verdict == "due" && !r %in% fails) {
      sent <- c(sent, r)
      last <- format(r) # only a send that worked is recorded
    }
  }
  sent
}

test_that("over two years of the real schedule no two emails are less than 7 days apart", {
  gaps <- as.integer(diff(simulate_sends(cron_days())))
  expect_true(all(gaps >= 7L))
  expect_lte(max(gaps), 8L)
  # storms start extra runs: still never two in a week
  every_day <- seq(day, day + 60, by = "day")
  expect_equal(unique(as.integer(diff(simulate_sends(rep(every_day, each = 2))))), 7L)
})

test_that("a skipped or failed week goes out at the next run that works", {
  runs <- cron_days("2026-03-01", "2026-04-30")
  usual <- simulate_sends(runs)
  second <- usual[2]
  late <- simulate_sends(runs, fails = second)
  expect_equal(late[2], runs[match(second, runs) + 1L])          # the send failed
  skipped <- simulate_sends(runs[runs != second])
  expect_equal(skipped[2], runs[match(second, runs) + 1L])       # the run did not happen
})

# ---- one home, and text that cannot drift from it ----

test_that("the interval, the days covered and every sentence about them are one number", {
  expect_equal(.weekly_email_days, 7L)
  rule <- weekly_email_rule_text()
  expect_match(rule, "at most once every 7 days", fixed = TRUE)
  expect_match(rule, "covers the 7 days before", fixed = TRUE)
  expect_equal(formals(generate_weekly_summary)$lookback_days, .weekly_email_days)
  root <- test_path("..", "..")
  skip_if_not(file.exists(file.path(root, "README.qmd")), "source tree not available")
  for (f in c("README.qmd", "README.md", "man/create_email_summary.Rd")) {
    text <- gsub("[[:space:]]+", " ", paste(readLines(file.path(root, f), warn = FALSE), collapse = " "))
    expect_match(text, rule, fixed = TRUE, info = f)
  }
  # the pipeline takes the days from the home and types none
  plan <- readLines(file.path(plan_dir(), "plan_email_report.R"))
  expect_equal(sum(grepl("lookback_days = .weekly_email_days", plan, fixed = TRUE)), 1L)
  expect_false(any(grepl("lookback_days = [0-9]", plan)))
})

test_that("the email states the rule, and its period is that many days", {
  skip_if_not_installed("blastula")
  res <- suppressMessages(generate_weekly_summary(db_path = make_obs_db(aged_rows())))
  expect_equal(as.integer(res$period$end - res$period$start) + 1L, .weekly_email_days)
  expect_match(create_email_summary(res)$html_str, weekly_email_rule_text(), fixed = TRUE)
  local_mocked_bindings(.weekly_email_days = 10L)
  expect_match(create_email_summary(res)$html_str, "at most once every 10 days", fixed = TRUE)
})

# ---- the record: the real script against a real (local) remote ----

record_repo <- function(env = parent.frame()) {
  skip_on_os("windows")
  if (!nzchar(Sys.which("git"))) skip("git is not installed")
  dir <- withr::local_tempdir(.local_envir = env)
  # no user or system git settings: a global hook must not run here
  withr::local_envvar(
    c(GIT_CONFIG_GLOBAL = "/dev/null", GIT_CONFIG_SYSTEM = "/dev/null", GIT_DIR = NA,
      GIT_WORK_TREE = NA, GIT_INDEX_FILE = NA),
    .local_envir = env
  )
  git <- function(...) system2("git", c(...), stdout = TRUE, stderr = TRUE)
  git("init", "-q", "--bare", file.path(dir, "remote.git"))
  git("init", "-q", file.path(dir, "work"))
  git("-C", file.path(dir, "work"), "remote", "add", "origin", file.path(dir, "remote.git"))
  dir
}

run_record <- function(repo, ...) {
  script <- test_path("..", "..", "scripts", "weekly_email_record.sh")
  skip_if_not(dir.exists(dirname(script)), "scripts/ is not in this checkout")
  script <- normalizePath(script)
  out <- withr::local_tempfile()
  log <- withr::with_dir(file.path(repo, "work"), withr::with_envvar(
    c(GITHUB_OUTPUT = out, WEEKLY_EMAIL_RETRY_WAIT = "0"),
    suppressWarnings(system2("bash", c(shQuote(script), ...), stdout = TRUE, stderr = TRUE))
  ))
  list(exit = attr(log, "status") %||% 0L, log = log,
       outputs = if (file.exists(out)) readLines(out) else character())
}

test_that("none, then a date, then the newest date: what is recorded is read back", {
  repo <- record_repo()
  first <- run_record(repo, "read")
  expect_equal(first[c("exit", "outputs")], list(exit = 0L, outputs = "last_sent=none"))
  for (d in c("2026-12-19", "2026-12-27", "2026-12-03")) {
    expect_equal(run_record(repo, "record", d)[c("exit", "outputs")], list(exit = 0L, outputs = "recorded=true"))
  }
  expect_equal(run_record(repo, "read")$outputs, "last_sent=2026-12-27")
  # recording the same email twice is not an error
  expect_equal(run_record(repo, "record", "2026-12-27")$outputs, "recorded=true")
  # the tag points at an empty commit, so it carries no file of the repository
  tree <- system2("git", c("-C", file.path(repo, "remote.git"), "ls-tree", "-r",
                           "refs/tags/weekly-email-sent/2026-12-27"), stdout = TRUE)
  expect_length(tree, 0L)
})

test_that("a remote that does not answer is 'unknown' with its own exit code, not 'none'", {
  repo <- record_repo()
  unlink(file.path(repo, "remote.git"), recursive = TRUE)
  read <- run_record(repo, "read")
  expect_equal(read[c("exit", "outputs")], list(exit = 3L, outputs = "last_sent=unknown"))
  expect_true(any(grepl("::warning", read$log, fixed = TRUE)))
  write <- run_record(repo, "record", "2026-12-26")
  expect_equal(write[c("exit", "outputs")], list(exit = 1L, outputs = "recorded=false"))
})

test_that("a tag that is no date is 'unknown', and wrong arguments are a usage error", {
  repo <- record_repo()
  run_record(repo, "record", "2026-12-19")
  git <- function(...) system2("git", c("-C", file.path(repo, "remote.git"), ...), stdout = TRUE)
  git("tag", "weekly-email-sent/test", "refs/tags/weekly-email-sent/2026-12-19")
  read <- run_record(repo, "read")
  expect_equal(read[c("exit", "outputs")], list(exit = 3L, outputs = "last_sent=unknown"))
  for (args in list(character(), "banana", c("record", "today"), "record")) {
    expect_equal(do.call(run_record, as.list(c(repo, args)))$exit, 2L, info = toString(args))
  }
})

# ---- the pipeline itself: the cache is not trusted ----

test_that("a second pipeline run with nothing changed does not reuse 'sent' and does not send", {
  skip_if_not_installed("targets")
  skip_if_not_installed("blastula")
  plan <- normalizePath(file.path(plan_dir(), "plan_email_report.R"), mustWork = FALSE)
  skip_if_not(file.exists(plan), "plan files are not in this checkout")
  sends <- local_mail_recorder()
  withr::local_dir(withr::local_tempdir())
  writeLines(c(
    "library(targets)",
    "generate_weekly_summary <- function(...) list(ingestion_stats = data.frame(station_id = 'M2', latest = Sys.time()))",
    "create_email_summary <- function(...) 'body'",
    sprintf("source('%s', local = TRUE)", plan),
    "list(tar_target(station_snapshot_file, 1), tar_target(data_version, 1), tar_target(data_update, 1), plan_email_report)"
  ), "_targets.R")
  run <- function(last, id) {
    withr::local_envvar(c(WEEKLY_EMAIL_LAST_SENT = last, GITHUB_RUN_ID = id, GITHUB_RUN_ATTEMPT = "1"))
    suppressMessages(targets::tar_make(
      callr_function = NULL, reporter = "silent", envir = new.env(parent = asNamespace("irishbuoys"))
    ))
    email_delivery_status(targets::tar_read_raw("email_sent"))$status
  }
  today <- format(Sys.time(), "%Y-%m-%d", tz = "UTC")
  expect_equal(run("none", "1"), "sent")
  expect_equal(run(today, "2"), "not_due")
  expect_equal(run("unknown", "3"), "held_unknown")
  expect_equal(sends(), 1L)
  expect_equal(run("2026-01-01", "4"), "sent") # due again, although no input changed
  expect_equal(sends(), 2L)
})

# ---- the wiring of data-update.yml ----

test_that("data-update.yml reads the record, passes it on, and records only a real send", {
  wf <- read_workflow("data-update.yml")
  steps <- workflow_steps(wf, "update-data")
  at <- function(pattern) which(vapply(steps, function(s) grepl(pattern, s$run %||% ""), logical(1)))
  live <- "needs.mode.outputs.dry_run == 'false'"
  read <- steps[[at("weekly_email_record.sh read")]]
  expect_equal(read[["if"]], live)
  expect_true(read[["continue-on-error"]]) # the site is built whatever the answer
  last <- paste0("${{ steps.", read$id, ".outputs.last_sent }}")

  make <- steps[[intersect(at("tar_make_pipeline"), which(vapply(steps, function(s) identical(s[["if"]], live), NA)))]]
  expect_equal(make$env$WEEKLY_EMAIL_LAST_SENT, last)
  status <- steps[[at("email_status.R")]]
  expect_equal(status$env$WEEKLY_EMAIL_LAST_SENT, last)
  # a pipeline that failed after the send must still be recorded
  expect_equal(status[["if"]], "always()")

  rec <- steps[[at("weekly_email_record.sh record")]]
  expect_match(rec[["if"]], "always()", fixed = TRUE)
  expect_match(rec[["if"]], live, fixed = TRUE)
  expect_match(rec[["if"]], "steps.email.outputs.status == 'sent'", fixed = TRUE)
  expect_equal(rec$env$SENT_ON, "${{ steps.email.outputs.sent_on }}")
  expect_true(rec[["continue-on-error"]])
  order <- c(at("weekly_email_record.sh read"), max(at("tar_make_pipeline")), at("email_status.R"),
             at("weekly_email_record.sh record"))
  expect_equal(order, sort(order))

  job <- wf$jobs[["update-data"]]
  expect_equal(job$outputs$email_recorded, paste0("${{ steps.", rec$id, ".outputs.recorded }}"))
  # no new permission: the tag needs the contents: write that the commit step has
  expect_equal(job$permissions, list(contents = "write"))
  # two live runs wait for each other, so the second sees the record of the first
  expect_match(job$concurrency$group, paste(live, "&& 'live' || github.run_id"), fixed = TRUE)
  expect_false(job$concurrency[["cancel-in-progress"]])
  alert <- Filter(function(s) grepl("email_alert.sh", s$run %||% ""), workflow_steps(wf, "email-alert"))[[1]]
  expect_equal(alert$env$EMAIL_RECORDED, "${{ needs.update-data.outputs.email_recorded }}")
})
