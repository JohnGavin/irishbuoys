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

covered <- as.Date(character()) # every day in an email of the latest simulation
simulate_sends <- function(runs, fails = as.Date(character())) {
  last <- "none"
  covered <<- as.Date(character())
  sent <- as.Date(character())
  for (r in as.list(runs)) {
    if (weekly_email_due(last, today = r)$verdict == "due" && !r %in% fails) {
      sent <- c(sent, r)
      cover <- weekly_email_cover(last, today = r)
      covered <<- c(covered, seq(cover$start, cover$end, by = "day"))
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

# ---- the days covered ----

test_that("over two years no day is missed and none is in two emails", {
  runs <- cron_days()
  all_days <- function() seq(min(covered), max(covered), by = "day")
  sent <- simulate_sends(runs)
  expect_equal(covered, all_days())
  expect_equal(max(covered), max(sent) - 1L)
  # three refused emails in a row, and a run that did not start
  sent <- simulate_sends(runs[-20], fails = runs[8:12])
  expect_gt(max(diff(sent)), 14)
  expect_equal(covered, all_days())
})

test_that("the report starts on the day of the last email and ends yesterday, 7 to 31 days", {
  cover <- function(last) weekly_email_cover(last, today = day)
  eight <- cover("2026-12-18")
  # the email of the 18th ended with the 17th
  expect_equal(eight, list(days = 8L, start = as.Date("2026-12-18"), end = as.Date("2026-12-25"), left_out = NULL))
  expect_equal(cover("2026-12-05")$days, 21L)
  expect_equal(cover("2026-11-25")[c("days", "left_out")], list(days = 31L, left_out = NULL))
  capped <- cover("2026-11-20")
  expect_equal(capped$start, as.Date("2026-11-25"))
  expect_equal(capped$left_out, list(start = as.Date("2026-11-20"), end = as.Date("2026-11-24")))
  # nothing known, or an email of this week (a preview): 7 days
  for (last in c("none", "unknown", "", "unknown:weekly-email-sent/x", "2026-13-45", "2027-01-01", "2026-12-24")) {
    expect_equal(cover(last)[c("days", "left_out")], list(days = 7L, left_out = NULL), info = last)
  }
  withr::local_envvar(c(WEEKLY_EMAIL_LAST_SENT = "2026-01-01", IRISHBUOYS_DRY_RUN = "true"))
  expect_equal(weekly_email_cover()$days, 7L)
  withr::local_envvar(IRISHBUOYS_DRY_RUN = "false")
  expect_equal(weekly_email_cover()$days, 31L)
})

# ---- one home, and text that cannot drift from it ----

test_that("the interval, the days covered and every sentence about them are one number", {
  expect_equal(.weekly_email_days, 7L)
  rule <- weekly_email_rule_text()
  expect_match(rule, "at most once every 7 days", fixed = TRUE)
  expect_match(rule, "at least 7 days, at most 31", fixed = TRUE)
  expect_equal(formals(generate_weekly_summary)$lookback_days, .weekly_email_days)
  root <- test_path("..", "..")
  skip_if_not(file.exists(file.path(root, "README.qmd")), "source tree not available")
  for (f in c("README.qmd", "README.md", "man/create_email_summary.Rd")) {
    text <- gsub("[[:space:]]+", " ", paste(readLines(file.path(root, f), warn = FALSE), collapse = " "))
    expect_match(text, rule, fixed = TRUE, info = f)
  }
  # the pipeline takes the days from the home and types none
  plan <- readLines(file.path(plan_dir(), "plan_email_report.R"))
  expect_equal(sum(grepl("lookback_days = cover$days", plan, fixed = TRUE)), 1L)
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
  for (d in c("2026-12-01", "2026-12-09", "2026-11-23")) {
    expect_equal(run_record(repo, "record", d)[c("exit", "outputs")], list(exit = 0L, outputs = "recorded=true"))
  }
  expect_equal(run_record(repo, "read")$outputs, "last_sent=2026-12-09")
  # recording the same email twice is not an error
  expect_equal(run_record(repo, "record", "2026-12-09")$outputs, "recorded=true")
  # the tag points at an empty commit, so it carries no file of the repository
  tree <- system2("git", c("-C", file.path(repo, "remote.git"), "ls-tree", "-r",
                           "refs/tags/weekly-email-sent/2026-12-09"), stdout = TRUE)
  expect_length(tree, 0L)
})

test_that("a remote that does not answer is 'unknown' with its own exit code, not 'none'", {
  repo <- record_repo()
  unlink(file.path(repo, "remote.git"), recursive = TRUE)
  read <- run_record(repo, "read")
  expect_equal(read[c("exit", "outputs")], list(exit = 3L, outputs = "last_sent=unknown"))
  expect_true(any(grepl("::warning", read$log, fixed = TRUE)))
  write <- run_record(repo, "record", "2026-12-09")
  expect_equal(write[c("exit", "outputs")], list(exit = 1L, outputs = "recorded=false"))
})

test_that("a tag that is no date is 'unknown', and wrong arguments are a usage error", {
  repo <- record_repo()
  run_record(repo, "record", "2026-12-09")
  git <- function(...) system2("git", c("-C", file.path(repo, "remote.git"), ...), stdout = TRUE)
  git("tag", "weekly-email-sent/test", "refs/tags/weekly-email-sent/2026-12-09")
  read <- run_record(repo, "read")
  expect_equal(read[c("exit", "outputs")], list(exit = 3L, outputs = "last_sent=unknown:weekly-email-sent/test"))
  for (args in list(character(), "banana", c("record", "today"), "record")) {
    expect_equal(do.call(run_record, as.list(c(repo, args)))$exit, 2L, info = toString(args))
  }
})

test_that("a day that does not exist or is still to come is not recorded", {
  repo <- record_repo()
  utc <- as.Date(format(Sys.time(), "%Y-%m-%d", tz = "UTC"))
  for (d in c("2026-13-45", "2026-00-10", "2026-04-31", "2025-02-29", "2100-02-29", "2026-06-00", "2099-01-01",
              format(utc + 2))) {
    res <- run_record(repo, "record", d)
    expect_equal(res$exit, 2L, info = d)
    expect_equal(res$outputs, character(), info = d)
    expect_true(any(grepl(d, res$log, fixed = TRUE)), info = d)
  }
  expect_equal(run_record(repo, "read")$outputs, "last_sent=none")
  for (d in c("2024-02-29", "2000-02-29", "2025-12-31", format(utc))) {
    expect_equal(run_record(repo, "record", d)$outputs, "recorded=true", info = d)
  }
})

test_that("a wrong tag that is there already is named in the reason, with the way out", {
  repo <- record_repo()
  run_record(repo, "record", "2026-12-09")
  remote <- file.path(repo, "remote.git")
  for (tag in c("2026-13-45", "2099-01-01")) {
    system2("git", c("-C", remote, "tag", paste0("weekly-email-sent/", tag), "refs/tags/weekly-email-sent/2026-12-09"))
  }
  read <- run_record(repo, "read")
  expect_equal(read$exit, 3L)
  expect_true(any(grepl("^::warning.*2026-13-45.*2099-01-01.*--delete", read$log)))
  due <- weekly_email_due(sub("^last_sent=", "", read$outputs), today = day)
  expect_equal(due$verdict, "unknown")
  remedy <- "git push origin --delete refs/tags/weekly-email-sent/2026-13-45 refs/tags/weekly-email-sent/2099-01-01"
  expect_match(due$reason, remedy, fixed = TRUE)
  # what the message says works
  words <- strsplit(remedy, " ", fixed = TRUE)[[1]][-1]
  withr::with_dir(file.path(repo, "work"), system2("git", words, stdout = TRUE, stderr = TRUE))
  expect_equal(run_record(repo, "read")$outputs, "last_sent=2026-12-09")
  # handed over as a date, it is named too; a remote that did not answer names none
  expect_match(weekly_email_due("2099-01-01", today = day)$reason, "refs/tags/weekly-email-sent/2099-01-01", fixed = TRUE)
  expect_no_match(weekly_email_due("unknown", today = day)$reason, "delete", fixed = TRUE)
})

# Adds tags to the remote; `annotated` ones carry a message of their own
add_tags <- function(repo, names, annotated = FALSE) {
  git <- function(...) system2("git", c("-C", shQuote(file.path(repo, "remote.git")), ...), stdout = TRUE, stderr = TRUE)
  tree <- git("hash-object", "-t", "tree", "-w", "/dev/null")
  id <- c("-c", "user.name=t", "-c", "user.email=t@example.org")
  commit <- git(id, "commit-tree", tree, "-m", "x")
  for (name in names) {
    out <- git(id, "tag", if (annotated) c("-a", "-m", "x"), shQuote(name), commit)
    expect_null(attr(out, "status"), info = name) # git accepts the name
  }
}

tags_left <- function(repo) {
  system2("git", c("-C", shQuote(file.path(repo, "remote.git")), "tag", "--list"), stdout = TRUE)
}

# Pastes the command of a message into a shell, as a person would. NA: it has none.
paste_command <- function(repo, text) {
  command <- regmatches(text, regexpr("git push origin --delete ((?!`|\\. |, and ).)*", text, perl = TRUE))
  if (length(command) == 0L) return(NA_integer_)
  withr::with_dir(file.path(repo, "work"), {
    out <- suppressWarnings(system2("bash", c("-c", shQuote(command)), stdout = TRUE, stderr = TRUE))
  })
  attr(out, "status") %||% 0L
}

read_reason <- function(read) weekly_email_due(sub("^last_sent=", "", read$outputs), today = day)$reason
the_warning <- function(read) grep("^::warning", read$log, value = TRUE)

test_that("a hostile tag name runs nothing, and breaks neither the log, the output nor the issue", {
  repo <- record_repo()
  hostile <- paste0("weekly-email-sent/", c(
    "x;touch${IFS}PWNED;echo", "$(touch${IFS}PWNED)", "`touch${IFS}PWNED`", "a%0Ab", "</details><img/src=x>", "@someone", "\u00e9|b"
  ))
  add_tags(repo, c(hostile, "weekly-email-sent/test"))
  read <- run_record(repo, "read")
  expect_equal(read$exit, 3L)
  expect_length(read$outputs, 1L)
  expect_match(read$outputs, "^last_sent=unknown:[A-Za-z0-9._/? -]+$")
  expect_length(the_warning(read), 1L)
  # handed over as they are, the names are cleaned in R too
  reasons <- list(the_warning(read), read_reason(read),
                  weekly_email_due(paste0("unknown:", paste(c(hostile, "weekly-email-sent/test"), collapse = " ")), day)$reason)
  for (text in reasons) {
    expect_no_match(text, "[$;%<>@|\u00e9]|``")
    expect_match(text, "x?touch??IFS?PWNED?echo", fixed = TRUE)
    expect_match(text, "tags page", fixed = TRUE)
  }
  expect_equal(paste_command(repo, reasons[[1]]), 0L)
  expect_false(file.exists(file.path(repo, "work", "PWNED")))
  expect_setequal(tags_left(repo), hostile) # the harmless name is gone, nothing else
  add_tags(repo, "weekly-email-sent/test")
  expect_equal(paste_command(repo, reasons[[2]]), 0L)
  expect_false(file.exists(file.path(repo, "work", "PWNED")))
  expect_setequal(tags_left(repo), hostile)
  # only hostile names: no command at all
  left <- run_record(repo, "read")
  expect_equal(paste_command(repo, the_warning(left)), NA_integer_)
  expect_equal(paste_command(repo, read_reason(left)), NA_integer_)
})

test_that("a hostile name alone: pasting what the log or the issue says runs nothing", {
  repo <- record_repo()
  add_tags(repo, "weekly-email-sent/x;touch${IFS}PWNED;echo")
  read <- run_record(repo, "read")
  for (text in c(the_warning(read), read_reason(read))) {
    paste_command(repo, text)
    expect_false(file.exists(file.path(repo, "work", "PWNED")), info = text)
    unlink(file.path(repo, "work", "PWNED"))
  }
})

test_that("the command deletes an annotated tag, also when a branch has the same name", {
  for (source in c("log", "reason")) {
    repo <- record_repo()
    add_tags(repo, "weekly-email-sent/test", annotated = TRUE)
    remote <- shQuote(file.path(repo, "remote.git"))
    system2("git", c("-C", remote, "branch", "weekly-email-sent/test", shQuote("refs/tags/weekly-email-sent/test^{commit}")))
    read <- run_record(repo, "read")
    expect_equal(read$outputs, "last_sent=unknown:weekly-email-sent/test")
    text <- if (source == "log") the_warning(read) else read_reason(read)
    expect_equal(paste_command(repo, text), 0L, info = source)
    expect_equal(tags_left(repo), character(), info = source)
    branches <- system2("git", c("-C", remote, "branch", "--list", shQuote("--format=%(refname:short)")), stdout = TRUE)
    expect_equal(branches, "weekly-email-sent/test")
  }
})

test_that("an annotated tag of a day is a record", {
  repo <- record_repo()
  add_tags(repo, "weekly-email-sent/2026-12-09", annotated = TRUE)
  expect_equal(run_record(repo, "read")[c("exit", "outputs")], list(exit = 0L, outputs = "last_sent=2026-12-09"))
})

test_that("a longer tag that ends like a record is a wrong tag, not a day", {
  for (tag in c("weekly-email-sent/x/refs/tags/weekly-email-sent/2026-01-02", "x/refs/tags/weekly-email-sent/2026-01-02",
                "weekly-email-sent/weekly-email-sent/2026-01-02")) {
    repo <- record_repo()
    add_tags(repo, tag)
    read <- run_record(repo, "read")
    expect_equal(read[c("exit", "outputs")], list(exit = 3L, outputs = paste0("last_sent=unknown:", tag)))
    # nor does it count as the record of that day
    run_record(repo, "record", "2026-01-02")
    expect_true("weekly-email-sent/2026-01-02" %in% tags_left(repo), info = tag)
    expect_equal(paste_command(repo, read_reason(read)), 0L, info = tag)
    expect_equal(run_record(repo, "read")$outputs, "last_sent=2026-01-02", info = tag)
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
    "generate_weekly_summary <- function(lookback_days, ...) {",
    "  cat(lookback_days, '\\n', file = 'summaries', append = TRUE)",
    "  today <- as.Date(format(Sys.time(), '%Y-%m-%d', tz = 'UTC'))",
    "  list(ingestion_stats = data.frame(station_id = 'M2', latest = Sys.time()),",
    "       period = list(start = today - lookback_days, end = today - 1))",
    "}",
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
  # the summary is made anew in every run, for the days since the last email
  expect_equal(as.integer(readLines("summaries")), c(7L, 7L, 7L, 31L))
  expect_equal(targets::tar_read_raw("email_summary_data")$days_left_out$start, as.Date("2026-01-01"))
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
  expect_lte(read[["timeout-minutes"]], 10)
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
  expect_lte(rec[["timeout-minutes"]], 10) # then `recorded` is empty, which is reported (test-workflow-email-alert.R)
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

# ---- the words of the email are those of its period ----

period_html <- function(days, last = NULL) {
  rows <- aged_rows(days = 3 * days)
  res <- suppressMessages(generate_weekly_summary(db_path = make_obs_db(rows, env = parent.frame()), lookback_days = days))
  if (!is.null(last)) {
    res$days_left_out <- list(start = last, end = res$period$start - 1)
  }
  list(res = res, html = create_email_summary(res)$html_str)
}

test_that("a report of 9 or 21 days compares equal periods and calls nothing a week", {
  skip_if_not_installed("blastula")
  for (days in c(9L, 21L)) {
    got <- period_html(days)
    text <- gsub("<[^>]+>", "", got$html)
    expect_equal(as.integer(got$res$period$end - got$res$period$start) + 1L, days)
    expect_true(all(got$res$data_coverage$coverage$expected_hours == 24 * days))
    # the rule names the sending interval; nothing else may speak of a week
    expect_no_match(sub(weekly_email_rule_text(), "", text, fixed = TRUE), "week", ignore.case = TRUE)
    for (words in c("Summary of %d Days", "Data Ingestion in the Last %d Days", "Changes from the Previous %d Days",
                    "detected in the last %d days", "(%d days)")) {
      expect_match(text, sprintf(words, days), fixed = TRUE)
    }
    expect_match(email_subject(got$res$period), paste0(": ", days, " days to "), fixed = TRUE)
    expect_no_match(text, "in no email", fixed = TRUE)
  }
})

test_that("the previous period is as long as the report", {
  start <- as.POSIXct(Sys.Date() - 21, tz = "UTC")
  t <- start + 3600 * (-(42 * 24):(20 * 24))
  # the 21 days before the report: 14 with wind 40, then 7 with 10, so 30 on
  # average; 99 before that, 15 in the report
  wind <- c(99, 40, 10, 15)[findInterval(as.numeric(t), as.numeric(start) - 86400 * c(21, 7, 0)) + 1L]
  rows <- data.frame(time = t, station_id = "M2", wind_speed = wind, wave_height = NA_real_, hmax = NA_real_)
  res <- suppressMessages(generate_weekly_summary(db_path = make_obs_db(rows), lookback_days = 21))
  expect_equal(res$previous_week$avg_wind_speed, 30)
  expect_equal(res$week_over_week$wind_change_pct, -50)
})

test_that("a capped report names the days that are in no email", {
  skip_if_not_installed("blastula")
  last <- Sys.Date() - 40
  text <- gsub("<[^>]+>", "", period_html(31L, last)$html)
  expect_match(text, paste0("the last email was sent on ", last), fixed = TRUE)
  expect_match(text, paste0(last, " to ", Sys.Date() - 32, " are left out"), fixed = TRUE)
})

test_that("the colour of the missing hours is judged per 7 days", {
  skip_if_not_installed("blastula")
  colour <- function(missing, days) {
    s <- period_summary(missing, days)
    m <- regmatches(s, regexpr("<li style='color:#[0-9a-f]+", s))
    sub(".*#", "", m)
  }
  period_summary <- function(missing, days) {
    create_email_summary(list(
      extreme_events = data.frame(), period = list(start = Sys.Date() - days, end = Sys.Date() - 1),
      current_week = data.frame(station_id = "M2", n_observations = 10L, max_wave_height = 2),
      data_coverage = list(
        coverage = data.frame(station_id = "M2", expected_hours = 24 * days, actual_hours = 24 * days - missing,
                              coverage_pct = 50, missing_hours = missing),
        gaps = data.frame()
      )
    ))$html_str
  }
  expect_equal(colour(50, 7), "ffc107")
  expect_equal(colour(51, 7), "ff8800")
  expect_equal(colour(101, 7), "dc3545")
  # the same share of a period three times as long
  expect_equal(colour(150, 21), "ffc107")
  expect_equal(colour(153, 21), "ff8800")
  expect_equal(colour(303, 21), "dc3545")
})
