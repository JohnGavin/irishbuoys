# scripts/freshness_monitor.sh SOURCE BODY_FILE: the whole decision the
# data-freshness-check workflow makes for one source, as a script the tests run:
# read the newest timestamp (freshness_stamp.sh), classify it against the
# source's limit (freshness_classify.sh), then raise or resolve issues under the
# source's own labels (gh_issue_for_label.sh, replaced here by a recorder).
#
#   exit 0 fresh, 1 stale, 3 could not check, 2 usage, 4 an issue call failed.
#
# Limits are pinned by behaviour (an age exactly at the limit is fresh, one hour
# more is stale), so a typo such as 9,600 h fails here. Before this file the
# workflow was only text-matched and such a typo, a stale result that exited 0
# and min() in place of max() all passed.

for (source in names(limits)) {
  local({
    source <- source
    limit <- limits[[source]]

    test_that(paste0(source, ": fresh well inside the limit exits 0, raises nothing, resolves both labels"), {
      r <- run_monitor(source, body_for(source, hours_before(limit / 2)))
      expect_equal(r$status, 0L)
      expect_length(call_label(r$calls, "raise"), 0L)
      expect_setequal(
        call_label(r$calls, "resolve"),
        c(paste0("stale-", source), paste0("check-failed-", source))
      )
    })

    test_that(paste0(source, ": exactly at its ", limit, " h limit is fresh, one hour more is stale"), {
      at <- run_monitor(source, body_for(source, hours_before(limit)))
      expect_equal(at$status, 0L)
      over <- run_monitor(source, body_for(source, hours_before(limit + 1)))
      expect_equal(over$status, 1L)
    })

    test_that(paste0(source, ": stale exits 1 and raises under its own stale label, not a shared one"), {
      r <- run_monitor(source, body_for(source, hours_before(limit + 30)))
      expect_equal(r$status, 1L)
      expect_equal(call_label(r$calls, "raise"), paste0("stale-", source))
      # it is now readable, so the could-not-check issue is resolved, the stale one is not
      expect_equal(call_label(r$calls, "resolve"), paste0("check-failed-", source))
      expect_false(any(grepl("data-freshness", r$calls)))
    })

    test_that(paste0(source, ": a reply that cannot be read exits 3 and raises the could-not-check label"), {
      for (body in list(NULL, "", "<html>Service Unavailable</html>", "{not json")) {
        r <- run_monitor(source, body)
        expect_equal(r$status, 3L, info = paste(source, deparse(body)))
        expect_equal(call_label(r$calls, "raise"), paste0("check-failed-", source))
        expect_length(call_label(r$calls, "resolve"), 0L)
      }
    })

    test_that(paste0(source, ": a failed issue call is exit 4, not a quiet pass"), {
      stale <- run_monitor(source, body_for(source, hours_before(limit + 30)), issue_exit = 1L)
      expect_equal(stale$status, 4L)
      fresh <- run_monitor(source, body_for(source, hours_before(1)), issue_exit = 1L)
      expect_equal(fresh$status, 4L)
    })
  })
}

test_that("an unknown source is a usage error (2)", {
  r <- run_monitor("nope", "{}")
  expect_equal(r$status, 2L)
  expect_length(r$calls, 0L)
})

test_that("the issue text names the result and the source URL", {
  skip_on_os("windows")
  need_jq()
  dir <- withr::local_tempdir()
  recorder <- file.path(dir, "issue_script.sh")
  writeLines(c(
    "#!/usr/bin/env bash",
    sprintf('{ echo "ARGS $@"; cat "${@: -1}"; } >> %s', shQuote(file.path(dir, "text.log")))
  ), recorder)
  body_file <- file.path(dir, "body.json")
  writeLines(body_for("live-parquet", "2026-06-22T12:00:00Z"), body_file)
  suppressWarnings(system2(
    "bash", c(shQuote(monitor_script()), "live-parquet", shQuote(body_file)),
    stdout = FALSE, stderr = FALSE,
    env = c(
      paste0("FRESHNESS_NOW=", format(now_epoch, scientific = FALSE)),
      paste0("ISSUE_SCRIPT=", recorder), paste0("RUNNER_TEMP=", dir),
      "URL=https://example.org/status.json"
    )
  ))
  text <- paste(readLines(file.path(dir, "text.log")), collapse = "\n")
  expect_match(text, "stale", fixed = TRUE)
  expect_match(text, "2026-06-22T12:00:00Z", fixed = TRUE)
  expect_match(text, "https://example.org/status.json", fixed = TRUE)
})

# ---- the two cases that went wrong ----

test_that("a June Parquet beside a fresh database is STALE, whatever the deploy time", {
  # status.json of a site deployed today whose Parquet still ends in June
  june <- run_monitor("live-parquet", body_for("live-parquet", "2026-06-22T12:00:00Z"))
  expect_equal(june$status, 1L)
  expect_equal(call_label(june$calls, "raise"), "stale-live-parquet")
  # the same site's latest.json is fresh: the two sources are judged separately
  api <- run_monitor("live-api", body_for("live-api", hours_before(5)))
  expect_equal(api$status, 0L)
})

test_that("before the first deploy the field is absent: 'could not check', never fresh", {
  absent <- jsonlite::toJSON(list(data = list(
    n_stations = 5L, date_range = c("2019-01-21", "2026-12-23 12:00:00")
  )), auto_unbox = TRUE)
  r <- run_monitor("live-parquet", absent)
  expect_equal(r$status, 3L)
  expect_equal(call_label(r$calls, "raise"), "check-failed-live-parquet")
  expect_length(call_label(r$calls, "resolve"), 0L)
})

test_that("latest.json takes the NEWEST observation, so one old row does not make it stale", {
  # body_for() puts a 500 h old row first; max gives the fresh one, min the old one
  r <- run_monitor("live-api", body_for("live-api", hours_before(5)))
  expect_equal(r$status, 0L)
})

test_that("latest.json times without a Z (how the package writes them) are read", {
  r <- run_monitor("live-api", jsonlite::toJSON(list(data = list(observations = list(
    list(station_id = "M3", time = hours_before(5, "")),
    list(station_id = "M2", time = hours_before(9, ""))
  ))), auto_unbox = TRUE))
  expect_equal(r$status, 0L)
  expect_match(paste(r$out, collapse = " "), "fresh")
})

test_that("Hugging Face is judged by the Parquet file's own last commit, not the repository's", {
  # the listing's other file changed an hour ago; the Parquet was last pushed in June
  r <- run_monitor("hf", body_for("hf", "2026-06-22T15:39:22.000Z"))
  expect_equal(r$status, 1L)
  expect_equal(call_label(r$calls, "raise"), "stale-hf")
})

# ---- the published dashboard (website-freshness-check.yml) ----

test_that("the dashboard is judged by the last day of the period it states, within 96 hours", {
  # the clock is 2026-12-25 12:00: the 21st at 00:00 is 108 h ago, the 22nd 84 h
  fresh <- run_monitor("website", body_for("website", "2026-12-22"))
  expect_equal(fresh$status, 0L)
  expect_setequal(call_label(fresh$calls, "resolve"), c("website-stale", "check-failed-website"))
  expect_length(call_label(fresh$calls, "raise"), 0L)
  stale <- run_monitor("website", body_for("website", "2026-12-21"))
  expect_equal(stale$status, 1L)
  expect_equal(call_label(stale$calls, "raise"), "website-stale")
  expect_equal(call_label(stale$calls, "resolve"), "check-failed-website")
})

test_that("a dashboard that cannot be fetched or states no period has a label of its own", {
  for (body in list(NULL, "", "<html>no period here 2026-12-25</html>")) {
    r <- run_monitor("website", body)
    expect_equal(r$status, 3L)
    # not website-stale: the old issue under that label muted this alarm for five months
    expect_equal(call_label(r$calls, "raise"), "check-failed-website")
    expect_length(call_label(r$calls, "resolve"), 0L)
  }
})

test_that("an open website issue gets a comment a day, and is closed when the page is fresh", {
  skip_on_os("windows")
  need_jq()
  run_with_issue <- function(day, wrote_today = "false") {
    dir <- withr::local_tempdir()
    log <- file.path(dir, "calls.log")
    writeLines(c(
      "#!/usr/bin/env bash",
      sprintf('echo "$@" >> %s', shQuote(log)),
      "if [ \"$1 $2\" = 'issue list' ]; then case \"$*\" in",
      "  *website-stale*) printf '97\\tapp/github-actions\\n';; esac; fi",
      sprintf("if [ \"$1 $2\" = 'issue view' ]; then echo %s; fi", wrote_today)
    ), file.path(dir, "gh"))
    Sys.chmod(file.path(dir, "gh"), "0755")
    body <- file.path(dir, "body")
    writeLines(body_for("website", day), body)
    suppressWarnings(system2(
      "bash", c(shQuote(monitor_script()), "website", shQuote(body)), stdout = FALSE, stderr = FALSE,
      env = c(
        paste0("PATH=", dir, ":", Sys.getenv("PATH")), "GITHUB_REPOSITORY=o/r", paste0("RUNNER_TEMP=", dir),
        paste0("FRESHNESS_NOW=", format(now_epoch, scientific = FALSE))
      )
    ))
    grep("^issue (comment|close|create)", readLines(log), value = TRUE)
  }
  expect_match(run_with_issue("2026-06-22"), "^issue comment 97 ")
  expect_length(run_with_issue("2026-06-22", wrote_today = "true"), 0L)
  healthy <- run_with_issue("2026-12-24")
  expect_length(healthy, 2L)
  expect_match(healthy[2], "^issue close 97 ")
})

test_that("the website workflow only fetches, and leaves the decision to the monitor", {
  lines <- workflow_code_lines("website-freshness-check.yml")
  text <- paste(lines, collapse = "\n")
  expect_match(text, "scripts/freshness_monitor.sh website", fixed = TRUE)
  expect_match(text, "articles/dashboard_static.html", fixed = TRUE)
  expect_no_match(text, "gh issue|website-stale|date -|AGE_HOURS|continue-on-error")
  job <- read_workflow("website-freshness-check.yml")$jobs[["website-freshness"]]
  expect_equal(job$permissions, list(contents = "read", issues = "write"))
})
