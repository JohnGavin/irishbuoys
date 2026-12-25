# Structure of .github/workflows/data-freshness-check.yml. The decisions it
# makes (limits, labels, which timestamp is newest, what exits 0) live in
# scripts/ and are executed by test-freshness-monitor.R, test-freshness-stamp.R,
# test-freshness-classify.R and test-gh-issue-script.R. This file checks only
# that the workflow wires those scripts up and asks the right addresses.

freshness_job <- function() {
  wf <- read_workflow("data-freshness-check.yml")
  wf$jobs$freshness
}

matrix_sources <- function() {
  include <- freshness_job()$strategy$matrix$include
  stats::setNames(
    lapply(include, function(m) m$url),
    vapply(include, function(m) m$source, "")
  )
}

test_that("every source is watched: ERDDAP and the three public copies", {
  expect_setequal(names(matrix_sources()), c("erddap", "live-api", "live-parquet", "hf"))
  expect_false(isTRUE(freshness_job()$strategy[["fail-fast"]])) # one failure must not hide the others
})

test_that("each source is asked at an address that shows the DATA, not the deploy or the push", {
  urls <- matrix_sources()
  expect_match(urls[["erddap"]], "erddap.marine.ie/erddap/tabledap/IWBNetwork.csv", fixed = TRUE)
  expect_match(urls[["live-api"]], "/api/v1/latest.json", fixed = TRUE)
  # the live Parquet is judged by the newest time INSIDE it, which status.json
  # publishes; its HTTP Last-Modified is the deploy time and called a June file fresh
  expect_match(urls[["live-parquet"]], "/api/v1/status.json", fixed = TRUE)
  expect_false(grepl("buoy_data.parquet", urls[["live-parquet"]], fixed = TRUE))
  # Hugging Face: the file listing with each file's last commit, not the repo's lastModified
  expect_match(urls[["hf"]], "huggingface.co/api/datasets/JohnGavin/irish-buoy-network/tree/main", fixed = TRUE)
  expect_match(urls[["hf"]], "expand=true", fixed = TRUE)
})

test_that("the job fetches the reply and hands it to the monitor script, no logic of its own", {
  text <- paste(workflow_code_lines("data-freshness-check.yml"), collapse = "\n")
  expect_match(text, "scripts/freshness_monitor.sh", fixed = TRUE)
  # no limits, labels, date maths or gh calls in the YAML: they are in scripts that tests run
  expect_false(grepl("limit_hours|LIMIT_HOURS", text))
  expect_false(grepl("gh issue|gh_issue_for_label|stale-|check-failed-", text))
  expect_false(grepl("date -d|date -j|AGE_HOURS", text))
  expect_false(grepl("continue-on-error", text, fixed = TRUE))
  # the monitor's own exit status decides the step (a `|| true` would hide a stale source)
  runs <- unlist(lapply(freshness_job()$steps, function(s) s$run))
  call <- grep("freshness_monitor.sh", runs, value = TRUE)
  expect_length(call, 1L)
  expect_false(grepl("\\|\\|\\s*(true|exit 0)", call))
  expect_false(grepl("set \\+e", call))
})

test_that("the job can open and close issues, and can do nothing else", {
  job <- freshness_job()
  expect_equal(job$permissions$issues, "write")
  expect_equal(job$permissions$contents, "read")
  expect_setequal(names(job$permissions), c("contents", "issues"))
  uses <- vapply(job$steps, function(s) s$uses %||% "", "")
  expect_true(any(grepl("actions/checkout@v6", uses, fixed = TRUE))) # the scripts come from the checkout
})

test_that("a failed fetch is not hidden: the monitor sees a missing or empty reply as 'could not check'", {
  runs <- unlist(lapply(freshness_job()$steps, function(s) s$run))
  fetch <- grep("curl", runs, value = TRUE)
  expect_length(fetch, 1L)
  expect_match(fetch, "--max-time", fixed = TRUE)
  # the fetch step itself neither fails the job nor decides anything; the monitor does
  expect_false(grepl("exit ", fetch, fixed = TRUE))
  expect_match(fetch, "if ! curl", fixed = TRUE)
})

# ---- the schedule and the limit agree ----

# Days of the month a cron day-of-month field such as "*/2" runs on
cron_days <- function(field) {
  step <- as.integer(sub("^\\*/", "", field))
  seq(1L, 31L, by = step)
}

run_gaps_days <- function(field, years = 2024:2027) {
  days <- cron_days(field)
  dates <- as.Date(character())
  for (y in years) {
    for (m in 1:12) {
      last <- as.integer(format(as.Date(sprintf("%d-%02d-01", y + (m == 12), if (m == 12) 1 else m + 1)) - 1, "%d"))
      d <- days[days <= last]
      dates <- c(dates, as.Date(sprintf("%d-%02d-%02d", y, m, d)))
    }
  }
  as.integer(diff(dates))
}

test_that("data-update.yml runs every second odd day: the gap is 1 or 2 days, never 3", {
  wf <- read_workflow("data-update.yml")
  cron <- workflow_triggers(wf)$schedule[[1]]$cron
  fields <- strsplit(cron, " ")[[1]]
  expect_equal(fields[[3]], "*/2")
  gaps <- run_gaps_days(fields[[3]])
  expect_setequal(unique(gaps), c(1L, 2L))
  expect_lt(max(gaps), 3L)
})

test_that("the limit tolerates the worst healthy age and catches one missed run", {
  skip_on_os("windows")
  wf <- read_workflow("data-update.yml")
  gap_h <- 24 * max(run_gaps_days(strsplit(workflow_triggers(wf)$schedule[[1]]$cron, " ")[[1]][[3]]))
  lag_h <- 11.5 # about 10 h of ERDDAP lag plus up to 2 h of pipeline, before the deploy
  worst_healthy <- gap_h + lag_h + 2 # and a late start
  expect_lt(worst_healthy, 72)
  healthy <- run_monitor("live-api", body_for("live-api", hours_before(worst_healthy)))
  expect_equal(healthy$status, 0L)
  # one whole run missed: two gaps plus the lag
  missed <- run_monitor("live-api", body_for("live-api", hours_before(2 * gap_h + lag_h)))
  expect_equal(missed$status, 1L)
})
