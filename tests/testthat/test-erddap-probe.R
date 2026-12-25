# scripts/erddap_probe.sh: the ERDDAP probe of data-update.yml. When it fails it
# must say WHY (timeout, refused, DNS, TLS, HTTP code, and whether the time
# went before or after the connection was made), because a skipped update must
# not look like a normal success and "unreachable" alone does not tell an
# outage from a block or a slow server.
#
# Run with a fake `curl` (a recorded reply per attempt) and, for refused and
# DNS, with the real curl against addresses that cannot answer.

probe_script <- function() {
  path <- testthat::test_path("..", "..", "scripts", "erddap_probe.sh")
  testthat::skip_if_not(dir.exists(dirname(path)), "scripts/ is not in this checkout")
  if (!file.exists(path)) stop("scripts/erddap_probe.sh is missing", call. = FALSE)
  normalizePath(path)
}

# `replies`: one string per attempt, "curl_exit http_code dns connect tls total"
# (what the script asks curl to write with -w, plus curl's own exit status).
run_probe <- function(replies = NULL, attempts = 3L, url = NULL) {
  skip_on_os("windows")
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  out <- file.path(dir, "github_output")
  summary <- file.path(dir, "summary.md")
  env <- c(
    paste0("GITHUB_OUTPUT=", out), paste0("GITHUB_STEP_SUMMARY=", summary),
    paste0("PROBE_ATTEMPTS=", attempts), "PROBE_BACKOFF_STEP=0"
  )
  if (!is.null(replies)) {
    writeLines(replies, file.path(dir, "replies.txt"))
    writeLines(c(
      "#!/usr/bin/env bash",
      sprintf('n_file=%s; n=$(cat "$n_file" 2>/dev/null || echo 0); n=$((n+1)); echo $n > "$n_file"', shQuote(file.path(dir, "count"))),
      sprintf('line=$(sed -n "${n}p" %s); [ -n "$line" ] || line=$(tail -n 1 %s)', shQuote(file.path(dir, "replies.txt")), shQuote(file.path(dir, "replies.txt"))),
      'set -- $line',
      'echo "$2 $3 $4 $5 $6"',
      "exit $1"
    ), file.path(dir, "curl"))
    Sys.chmod(file.path(dir, "curl"), "0755")
    env <- c(env, paste0("PATH=", dir, ":", Sys.getenv("PATH")))
  }
  if (!is.null(url)) env <- c(env, paste0("ERDDAP_URL=", url))
  stdout <- suppressWarnings(system2(
    "bash", shQuote(probe_script()), stdout = TRUE, stderr = FALSE, env = env
  ))
  outputs <- if (file.exists(out)) readLines(out) else character()
  get <- function(key) {
    hit <- grep(paste0("^", key, "="), outputs, value = TRUE)
    if (length(hit)) sub(paste0("^", key, "="), "", hit[[length(hit)]]) else NA_character_
  }
  list(
    status = attr(stdout, "status") %||% 0L, stdout = stdout,
    up = get("erddap_up"), reason = get("reason"), report = get("probe_report"),
    outputs = outputs,
    summary = if (file.exists(summary)) readLines(summary) else character(),
    calls = if (file.exists(file.path(dir, "count"))) as.integer(readLines(file.path(dir, "count"))) else 0L
  )
}

ok <- "0 200 0.01 0.05 0.20 0.40"

test_that("reachable on the first attempt: up, one call, no failure text", {
  r <- run_probe(ok)
  expect_equal(r$status, 0L)
  expect_equal(r$up, "true")
  expect_equal(r$calls, 1L)
})

test_that("reachable on the third attempt: up, and the earlier failures are still reported", {
  r <- run_probe(c("28 000 0.01 0.00 0.00 60.00", "7 000 0.01 0.00 0.00 0.02", ok))
  expect_equal(r$up, "true")
  expect_equal(r$calls, 3L)
  expect_match(paste(r$stdout, collapse = "\n"), "attempt 1/3: FAILED", fixed = TRUE)
  expect_match(paste(r$stdout, collapse = "\n"), "attempt 3/3: OK", fixed = TRUE)
})

test_that("a timeout AFTER the connection is made is told apart from one BEFORE it", {
  after <- run_probe("28 000 0.01 0.05 0.20 60.00")
  expect_equal(after$up, "false")
  expect_equal(after$reason, "timeout_after_connect")
  expect_match(after$report, "curl exit 28", fixed = TRUE)
  expect_match(after$report, "connect 0.05s", fixed = TRUE)
  expect_match(after$report, "total 60.00s", fixed = TRUE)

  before <- run_probe("28 000 0.01 0.00 0.00 20.00")
  expect_equal(before$reason, "timeout_before_connect")
})

test_that("DNS, refused connection, TLS and an HTTP error each get their own reason", {
  expect_equal(run_probe("6 000 0.00 0.00 0.00 0.02")$reason, "dns_failure")
  expect_equal(run_probe("7 000 0.01 0.00 0.00 0.02")$reason, "connection_refused")
  expect_equal(run_probe("60 000 0.01 0.05 0.00 0.30")$reason, "tls_error")
  expect_equal(run_probe("35 000 0.01 0.05 0.00 0.30")$reason, "tls_error")
  http <- run_probe("0 503 0.01 0.05 0.20 0.40")
  expect_equal(http$reason, "http_503")
  expect_match(http$report, "HTTP 503", fixed = TRUE)
  expect_equal(run_probe("0 404 0.01 0.05 0.20 0.40")$reason, "http_404")
  expect_equal(run_probe("52 000 0.01 0.05 0.20 0.40")$reason, "empty_reply")
  expect_equal(run_probe("99 000 0.01 0.05 0.20 0.40")$reason, "curl_exit_99")
})

test_that("a failing probe tries the configured number of times, then reports down, exit 0", {
  r <- run_probe("28 000 0.01 0.05 0.20 60.00", attempts = 2L)
  expect_equal(r$calls, 2L)
  expect_equal(r$up, "false")
  # exit 0 on purpose: the report job and the skipped update-data job act on the output
  expect_equal(r$status, 0L)
})

test_that("the final reason is the LAST attempt's, and every attempt is in the report", {
  r <- run_probe(c("28 000 0.01 0.05 0.20 60.00", "6 000 0.00 0.00 0.00 0.02", "7 000 0.01 0.00 0.00 0.02"))
  expect_equal(r$reason, "connection_refused")
  expect_match(r$report, "attempt 1", fixed = TRUE)
  expect_match(r$report, "attempt 3", fixed = TRUE)
  expect_match(r$report, "dns", ignore.case = TRUE)
})

test_that("the step summary lists each attempt with its timings, and says the update was skipped", {
  r <- run_probe("28 000 0.01 0.05 0.20 60.00")
  text <- paste(r$summary, collapse = "\n")
  expect_match(text, "update was skipped", ignore.case = TRUE)
  expect_match(text, "timeout_after_connect", fixed = TRUE)
  expect_equal(length(grep("attempt [123]/3", r$summary)), 3L)
  # an OK probe writes no failure heading
  expect_false(any(grepl("skipped", run_probe(ok)$summary, ignore.case = TRUE)))
})

test_that("outputs are one safe line each (they flow into workflow expressions)", {
  r <- run_probe("28 000 0.01 0.05 0.20 60.00")
  for (line in r$outputs) {
    expect_match(line, "^[a-z_]+=[A-Za-z0-9_ .,;:()/=-]*$")
  }
  expect_false(any(grepl("\n", r$report, fixed = TRUE)))
})

test_that("with the real curl: a refused connection and an unresolvable name are named", {
  skip_on_cran()
  skip_if(!nzchar(Sys.which("curl")), "curl is not installed")
  refused <- run_probe(NULL, attempts = 1L, url = "http://127.0.0.1:9/probe.csv")
  expect_equal(refused$up, "false")
  expect_equal(refused$reason, "connection_refused")
  dns <- run_probe(NULL, attempts = 1L, url = "http://erddap-probe-test.invalid/probe.csv")
  expect_equal(dns$up, "false")
  # a sandbox without DNS may refuse instead of failing the lookup; both are named reasons
  expect_true(dns$reason %in% c("dns_failure", "connection_refused", "timeout_before_connect"))
  expect_false(startsWith(dns$reason, "curl_exit_"))
})
