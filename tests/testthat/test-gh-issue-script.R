# scripts/gh_issue_for_label.sh: "open an issue, or comment on the open one",
# keyed by a LABEL, so one open issue cannot silence another monitor.
# Tested with a fake `gh` first on PATH that records its calls.

script_path <- function() {
  path <- testthat::test_path("..", "..", "scripts", "gh_issue_for_label.sh")
  # skip only when scripts/ itself is absent (installed package); a missing
  # script inside a checkout is a failure
  testthat::skip_if_not(dir.exists(dirname(path)), "scripts/ is not in this checkout")
  if (!file.exists(path)) stop("scripts/gh_issue_for_label.sh is missing", call. = FALSE)
  path
}

# Run the script with a fake gh. `open_for` maps label -> open issue number.
run_issue_script <- function(label, open_for = list(), title = "T", body = "B") {
  skip_on_os("windows")
  script <- script_path()
  bin <- withr::local_tempdir(.local_envir = parent.frame())
  log <- file.path(bin, "calls.log")
  fake <- c(
    "#!/usr/bin/env bash",
    sprintf('echo "$@" >> %s', shQuote(log)),
    'if [ "$1 $2" = "issue list" ]; then',
    '  while [ $# -gt 0 ]; do if [ "$1" = "--label" ]; then lab="$2"; fi; shift; done',
    '  case "$lab" in',
    vapply(names(open_for), function(l) sprintf('    "%s") echo "%s" ;;', l, open_for[[l]]), ""),
    "  esac",
    "fi",
    "exit 0"
  )
  writeLines(fake, file.path(bin, "gh"))
  Sys.chmod(file.path(bin, "gh"), "0755")
  body_file <- file.path(bin, "body.md")
  writeLines(body, body_file)
  status <- system2(
    "bash", c(shQuote(normalizePath(script)), shQuote(label), shQuote(title), shQuote(body_file)),
    env = c(paste0("PATH=", bin, ":", Sys.getenv("PATH")), "GITHUB_REPOSITORY=o/r"),
    stdout = FALSE, stderr = FALSE
  )
  calls <- if (file.exists(log)) readLines(log) else character()
  list(status = status, calls = calls)
}

test_that("with no open issue for the label it creates one carrying that label", {
  res <- run_issue_script("hf-sync")
  expect_equal(res$status, 0L)
  expect_true(any(grepl("^issue create .*--label hf-sync,bug", res$calls)))
  expect_false(any(grepl("^issue comment", res$calls)))
})

test_that("with an open issue for the label it comments on that issue and creates none", {
  res <- run_issue_script("hf-sync", open_for = list("hf-sync" = 42))
  expect_equal(res$status, 0L)
  expect_true(any(grepl("^issue comment 42 ", res$calls)))
  expect_false(any(grepl("^issue create", res$calls)))
})

test_that("an open issue under ANOTHER label does not silence this one", {
  # data-freshness #104 is open; the Hugging Face monitor must still report
  res <- run_issue_script("hf-sync", open_for = list("data-freshness" = 104))
  expect_true(any(grepl("^issue create .*--label hf-sync,bug", res$calls)))
  expect_false(any(grepl("^issue comment", res$calls)))
})

test_that("the issue lookup is by label and state, never by title", {
  res <- run_issue_script("live-api-stale")
  list_call <- grep("^issue list", res$calls, value = TRUE)
  expect_match(list_call, "--label live-api-stale")
  expect_match(list_call, "--state open")
})

test_that("a missing argument is an error (exit 2), not a silent success", {
  skip_on_os("windows")
  script <- script_path()
  status <- suppressWarnings(system2(
    "bash", c(shQuote(normalizePath(script)), "only-a-label"),
    stdout = FALSE, stderr = FALSE
  ))
  expect_equal(status, 2L)
})
