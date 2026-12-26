# scripts/gh_issue_for_label.sh
#   gh_issue_for_label.sh LABEL TITLE BODY_FILE        open an issue, or comment
#                                                      on the open one (once a day)
#   gh_issue_for_label.sh --resolve LABEL MESSAGE_FILE comment once and close, but
#                                                      only an issue the Actions bot opened
# keyed by a LABEL, so one open issue cannot silence another monitor.
#
# Tested with a fake `gh` first on PATH. The fake answers `issue list` and
# `issue view` from JSON fixtures and applies the script's own --jq expression
# with the real jq, so the expressions are executed, not just matched.

script_path <- function() {
  path <- testthat::test_path("..", "..", "scripts", "gh_issue_for_label.sh")
  # skip only when scripts/ itself is absent (installed package); a missing
  # script inside a checkout is a failure
  testthat::skip_if_not(dir.exists(dirname(path)), "scripts/ is not in this checkout")
  if (!file.exists(path)) stop("scripts/gh_issue_for_label.sh is missing", call. = FALSE)
  path
}

bot <- "app/github-actions"
today <- "2026-12-25"

# `open_for`: label -> list of issues, each list(number, author, created, comments)
# where comments is a list of list(author, created). `fail` makes every gh call fail.
fake_gh <- function(dir, open_for = list(), fail = FALSE) {
  for (label in names(open_for)) {
    issues <- lapply(open_for[[label]], function(i) {
      list(
        number = i$number,
        author = list(login = i$author %||% bot),
        createdAt = i$created %||% "2026-12-01T05:30:00Z"
      )
    })
    writeLines(
      jsonlite::toJSON(issues, auto_unbox = TRUE),
      file.path(dir, paste0("list_", label, ".json"))
    )
    for (i in open_for[[label]]) {
      view <- list(
        createdAt = i$created %||% "2026-12-01T05:30:00Z",
        author = list(login = i$author %||% bot),
        comments = lapply(i$comments %||% list(), function(cm) {
          list(author = list(login = cm$author %||% bot), createdAt = cm$created)
        })
      )
      writeLines(
        jsonlite::toJSON(view, auto_unbox = TRUE),
        file.path(dir, paste0("view_", i$number, ".json"))
      )
    }
  }
  log <- file.path(dir, "calls.log")
  fake <- c(
    "#!/usr/bin/env bash",
    sprintf('echo "$@" >> %s', shQuote(log)),
    if (fail) c("echo 'gh: simulated failure' >&2", "exit 1"),
    'dir="$(dirname "$0")"',
    "jqexpr=''; label=''; prev=''",
    'for a in "$@"; do',
    '  if [ "$prev" = "--jq" ]; then jqexpr="$a"; fi',
    '  if [ "$prev" = "--label" ]; then label="$a"; fi',
    '  prev="$a"',
    "done",
    'if [ "$1 $2" = "issue list" ]; then',
    '  f="$dir/list_${label}.json"; [ -f "$f" ] || echo "[]" > "$f"',
    '  jq -r "$jqexpr" "$f"',
    'elif [ "$1 $2" = "issue view" ]; then',
    '  jq -r "$jqexpr" "$dir/view_$3.json"',
    "fi",
    "exit 0"
  )
  writeLines(fake, file.path(dir, "gh"))
  Sys.chmod(file.path(dir, "gh"), "0755")
  invisible(log)
}

run_issue_script <- function(args, open_for = list(), fail = FALSE, body = "B") {
  skip_on_os("windows")
  need_jq()
  script <- script_path()
  bin <- withr::local_tempdir(.local_envir = parent.frame())
  log <- fake_gh(bin, open_for, fail)
  body_file <- file.path(bin, "body.md")
  writeLines(body, body_file)
  args <- sub("BODY_FILE", body_file, args, fixed = TRUE)
  status <- suppressWarnings(system2(
    "bash", c(shQuote(normalizePath(script)), shQuote(args)),
    env = c(
      paste0("PATH=", bin, ":", Sys.getenv("PATH")),
      "GITHUB_REPOSITORY=o/r", paste0("ISSUE_TODAY=", today)
    ),
    stdout = FALSE, stderr = FALSE
  ))
  calls <- if (file.exists(log)) readLines(log) else character()
  list(status = status, calls = calls)
}

raise <- function(label, ...) run_issue_script(c(label, "T", "BODY_FILE"), ...)
resolve <- function(label, ...) run_issue_script(c("--resolve", label, "BODY_FILE"), ...)

issue <- function(number, author = bot, created = "2026-12-01T05:30:00Z", comments = list()) {
  list(number = number, author = author, created = created, comments = comments)
}

# ---- raising ----

test_that("with no open issue for the label it creates one carrying that label", {
  res <- raise("hf-sync")
  expect_equal(res$status, 0L)
  expect_true(any(grepl("^issue create .*--label hf-sync,bug", res$calls)))
  expect_false(any(grepl("^issue comment", res$calls)))
})

test_that("with an open issue for the label it comments on that issue and creates none", {
  res <- raise("hf-sync", open_for = list("hf-sync" = list(issue(42))))
  expect_equal(res$status, 0L)
  expect_true(any(grepl("^issue comment 42 ", res$calls)))
  expect_false(any(grepl("^issue create", res$calls)))
})

test_that("an open issue under ANOTHER label does not silence this one", {
  # data-freshness #104 has been open since October; a new monitor must still report
  res <- raise("hf-sync", open_for = list("data-freshness" = list(issue(104))))
  expect_true(any(grepl("^issue create .*--label hf-sync,bug", res$calls)))
  expect_false(any(grepl("^issue comment", res$calls)))
})

test_that("the issue lookup is by label and state, never by title", {
  res <- raise("live-api-stale")
  list_call <- grep("^issue list", res$calls, value = TRUE)
  expect_match(list_call, "--label live-api-stale")
  expect_match(list_call, "--state open")
})

test_that("at most one comment per UTC day: an issue the bot opened today gets none", {
  res <- raise("hf-sync", open_for = list("hf-sync" = list(
    issue(42, created = paste0(today, "T05:30:00Z"))
  )))
  expect_equal(res$status, 0L)
  expect_false(any(grepl("^issue comment", res$calls)))
  expect_false(any(grepl("^issue create", res$calls)))
})

test_that("at most one comment per UTC day: a bot comment from today blocks another", {
  res <- raise("hf-sync", open_for = list("hf-sync" = list(
    issue(42, comments = list(list(created = paste0(today, "T05:30:00Z"))))
  )))
  expect_false(any(grepl("^issue comment", res$calls)))
})

test_that("a bot comment from yesterday does not block today's", {
  res <- raise("hf-sync", open_for = list("hf-sync" = list(
    issue(42, comments = list(list(created = "2026-12-24T17:30:00Z")))
  )))
  expect_true(any(grepl("^issue comment 42 ", res$calls)))
})

test_that("a person's comment today does not use up the bot's comment", {
  res <- raise("hf-sync", open_for = list("hf-sync" = list(
    issue(42, comments = list(list(author = "JohnGavin", created = paste0(today, "T09:00:00Z"))))
  )))
  expect_true(any(grepl("^issue comment 42 ", res$calls)))
})

test_that("a failed gh call fails the script: an alert that could not be raised is not success", {
  res <- raise("hf-sync", fail = TRUE)
  expect_false(res$status == 0L)
})

test_that("a missing argument is an error (exit 2), not a silent success", {
  skip_on_os("windows")
  script <- script_path()
  expect_equal(
    suppressWarnings(system2("bash", c(shQuote(normalizePath(script)), "only-a-label"), stdout = FALSE, stderr = FALSE)),
    2L
  )
  expect_equal(
    suppressWarnings(system2("bash", c(shQuote(normalizePath(script)), "--resolve", "only-a-label"), stdout = FALSE, stderr = FALSE)),
    2L
  )
})

# ---- resolving ----

test_that("resolve comments once and closes an open issue the bot opened under that label", {
  res <- resolve("stale-hf", open_for = list("stale-hf" = list(issue(7))))
  expect_equal(res$status, 0L)
  comment <- grep("^issue comment 7 ", res$calls)
  close <- grep("^issue close 7", res$calls)
  expect_length(comment, 1L)
  expect_length(close, 1L)
  expect_lt(comment, close) # the explanation comes first
})

test_that("resolve closes nothing that a person opened, even under the same label", {
  res <- resolve("stale-hf", open_for = list("stale-hf" = list(issue(7, author = "JohnGavin"))))
  expect_equal(res$status, 0L)
  expect_false(any(grepl("^issue (comment|close)", res$calls)))
})

test_that("resolve closes only the bot's issue when both kinds carry the label", {
  res <- resolve("stale-hf", open_for = list("stale-hf" = list(
    issue(7, author = "JohnGavin"), issue(8)
  )))
  expect_false(any(grepl("^issue (comment|close) 7", res$calls)))
  expect_true(any(grepl("^issue close 8", res$calls)))
})

test_that("resolve touches only the label it is given", {
  res <- resolve("stale-hf", open_for = list("data-freshness" = list(issue(104))))
  expect_false(any(grepl("^issue (comment|close)", res$calls)))
  list_call <- grep("^issue list", res$calls, value = TRUE)
  expect_match(list_call, "--label stale-hf")
  expect_match(list_call, "--state open")
})

test_that("resolve with nothing open does nothing and succeeds", {
  res <- resolve("stale-hf")
  expect_equal(res$status, 0L)
  expect_false(any(grepl("^issue (comment|close|create)", res$calls)))
})

test_that("a failed gh call fails resolve too", {
  res <- resolve("stale-hf", fail = TRUE)
  expect_false(res$status == 0L)
})
