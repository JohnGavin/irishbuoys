# telemetry_github_activity: issue/PR counts and error handling.
#
# The old code asked for per_page = 1 and took length() of the answer, so every
# count was 0 or 1 whatever the repository held, and an error ("Invalid GitHub
# PAT format") was stored as if it were a result.

load_telemetry_plan <- function() {
  skip_if_not_installed("targets")
  path <- testthat::test_path("..", "..", "R", "tar_plans", "plan_telemetry.R")
  skip_if_not(file.exists(path), "plan files are not in this checkout")
  env <- new.env(parent = globalenv())
  sys.source(path, env)
  env
}

fake_gh <- function(total = 137L, fail = NULL) {
  calls <- new.env()
  calls$n <- 0L
  calls$queries <- character()
  fn <- function(endpoint, ...) {
    calls$n <- calls$n + 1L
    args <- list(...)
    if (!is.null(fail)) stop(fail, call. = FALSE)
    if (grepl("search/issues", endpoint, fixed = TRUE)) {
      calls$queries <- c(calls$queries, args$q)
      # a real answer holds ONE item (per_page = 1) but the true total
      return(list(total_count = total, items = list(list(number = 1L))))
    }
    list(workflow_runs = list(list(
      name = "Data Update", conclusion = "success", created_at = "2026-12-23T06:00:00Z"
    )))
  }
  list(fn = fn, calls = calls)
}

test_that("counts come from total_count, not from the length of a one-item page", {
  env <- load_telemetry_plan()
  gh <- fake_gh(total = 137L)
  res <- env$fetch_github_activity("o", "r", gh_fun = gh$fn)
  expect_true(res$ok)
  expect_identical(res$issues_open, 137L)
  expect_identical(res$issues_closed, 137L)
  expect_identical(res$prs_open, 137L)
  expect_identical(res$prs_closed, 137L)
  # one search per (kind, state): issues and PRs are asked separately
  expect_setequal(
    gh$calls$queries,
    c(
      "repo:o/r is:issue is:open", "repo:o/r is:issue is:closed",
      "repo:o/r is:pr is:open", "repo:o/r is:pr is:closed"
    )
  )
  expect_equal(nrow(res$recent_workflows), 1L)
})

test_that("an error is reported as an error with NA counts, and warns", {
  env <- load_telemetry_plan()
  gh <- fake_gh(fail = "Invalid GitHub PAT format")
  expect_warning(
    res <- env$fetch_github_activity("o", "r", gh_fun = gh$fn),
    "Invalid GitHub PAT format"
  )
  expect_false(res$ok)
  expect_match(res$error, "Invalid GitHub PAT format")
  expect_true(is.na(res$issues_open))
  expect_true(is.na(res$prs_closed))
})

test_that("a reply without total_count is an error, not a count of zero", {
  env <- load_telemetry_plan()
  odd <- function(endpoint, ...) list(items = list())
  expect_warning(res <- env$fetch_github_activity("o", "r", gh_fun = odd))
  expect_false(res$ok)
  expect_true(is.na(res$issues_open))
})

test_that("the target is asked again on every run, so an error is not kept", {
  env <- load_telemetry_plan()
  tgt <- Filter(
    function(t) identical(t$settings$name, "telemetry_github_activity"),
    env$plan_telemetry
  )
  expect_length(tgt, 1)
  expect_equal(tgt[[1]]$cue$mode, "always")
})
