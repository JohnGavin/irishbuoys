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

# ---- why every call failed in CI, and what the page says when GitHub is away ----

test_that("a long token of GitHub Actions reaches GitHub instead of a format check", {
  skip_if_not_installed("gh")
  env <- load_telemetry_plan()
  long <- paste0("ghs_", strrep("a", 300), ".", strrep("b", 200)) # made up
  sent <- NULL
  fake <- function(endpoint, ..., .token = NULL, .send_headers = NULL) {
    # gh looks for a token of its own, and checks its form, only when .token is NULL
    if (is.null(.token)) stop("Invalid GitHub PAT format", call. = FALSE)
    sent <<- .send_headers
    list(endpoint = endpoint, args = list(...))
  }
  res <- env$github_get("GET /x", per_page = 1, gh_call = fake, token = long)
  expect_identical(sent, c(Authorization = paste("Bearer", long)))
  expect_identical(res$args, list(per_page = 1))
  # without a token gh does its usual search
  plain <- function(endpoint, ...) names(list(...))
  expect_identical(env$github_get("GET /x", per_page = 1, gh_call = plain, token = ""), "per_page")
})

test_that("a reply is never kept on disk: the token would be kept with it", {
  env <- load_telemetry_plan()
  withr::local_options(gh_cache = NULL)
  seen <- list()
  fake <- function(endpoint, ...) seen[[length(seen) + 1L]] <<- getOption("gh_cache")
  env$github_get("GET /x", gh_call = fake, token = "ghs_madeup")
  env$github_get("GET /x", gh_call = fake, token = "") # gh finds a token itself
  expect_identical(seen, list(FALSE, FALSE))
  expect_null(getOption("gh_cache")) # as it was
  # gh reads this option
  skip_if_not_installed("gh")
  source_of_gh <- unlist(lapply(ls(asNamespace("gh")), function(f) deparse(get(f, asNamespace("gh")))))
  expect_true(any(grepl('getOption("gh_cache")', source_of_gh, fixed = TRUE)))
})

test_that("the arguments used exist in gh::gh()", {
  skip_if_not_installed("gh")
  expect_true(all(c(".token", ".send_headers") %in% names(formals(gh::gh))))
})

test_that("with GitHub away the page has a plain sentence, no error text and no NA", {
  env <- load_telemetry_plan()
  away <- fake_gh(fail = "Invalid GitHub PAT format")
  ga <- suppressWarnings(env$fetch_github_activity("o", "r", gh_fun = away$fn))
  stubs <- list(telemetry_github_activity = ga, github_unavailable_note = env$github_unavailable_note)
  for (target in c("table_telemetry_github_activity", "table_telemetry_ci_workflows")) {
    said <- as.character(eval_target("plan_telemetry.R", "plan_telemetry", target, stubs))
    expect_match(said, "could not be fetched when this page was built", fixed = TRUE, info = target)
    expect_no_match(said, "PAT|token|NA|[Ee]rror", info = target)
    # the scan reports it (so a lasting failure is noticed) but not as an error
    found <- irishbuoys:::.scan_texts(gsub("<[^>]+>", "", said), "page text")
    expect_identical(found$rule, "degraded_text", info = target)
  }
})
