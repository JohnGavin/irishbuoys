# scripts/freshness_classify.sh LIMIT_HOURS TIMESTAMP
#   exit 0 fresh, 1 stale, 3 could not decide (unparseable, empty, in the future)
# FRESHNESS_NOW (epoch seconds) fixes the clock for tests.

classify_script <- function() {
  path <- testthat::test_path("..", "..", "scripts", "freshness_classify.sh")
  testthat::skip_if_not(dir.exists(dirname(path)), "scripts/ is not in this checkout")
  if (!file.exists(path)) stop("scripts/freshness_classify.sh is missing", call. = FALSE)
  normalizePath(path)
}

classify <- function(limit, timestamp, now = "2026-12-25T12:00:00Z") {
  skip_on_os("windows")
  script <- classify_script()
  now_epoch <- as.numeric(as.POSIXct(now, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
  out <- suppressWarnings(system2(
    "bash", c(shQuote(script), shQuote(limit), shQuote(timestamp)),
    stdout = TRUE, stderr = FALSE,
    env = paste0("FRESHNESS_NOW=", format(now_epoch, scientific = FALSE))
  ))
  list(status = attr(out, "status") %||% 0L, word = if (length(out)) out[[1]] else "")
}

test_that("a timestamp inside the limit is fresh (exit 0)", {
  r <- classify(96, "2026-12-23T06:00:00Z") # 54 h old
  expect_equal(r$status, 0L)
  expect_match(r$word, "^fresh")
})

test_that("a timestamp beyond the limit is stale (exit 1)", {
  r <- classify(96, "2026-06-22T12:00:00Z")
  expect_equal(r$status, 1L)
  expect_match(r$word, "^stale")
})

test_that("the boundary: exactly at the limit is fresh, one hour past is stale", {
  expect_equal(classify(96, "2026-12-21T12:00:00Z")$status, 0L)
  expect_equal(classify(96, "2026-12-21T11:00:00Z")$status, 1L)
})

test_that("an HTTP Last-Modified date is understood", {
  expect_equal(classify(96, "Wed, 23 Dec 2026 13:09:32 GMT")$status, 0L)
  expect_equal(classify(96, "Mon, 22 Jun 2026 15:39:22 GMT")$status, 1L)
})

test_that("a fractional-second ISO date (Hugging Face) is understood", {
  expect_equal(classify(96, "2026-06-22T15:39:22.000Z")$status, 1L)
  expect_equal(classify(96, "2026-12-25T10:39:22.000Z")$status, 0L)
})

test_that("empty, null, garbage and future timestamps are 'could not decide' (3), never fresh", {
  for (bad in c("", "null", "not a date", "2099-01-01T00:00:00Z")) {
    r <- classify(96, bad)
    expect_equal(r$status, 3L, info = bad)
    expect_match(r$word, "^unknown", info = bad)
  }
})

test_that("a bad limit is a usage error (2)", {
  expect_equal(classify("abc", "2026-12-25T10:00:00Z")$status, 2L)
})
