# scripts/freshness_classify.sh LIMIT_HOURS TIMESTAMP
#   exit 0 fresh, 1 stale, 3 could not decide (unparseable, empty, in the future)
# FRESHNESS_NOW (epoch seconds) fixes the clock for tests.

classify_script <- function() {
  path <- testthat::test_path("..", "..", "scripts", "freshness_classify.sh")
  testthat::skip_if_not(dir.exists(dirname(path)), "scripts/ is not in this checkout")
  if (!file.exists(path)) stop("scripts/freshness_classify.sh is missing", call. = FALSE)
  normalizePath(path)
}

# `shell` and `path` let a test run the script under the macOS system tools
# (BSD date, bash 3.2) instead of the Nix ones.
classify <- function(limit, timestamp, now = "2026-12-25T12:00:00Z",
                     shell = "bash", path = NULL) {
  skip_on_os("windows")
  script <- classify_script()
  now_epoch <- as.numeric(as.POSIXct(now, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
  env <- paste0("FRESHNESS_NOW=", format(now_epoch, scientific = FALSE))
  if (!is.null(path)) env <- c(env, paste0("PATH=", path))
  out <- suppressWarnings(system2(
    shell, c(shQuote(script), shQuote(limit), shQuote(timestamp)),
    stdout = TRUE, stderr = FALSE, env = env
  ))
  list(status = attr(out, "status") %||% 0L, word = if (length(out)) out[[1]] else "")
}

# TRUE when /bin/date is the BSD one (macOS): it has -j and no -d with a string.
bsd_date_available <- function() {
  file.exists("/bin/date") && file.exists("/bin/bash") &&
    system2("/bin/date", c("-j", "-u", "-f", "%Y-%m-%d", "2026-01-01", "+%s"),
      stdout = FALSE, stderr = FALSE
    ) == 0L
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

# ---- timestamps without a Z (latest.json is written without one) ----

no_z <- c(
  fresh = "2026-12-25T10:00:00",
  stale = "2026-06-22T12:00:00"
)

test_that("a timestamp without Z is read as UTC (Linux / GNU date path)", {
  expect_equal(classify(96, no_z[["fresh"]])$status, 0L)
  expect_equal(classify(96, no_z[["stale"]])$status, 1L)
  expect_equal(classify(96, "2026-12-25 10:00:00")$status, 0L)
  expect_equal(classify(96, "2026-12-25T10:00:00.000")$status, 0L)
  expect_equal(classify(96, "2026-12-25T10:00")$status, 0L)
  # UTC, not the local zone: 12:00 now and 12:00 stamp is 0 h old either way,
  # but a stamp 97 h before now is stale only if the zone is not applied twice
  expect_equal(classify(96, "2026-12-21T11:00:00")$status, 1L)
  expect_equal(classify(96, "2026-12-21T12:00:00")$status, 0L)
})

test_that("a timestamp without Z is read as UTC on macOS (BSD date, bash 3.2)", {
  skip_if_not(bsd_date_available(), "no BSD date on this system")
  sys <- "/usr/bin:/bin"
  for (stamp in c(no_z[["fresh"]], "2026-12-25 10:00:00", "2026-12-25T10:00:00Z",
                  "2026-12-25T10:00:00.000Z")) {
    r <- classify(96, stamp, shell = "/bin/bash", path = sys)
    expect_equal(r$status, 0L, info = stamp)
  }
  expect_equal(classify(96, no_z[["stale"]], shell = "/bin/bash", path = sys)$status, 1L)
  expect_equal(classify(96, "2026-12-21T11:00:00", shell = "/bin/bash", path = sys)$status, 1L)
  expect_equal(classify(96, "2026-12-21T12:00:00", shell = "/bin/bash", path = sys)$status, 0L)
  # the HTTP date form too
  expect_equal(
    classify(96, "Wed, 23 Dec 2026 13:09:32 GMT", shell = "/bin/bash", path = sys)$status, 0L
  )
  expect_equal(classify(96, "garbage", shell = "/bin/bash", path = sys)$status, 3L)
})

test_that("words GNU date would accept ('now', 'yesterday') are 'could not decide'", {
  for (bad in c("now", "yesterday", "today", "2026-12-25", "10:00", "1 hour ago")) {
    expect_equal(classify(96, bad)$status, 3L, info = bad)
  }
})

test_that("the limit is applied: 100 h old is stale at 96 h and at 72 h, fresh at 120 h", {
  # a 9,600 h limit (a typo) would call this fresh; the three values pin the limit's effect
  old <- "2026-12-21T08:00:00Z" # 100 h before the default 'now'
  expect_equal(classify(96, old)$status, 1L)
  expect_equal(classify(72, old)$status, 1L)
  expect_equal(classify(120, old)$status, 0L)
  expect_equal(classify(9600, old)$status, 0L)
})
