# scripts/freshness_stamp.sh SOURCE FILE: the newest timestamp a source's reply
# holds. The tests run the real script on small fixture replies, so a wrong
# aggregate (min instead of max), the wrong field, or a reading of "null" as a
# date fails here instead of passing a text match on the workflow.
#   exit 0 + the timestamp, 3 when none could be read (nothing printed), 2 usage.

stamp_script <- function() {
  path <- testthat::test_path("..", "..", "scripts", "freshness_stamp.sh")
  testthat::skip_if_not(dir.exists(dirname(path)), "scripts/ is not in this checkout")
  if (!file.exists(path)) stop("scripts/freshness_stamp.sh is missing", call. = FALSE)
  normalizePath(path)
}

read_stamp <- function(source, body, raw = FALSE) {
  skip_on_os("windows")
  need_jq()
  file <- withr::local_tempfile(.local_envir = parent.frame())
  if (!is.null(body)) {
    writeLines(if (raw) body else jsonlite::toJSON(body, auto_unbox = TRUE, null = "null", na = "null"), file)
  }
  out <- suppressWarnings(system2(
    "bash", c(shQuote(stamp_script()), shQuote(source), shQuote(file)),
    stdout = TRUE, stderr = FALSE
  ))
  list(status = attr(out, "status") %||% 0L, stamp = if (length(out)) out[[1]] else "")
}

obs <- function(times) lapply(times, function(t) list(station_id = "M3", time = t))

test_that("live-api: the NEWEST observation time, whatever the order (max, not min or first)", {
  times <- c("2026-12-20T00:00:00", "2026-12-23T12:00:00", "2026-12-21T06:00:00")
  r <- read_stamp("live-api", list(data = list(observations = obs(times))))
  expect_equal(r$status, 0L)
  expect_equal(r$stamp, "2026-12-23T12:00:00")
  # reversed order gives the same answer
  r2 <- read_stamp("live-api", list(data = list(observations = obs(rev(times)))))
  expect_equal(r2$stamp, "2026-12-23T12:00:00")
})

test_that("live-api: no observations, null times or a missing field are 'not read' (3)", {
  for (body in list(
    list(data = list(observations = list())),
    list(data = list(observations = list(list(station_id = "M3", time = NULL)))),
    list(data = list()),
    list(other = 1)
  )) {
    r <- read_stamp("live-api", body)
    expect_equal(r$status, 3L)
    expect_equal(r$stamp, "")
  }
})

test_that("live-parquet: reads data.parquet_newest from status.json", {
  r <- read_stamp("live-parquet", list(data = list(parquet_newest = "2026-06-22T12:00:00Z")))
  expect_equal(r$status, 0L)
  expect_equal(r$stamp, "2026-06-22T12:00:00Z")
})

test_that("live-parquet: the field absent (before the first deploy) or null is 'not read', never a date", {
  # status.json before this change has no parquet_newest: "could not check", not fresh
  absent <- read_stamp("live-parquet", list(data = list(n_stations = 5L, date_range = c("2019-01-21", "2026-12-23"))))
  expect_equal(absent$status, 3L)
  expect_equal(absent$stamp, "")
  null <- read_stamp("live-parquet", list(data = list(parquet_newest = NULL)))
  expect_equal(null$status, 3L)
  na <- read_stamp("live-parquet", '{"data":{"parquet_newest":null}}', raw = TRUE)
  expect_equal(na$status, 3L)
})

test_that("live-parquet ignores the other dates in status.json", {
  r <- read_stamp("live-parquet", list(data = list(
    date_range = c("2019-01-21", "2026-12-23 12:00:00"),
    parquet_newest = "2026-06-22T12:00:00Z",
    stations = list(list(last_date = "2026-12-23T12:00:00Z"))
  )))
  expect_equal(r$stamp, "2026-06-22T12:00:00Z")
})

test_that("hf: the last commit of buoy_data.parquet, not of another file", {
  tree <- list(
    list(path = ".gitattributes", lastCommit = list(date = "2026-12-24T00:00:00.000Z")),
    list(path = "buoy_data.parquet", lastCommit = list(date = "2026-06-22T15:39:22.000Z"))
  )
  r <- read_stamp("hf", tree)
  expect_equal(r$status, 0L)
  expect_equal(r$stamp, "2026-06-22T15:39:22.000Z")
})

test_that("hf: no Parquet in the listing, or no commit date, is 'not read'", {
  expect_equal(read_stamp("hf", list(list(path = ".gitattributes", lastCommit = list(date = "2026-12-24T00:00:00.000Z"))))$status, 3L)
  expect_equal(read_stamp("hf", list(list(path = "buoy_data.parquet")))$status, 3L)
  expect_equal(read_stamp("hf", '{"error":"Repository not found"}', raw = TRUE)$status, 3L)
})

test_that("website: the latest last day of a period, not a lone date", {
  html <- c("(2019-01-21 to 2026-12-23) (2019-02-04 to 2026-06-18)", "built 2026-12-25 to serve")
  r <- read_stamp("website", html, raw = TRUE)
  expect_equal(r$status, 0L)
  expect_equal(r$stamp, "2026-12-23T00:00:00Z")
  expect_equal(read_stamp("website", "built 2026-12-25", raw = TRUE)$status, 3L)
})

test_that("erddap: the time on the last line of the CSV reply", {
  csv <- c("time", "UTC", "2026-12-23T12:00:00Z")
  r <- read_stamp("erddap", csv, raw = TRUE)
  expect_equal(r$status, 0L)
  expect_equal(r$stamp, "2026-12-23T12:00:00Z")
})

test_that("erddap: a header only, an HTML error page or an empty body is 'not read'", {
  for (body in list(c("time", "UTC"), "<html><body>Service Unavailable</body></html>", "")) {
    expect_equal(read_stamp("erddap", body, raw = TRUE)$status, 3L)
  }
})

test_that("a missing or invalid body is 'not read' (3), and an unknown source is a usage error (2)", {
  skip_on_os("windows")
  need_jq()
  gone <- suppressWarnings(system2(
    "bash", c(shQuote(stamp_script()), "live-api", shQuote(file.path(tempdir(), "no-such-body.json"))),
    stdout = FALSE, stderr = FALSE
  ))
  expect_equal(gone, 3L)
  expect_equal(read_stamp("live-api", "{not json", raw = TRUE)$status, 3L)
  bad <- suppressWarnings(system2(
    "bash", c(shQuote(stamp_script()), "no-such-source", shQuote(tempfile())),
    stdout = FALSE, stderr = FALSE
  ))
  expect_equal(bad, 2L)
})
