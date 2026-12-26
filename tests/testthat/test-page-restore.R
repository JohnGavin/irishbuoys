# When a page with the buoy data is broken, its last good copy from the published
# site takes its place, so that the new data can be published. The published site
# is a folder here, read through a file:// address.

skip_if_not_installed("xml2")

core <- "articles/wave_analysis.html"
own <- "articles/wave_analysis_files/libs/chart.js"
day1 <- as.POSIXct("2026-12-20 08:00:00", tz = "UTC")
day2 <- day1 + 2 * 86400
broken <- "<p>The x target has not been built.</p>"

# a page that needs a script of its own; `mark` tells the versions apart
with_script <- function(mark, body = dt()) {
  page(c(body, sprintf("<p>%s</p>", mark), '<script src="wave_analysis_files/libs/chart.js"></script>'))
}
new_site <- function(content, script = "new script", env = parent.frame()) {
  dir <- site(stats::setNames(list(content), core), env = env)
  dir.create(file.path(dir, dirname(own)), recursive = TRUE)
  writeLines(script, file.path(dir, own))
  dir
}
keep_good <- function(dir, live, now = day2, ...) {
  suppressMessages(scan_and_keep_good(
    dir, if (nzchar(live)) paste0("file://", normalizePath(live)) else "", no_allow(), now = now, wait = 0, ...
  ))
}
# a site as the workflow publishes it: scanned, with its record of good pages
published <- function(env = parent.frame()) {
  live <- new_site(with_script("first version"), "old script", env = env)
  expect_equal(keep_good(live, "", now = day1)$status, "pass")
  live
}
text_of <- function(dir, file = core) paste(readLines(file.path(dir, file)), collapse = "\n")
versions_of <- function(dir) jsonlite::fromJSON(file.path(dir, "page_versions.json"))

test_that("a good site records its core pages, when they were built and their files", {
  v <- versions_of(published())
  expect_setequal(names(v), with(page_scan_pages(), page[core]))
  expect_equal(v[[core]]$built, "2026-12-20T08:00:00Z")
  expect_setequal(names(v[[core]]$files), c(core, own))
})

test_that("a broken core page is replaced by the last good copy; new data and other pages stay new", {
  live <- published()
  dir <- new_site(with_script("second version", broken))
  res <- keep_good(dir, live)
  expect_true(res$deploy)
  expect_equal(res$status, "fail") # shown in an older version: never a pass
  expect_equal(res$older, data.frame(page = core, built = "2026-12-20T08:00:00Z"))
  shown <- text_of(dir)
  expect_match(shown, "first version", fixed = TRUE)
  expect_match(shown, "older version of this page, built on 2026-12-20 08:00 UTC", fixed = TRUE)
  expect_equal(text_of(dir, own), "old script") # its scripts come along
  expect_no_match(text_of(dir, "articles/dashboard_static.html"), "older version", fixed = TRUE)
  expect_match(text_of(dir, "api/v1/latest.json"), "2026-12-20T12", fixed = TRUE)
  # the report says which page is old, since when, and why
  lines <- page_scan_lines(res)
  expect_match(lines, "^OLDER VERSION SHOWN \\| articles/wave_analysis.html \\| built 2026-12-20", all = FALSE)
  expect_match(lines, "^WHY THE NEW ONE IS NOT SHOWN .*has not been built", all = FALSE)
  # the replaced site passes as far as the blocking rules go
  expect_true(scan_pages(dir, no_allow())$deploy)
})

test_that("a page that stays broken keeps its first date and gets one note", {
  first <- new_site(with_script("second version", broken))
  keep_good(first, published())
  second <- new_site(with_script("third version", broken))
  res <- keep_good(second, first, now = day2 + 86400)
  expect_true(res$deploy)
  expect_equal(res$older$built, "2026-12-20T08:00:00Z")
  expect_length(gregexpr("older version of this page", text_of(second), fixed = TRUE)[[1]], 1L)
  # and a good page after that is new again
  third <- new_site(with_script("fourth version"))
  expect_equal(keep_good(third, second, now = day2 + 2 * 86400)$status, "pass")
  expect_equal(versions_of(third)[[core]]$built, "2026-12-24T08:00:00Z")
})

test_that("a missing core page is replaced too", {
  dir <- new_site(NULL)
  expect_true(keep_good(dir, published())$deploy)
  expect_true(file.exists(file.path(dir, core)))
})

test_that("without a copy that is known to be good the site is held back, and nothing is changed", {
  spoil <- list(
    "no record of good pages" = function(live) unlink(file.path(live, "page_versions.json")),
    "no record of good pages" = function(live) writeLines("<html>404</html>", file.path(live, "page_versions.json")),
    "could not be fetched unchanged" = function(live) unlink(file.path(live, own)),
    "could not be fetched unchanged" = function(live) write("changed", file.path(live, core), append = TRUE),
    "no record of a good copy" = function(live) {
      v <- jsonlite::fromJSON(file.path(live, "page_versions.json"), simplifyVector = FALSE)
      names(v[[core]]$files)[2] <- "articles/wave_analysis_files/../../index.html"
      jsonlite::write_json(v, file.path(live, "page_versions.json"), auto_unbox = TRUE)
    },
    # recorded as good, but the scan of today finds it broken
    "does not pass the scan either" = function(live) {
      writeLines(with_script("first version", broken), file.path(live, core))
      write_page_versions(live, core, now = day1)
    }
  )
  for (i in seq_along(spoil)) {
    live <- published()
    spoil[[i]](live)
    dir <- new_site(with_script("second version", broken))
    before <- text_of(dir)
    res <- keep_good(dir, live, tries = 2L)
    expect_false(res$deploy, info = names(spoil)[i])
    expect_match(res$no_copy, names(spoil)[i], fixed = TRUE, info = names(spoil)[i])
    expect_identical(text_of(dir), before, info = names(spoil)[i])
    expect_equal(text_of(dir, own), "new script", info = names(spoil)[i])
    expect_false(file.exists(file.path(dir, "page_versions.json")), info = names(spoil)[i])
    expect_match(page_scan_lines(res), "^NO GOOD COPY", all = FALSE)
  }
})

test_that("a fault that does not stop a deploy fetches nothing", {
  dir <- new_site(with_script("second version", c(dt(), "<p>Total: NA kn</p>")))
  res <- keep_good(dir, "", on_first = function(res) stop("asked for a copy"))
  expect_true(res$deploy)
  expect_equal(nrow(res$older), 0L)
})

test_that("the script says no before it fetches, and yes after a good copy was put in", {
  skip_on_cran()
  root <- normalizePath(testthat::test_path("..", ".."))
  script <- file.path(root, "scripts", "scan_pages.R")
  skip_if_not(file.exists(script), "scripts/ is not in this checkout")
  live <- published()
  dir <- new_site(with_script("second version", broken))
  out <- withr::local_tempfile()
  log <- withr::with_envvar(
    c(IRISHBUOYS_ROOT = root, GITHUB_OUTPUT = out),
    suppressWarnings(system2(
      file.path(R.home("bin"), "Rscript"),
      c(shQuote(script), "--site", shQuote(dir), "--live", shQuote(paste0("file://", normalizePath(live)))),
      stdout = TRUE, stderr = TRUE
    ))
  )
  expect_equal(attr(log, "status"), 1L)
  said <- readLines(out)
  # the last value counts: a scan stopped during the download leaves "no" behind
  expect_equal(grep("^deploy=", said, value = TRUE), c("deploy=no", "deploy=yes"))
  expect_equal(
    grep("^older=", said, value = TRUE), c("older=", "older=articles/wave_analysis.html (built 2026-12-20T08:00:00Z)")
  )
})
