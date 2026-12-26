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

# a port where nobody answers: the connection is made, and nothing comes
silent_url <- function(env = parent.frame()) {
  for (port in sample(20000:40000, 20L)) {
    s <- tryCatch(serverSocket(port), error = function(e) NULL)
    if (!is.null(s)) {
      withr::defer(close(s), envir = env)
      return(sprintf("http://127.0.0.1:%d/site", port))
    }
  }
  skip("no free port")
}

test_that("fetching has one time limit for all files, and then the site is held back with that reason", {
  dir <- new_site(with_script("second version", broken))
  before <- text_of(dir)
  took <- system.time(res <- suppressMessages(scan_and_keep_good(dir, silent_url(), no_allow(), budget = 2)))
  expect_lt(took[["elapsed"]], 20)
  expect_false(res$deploy)
  expect_match(res$no_copy, "took longer than the time allowed", fixed = TRUE)
  expect_identical(text_of(dir), before)
  # the limit also holds between files and for the pauses between tries
  live <- published()
  unlink(file.path(live, own))
  took <- system.time(res <- suppressMessages(scan_and_keep_good(
    dir, paste0("file://", normalizePath(live)), no_allow(), now = day2, budget = 2, wait = 60
  )))
  expect_lt(took[["elapsed"]], 20)
  expect_match(res$no_copy, "took longer than", fixed = TRUE)
  # the default leaves room in the 10 minutes of the workflow step
  expect_equal(formals(scan_and_keep_good)$budget, 300)
})

test_that("a published site that does not answer is not called a site without a record", {
  dir <- new_site(with_script("second version", broken))
  res <- suppressMessages(scan_and_keep_good(dir, "http://127.0.0.1:9/site", no_allow(), now = day2))
  expect_false(res$deploy)
  expect_match(res$no_copy, "the published site could not be read", fixed = TRUE)
  expect_no_match(res$no_copy, "no record", fixed = TRUE)
})

test_that("a record whose date is not real, or lies in the future, is not used", {
  dates <- list("2026-13-45T99:00:00Z", "2026-02-30T08:00:00Z", "2026-12-22T08:00:01Z", "2099-01-01T00:00:00Z",
                "yesterday", list("a", "b"), 5, NULL)
  for (built in dates) {
    live <- published()
    path <- file.path(live, "page_versions.json")
    v <- jsonlite::fromJSON(path, simplifyVector = FALSE)
    v[[core]]["built"] <- list(built)
    jsonlite::write_json(v, path, auto_unbox = TRUE, null = "null")
    res <- keep_good(new_site(with_script("second version", broken)), live)
    expect_false(res$deploy, info = format(built))
    expect_match(res$no_copy, "no usable date", fixed = TRUE, info = format(built))
  }
})

test_that("a record in a form nobody planned for is no record, not an R error", {
  for (text in c("5", "[1,2]", "null", '"x"', "{}", sprintf('{"%s":null}', core), sprintf('{"%s":[1]}', core))) {
    live <- published()
    writeLines(text, file.path(live, "page_versions.json"))
    res <- keep_good(new_site(with_script("second version", broken)), live)
    expect_false(res$deploy, info = text)
    expect_match(res$no_copy, "the published site has no record", fixed = TRUE, info = text)
  }
})

test_that("a core page that could not be checked is not recorded as good; its earlier record is kept", {
  odd <- widget(json = '{"x":{"layout":5,"data":[]}}')
  live <- published()
  dir <- new_site(with_script("second version", c(dt(), odd)))
  res <- keep_good(dir, live)
  expect_equal(res$status, "undecided")
  expect_true(res$deploy)
  v <- versions_of(dir)
  expect_identical(v[[core]], versions_of(live)[[core]])
  expect_equal(v[["index.html"]]$built, "2026-12-22T08:00:00Z") # the others are new
  # no earlier record, or no published site to ask: no record
  for (url in c("", normalizePath(new_site(NULL)))) {
    dir <- new_site(with_script("second version", c(dt(), odd)))
    expect_true(keep_good(dir, url)$deploy)
    expect_setequal(names(versions_of(dir)), c("index.html", "articles/dashboard_static.html"))
  }
  # an older copy was checked when it was put in, whatever the new data lacks
  dir <- new_site(with_script("third version", broken))
  unlink(file.path(dir, "api"), recursive = TRUE)
  keep_good(dir, live)
  expect_equal(versions_of(dir)[[core]]$built, "2026-12-20T08:00:00Z")
})

test_that("a fault that does not stop a deploy fetches nothing", {
  dir <- new_site(with_script("second version", c(dt(), "<p>Total: NA kn</p>")))
  res <- keep_good(dir, "", on_first = function(res) stop("asked for a copy"))
  expect_true(res$deploy)
  expect_equal(nrow(res$older), 0L)
})

test_that("the script says yes after a good copy was put in, and no when it is killed before", {
  skip_on_cran()
  root <- normalizePath(testthat::test_path("..", ".."))
  script <- file.path(root, "scripts", "scan_pages.R")
  skip_if_not(file.exists(script), "scripts/ is not in this checkout")
  live <- published()
  dir <- new_site(with_script("second version", broken))
  out <- withr::local_tempfile()
  log <- withr::with_envvar(
    c(IRISHBUOYS_ROOT = root),
    suppressWarnings(system2(
      file.path(R.home("bin"), "Rscript"),
      c(shQuote(script), "--site", shQuote(dir), "--live", shQuote(paste0("file://", normalizePath(live))),
        "--outputs", shQuote(out)),
      stdout = TRUE, stderr = TRUE
    ))
  )
  expect_equal(attr(log, "status"), 1L)
  said <- readLines(out)
  expect_equal(grep("^deploy=", said, value = TRUE), "deploy=yes")
  expect_equal(
    grep("^older=", said, value = TRUE), "older=articles/wave_analysis.html (built 2026-12-20T08:00:00Z)"
  )

  # killed while it waits for the published site: the file is there, and whole
  skip_on_os("windows")
  dir <- new_site(with_script("second version", broken))
  killed <- withr::local_tempfile()
  pid <- withr::local_tempfile()
  command <- paste(
    "echo $$ >", shQuote(pid), "; exec", shQuote(file.path(R.home("bin"), "Rscript")), shQuote(script),
    "--site", shQuote(dir), "--live", shQuote(silent_url()), "--outputs", shQuote(killed)
  )
  withr::with_envvar(
    c(IRISHBUOYS_ROOT = root),
    system2("bash", c("-c", shQuote(command)), wait = FALSE, stdout = FALSE, stderr = FALSE)
  )
  for (i in 1:120) if (file.exists(killed)) break else Sys.sleep(0.5)
  tools::pskill(as.integer(readLines(pid)), tools::SIGKILL)
  said <- readLines(killed)
  expect_equal(grep("^(status|deploy)=", said, value = TRUE), c("status=fail", "deploy=no"))
  end <- sub("^report<<", "", grep("^report<<", said, value = TRUE))
  expect_identical(said[length(said)], end)
})
