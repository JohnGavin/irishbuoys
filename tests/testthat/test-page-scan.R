# scan_pages(): the rendered pages, read as a visitor sees them, before a deploy.
# Every rule is shown to fire on a small site with that one fault, and to stay
# quiet on the same site without it.

skip_if_not_installed("xml2")

test_that("a clean site passes and may be deployed", {
  res <- scan_pages(site(), no_allow())
  expect_equal(res$status, "pass")
  expect_true(res$deploy)
  expect_equal(nrow(res$findings), 0L)
  expect_length(res$undecided, 0L)
  expect_setequal(res$pages, page_scan_pages()$page)
})

# one fault per rule: the body of the page (it keeps the good table unless told)
faults <- list(
  error_text = c(dt(), "<p>The <code>x</code> target has not been built.</p>"),
  broken_widget = c(dt(), widget(json = "")),
  no_content = "<p>Only words.</p>",
  missing_script = c(dt(), '<script src="libs/plotly.js"></script>'),
  unavailable_text = c(dt(), "<p>Station data not available for M4 since 3 December.</p>"),
  degraded_text = c(dt(), "<p>The list could not be fetched when this page was built (today).</p>"),
  missing_value = c(dt(), "<table><tr><td>Total runtime</td><td>NA seconds</td></tr></table>"),
  empty_content = c(dt(), dt(data = list(I(character()), I(numeric())))),
  raw_output = c(dt(), "<pre><code>#&gt; [1] 3</code></pre>"),
  caption_colour = c(dt(), dt(caption = '<caption style="color: white;">Heights</caption>')),
  missing_file = c(dt(), '<img src="figure/plot.png" alt="a plot">')
)

test_that("each rule fires on its own fault, on a core page and on another page", {
  # no rule without a fixture: these three have tests of their own
  expect_setequal(c(names(faults), "missing_page", "data_date", "unlisted_page"), page_scan_rules()$rule)
  rules <- page_scan_rules()
  for (rule in names(faults)) {
    on_core <- scan_with(faults[[rule]])
    expect_equal(on_core$status, "fail", info = rule)
    expect_identical(unique(on_core$findings$rule), rule, info = rule)
    expect_identical(on_core$deploy, !rules$blocks[rules$rule == rule], info = rule)
    on_other <- scan_with(faults[[rule]], at = other)
    expect_identical(unique(on_other$findings$rule), rule, info = rule)
    expect_true(on_other$deploy, info = rule) # a page without the buoy data never stops a deploy
  }
})

test_that("a missing, empty or cut off page is a fault, and stops the deploy when it is a core page", {
  for (bad in list(NULL, "", "<html><body><p>2019-01-21 to")) {
    res <- scan_pages(site(stats::setNames(list(bad), core)), no_allow())
    expect_identical(res$findings$rule, "missing_page")
    expect_false(res$deploy)
    res <- scan_pages(site(stats::setNames(list(bad), other)), no_allow())
    expect_identical(res$findings$rule, "missing_page")
    expect_true(res$deploy)
  }
  expect_false(scan_pages(site(list("index.html" = NULL)), no_allow())$deploy)
})

test_that("a period that does not fit the newest observation is a fault, in both directions", {
  expect_equal(scan_with(dt(), date = "2026-12-19")$status, "pass") # a day apart is rounding
  for (date in c("2026-06-22", "2026-12-26")) {
    res <- scan_with(dt(), date = date)
    expect_identical(res$findings$rule, "data_date")
    expect_match(res$findings$text, date, fixed = TRUE)
    expect_true(res$deploy)
  }
})

test_that("a chart over the whole period that ends early is a fault, an event list or one buoy is not", {
  title <- function(to, from = "2019-01-21") sprintf("Waves (%s to %s)", from, to)
  said <- scan_with(plotly(title = title("2026-06-22")))
  expect_identical(said$findings$rule, "data_date")
  expect_match(said$findings$where, "Waves")
  # the title is right and the data of the chart is not
  drawn <- scan_with(dygraph(title = title("2026-12-20"), last = "2026-06-22"))
  expect_identical(drawn$findings$rule, "data_date")
  expect_match(drawn$findings$text, "2026-06-22", fixed = TRUE)
  expect_true(drawn$deploy)
  table <- scan_with(dt(caption = paste0("<caption>", title("2026-06-22"), "</caption>")))
  expect_identical(table$findings$rule, "data_date")
  fine <- c(
    plotly(title = title("2026-12-20")), dygraph(title = title("2026-12-20")),
    plotly(title = title("2026-06-18", from = "2019-02-04")), # from the first to the last event
    dygraph(title = "Waves - M4 Hourly", last = "2026-03-29") # a buoy that fell silent
  )
  expect_equal(scan_with(fine)$status, "pass")
})

test_that("what cannot be checked is undecided: never a pass, and it does not stop the deploy", {
  no_newest <- scan_pages(site(newest = NULL), no_allow())
  expect_equal(no_newest$status, "undecided")
  expect_true(no_newest$deploy)
  expect_match(no_newest$undecided, "latest.json", all = TRUE)

  no_date <- scan_pages(site(stats::setNames(list(sub("2019-01-21 to 2026-12-20", "", page(dt()))), core)), no_allow())
  expect_equal(no_date$status, "undecided")

  # valid data in a form the scan does not know: the browser may well draw it
  odd <- widget(json = '{"x":{"layout":5,"data":[]}}')
  strange <- scan_with(c(dt(), odd))
  expect_equal(strange$status, "undecided")
  expect_true(strange$deploy)
  expect_match(strange$undecided, "a form this scan does not know")
  expect_identical(names(strange$undecided), core) # which page it is about
  # a fault that was seen outranks it
  expect_equal(scan_with(c(dt(), odd, faults$missing_value))$status, "fail")
})

test_that("a chart or table whose data is not valid, or not there, is a fault that stops a core page", {
  bad <- list(
    empty = widget(json = ""),
    cut = widget(json = '{"x":{"data":[1,'),
    bare_nan = widget(json = '{"x":{"layout":{},"data":[{"x":[1],"y":[NaN]}]}}'), # a browser refuses it
    nothing = widget(json = "{}"),
    no_data = widget_place("lost"),
    no_place = widget_data("homeless", '{"x":{"layout":{},"data":[{"x":[1],"y":[1]}]}}')
  )
  for (name in names(bad)) {
    res <- scan_with(c(dt(), bad[[name]]))
    expect_identical(res$findings$rule, "broken_widget", info = name)
    expect_false(res$deploy, info = name)
    expect_true(scan_with(c(dt(), bad[[name]]), at = other)$deploy, info = name)
  }
  # many of them on one page are one line with a count
  many <- scan_with(c(dt(), rep(bad$empty, 1), widget(json = ""), widget(json = "")))
  expect_equal(many$findings$n, 3L)
})

test_that("ordinary sentences do not stop a deploy, errors of R and unbuilt results do", {
  p <- function(x) paste0("<p>", x, "</p>")
  reported <- c(
    "Station data not available for M4 since 3 December.",
    "Quality-controlled readings from M6 are not yet available."
  )
  for (x in reported) {
    res <- scan_with(c(dt(), p(x)))
    expect_identical(res$findings$rule, "unavailable_text", info = x)
    expect_true(res$deploy, info = x)
  }
  silent <- c(
    "Error in Hs (m): median 0.12", "Error: 0.12 m", "Error: 0.12", "Error: 12 m at M6", "Error: 5 knots in gusts",
    "Error: 2 standard deviations", "Error: 2019-01-21 to 2026-12-20", "A new buoy has two sensors."
  )
  for (x in silent) expect_equal(scan_with(c(dt(), p(x)))$status, "pass", info = x)
  stops <- c(
    "Error in f(x) : no data", "Error in f(x): no data", "Error in `f()`:\n! no data", "Error: no data",
    "Error:\n! no data", "Error in x + 1 : non-numeric argument to binary operator",
    "## Error in `f()`:\n## ! no data", "## Error: no data", "#&gt; Error in f(x): no data",
    "Error in pkg::f(x) : no data", "object 'x' not found", "object \u2018x\u2019 not found",
    "RF model not available. Run targets::tar_make()", "The x target has not been built.",
    "Error: 2 targets failed", "Error: 1 target errored", "## Error: 3 arguments passed to 'sin' which requires 1"
  )
  for (x in stops) {
    res <- scan_with(c(dt(), "<details><summary>More</summary><pre><code>", x, "</code></pre></details>"))
    expect_true("error_text" %in% res$findings$rule, info = x)
    expect_false(res$deploy, info = x)
  }
  # knitr marks the output of a chunk that stopped, whatever its words
  marked <- '<div class="cell-output cell-output-error"><pre><code>stopped</code></pre></div>'
  expect_false(scan_with(c(dt(), marked))$deploy)
})

test_that("text inside tables and charts is read", {
  cases <- list(
    c("missing_value", dt(data = list(I(c("M2", "M3")), I(c("NA m", "2 m"))))),
    c("missing_value", dt(data = list(I(c("M2", "M3")), I(c("NA", "2"))))),
    c("missing_value", plotly(text = "Station: M2<br>Wind: NA kn<br>Hs: 2 m")),
    c("missing_value", dt(caption = "<caption>From NA to 2026</caption>")),
    c("error_text", plotly(title = "RF model not available. Run targets::tar_make()")),
    c("error_text", dt(data = list(I("M2"), I("Error in f(x) : no data")))),
    c("empty_content", plotly(y = numeric())),
    c("empty_content", dygraph(y = c(NA, NA, NA))),
    c("empty_content", plotly(y = c(NA, NA, NA))), # x alone draws nothing
    c("empty_content", plotly(y = c("NaN", "NaN"))),
    c("empty_content", dt(data = list(I(c("M2", "M3")), I(c(NA, NA)))))
  )
  for (case in cases) {
    res <- scan_with(c(dt(), case[2]))
    expect_identical(res$findings$rule, case[1], info = case[2])
  }
  col <- scan_with(dt(data = list(I(c("M2", "M3")), I(c(NA, NA)))))
  expect_match(col$findings$text, "Height", fixed = TRUE) # the empty column is named
})

test_that("a chart of more than a million characters is read to its end", {
  big <- plotly(y = seq_len(3e5), text = c(rep("Hs: 2 m", 10), "Wind: NA kn"))
  expect_gt(nchar(big), 1e6)
  res <- scan_with(big)
  expect_length(res$undecided, 0L)
  expect_identical(res$findings$rule, "missing_value")
})

test_that("legitimate text is left alone", {
  fine <- c(
    dt(data = list(I(c("M2", "M3")), I(c(NA, 2)))), # one missing reading is a blank cell
    "<p>Tests for NULL, NA, empty inputs, boundary conditions</p>",
    "<p>Methods: delta-method, from standard errors. OOB = out-of-bag error, on 30% of data.</p>",
    "<p>The NAO index and INFOMAR are other things. Information is not lost.</p>",
    "<p>Readings are not available for calm hours.</p>",
    '<pre class="sourceCode r"><code class="sourceCode r">x &lt;- NA\n#&gt; Error: no\ntar_make()</code></pre>',
    "<style>body.dark-mode caption { color: #fff !important; } caption { color: inherit; }</style>",
    "<script>var x = 'Error: has not been built';</script>",
    '<script src="https://example.org/a.js"></script><img alt="a" src="data:image/png;base64,AAAA">'
  )
  res <- scan_with(fine)
  expect_equal(res$status, "pass", info = paste(res$findings$rule, res$findings$text, collapse = "; "))
})

test_that("a page nobody listed is scanned too, and reported as not in the list", {
  clean <- scan_pages(site(list("articles/new.html" = page(dt()))), no_allow())
  expect_identical(clean$findings$page, "articles/new.html")
  expect_identical(clean$findings$rule, "unlisted_page")
  expect_match(page_scan_lines(clean), "not in the list")
  expect_true(clean$deploy)
  faulty <- scan_pages(site(list("articles/new.html" = page("<p>Error: no such thing</p>"))), no_allow())
  expect_setequal(faulty$findings$rule, c("error_text", "unlisted_page"))
  expect_true(faulty$deploy)
})

test_that("a full page outside the listed places is a fault, a redirect at an old address is not", {
  put <- function(file, html) {
    dir <- site()
    dir.create(dirname(file.path(dir, file)), showWarnings = FALSE)
    writeLines(html, file.path(dir, file))
    scan_pages(dir, no_allow())
  }
  redirect <- function(to) sprintf('<html><head><meta http-equiv="refresh" content="0; url=%s"></head></html>', to)
  old <- "vignettes/wave_analysis.html"
  expect_equal(put(old, redirect("../articles/wave_analysis.html"))$status, "pass")
  full <- put(old, page(c(dt(), "<p>Error: no such thing</p>")))
  expect_equal(full$status, "fail")
  expect_true(full$deploy)
  expect_setequal(full$findings$rule, c("unlisted_page", "error_text")) # it is read too
  expect_identical(unique(full$findings$page), old)
  # only a small page that leads to the listed page of the same name counts as a redirect
  expect_equal(put(old, redirect("../articles/telemetry.html"))$status, "fail")
  expect_equal(put(old, c(redirect("../articles/wave_analysis.html"), strrep("x", 5000)))$status, "fail")
  expect_equal(put("other/deep.html", page(dt()))$findings$rule, "unlisted_page")
})

test_that("a page that its own script fills needs one line in the list, and its data", {
  with_line <- rbind(page_scan_pages(), data.frame(
    page = "articles/script.html", core = FALSE, content = FALSE, dated = FALSE, data_script = "own-data"
  ))
  scan_it <- function(data, list_it = TRUE) {
    body <- c("<table><thead><tr><th>Hs</th></tr></thead><tbody></tbody></table>", data)
    dir <- site(list("articles/script.html" = page(body)))
    if (list_it) testthat::local_mocked_bindings(page_scan_pages = function() with_line, .package = "irishbuoys")
    scan_pages(dir, no_allow())
  }
  own <- function(json) sprintf('<script id="own-data" type="application/json">%s</script>', json)
  expect_equal(scan_it(own('{"model":[1,2]}'))$status, "pass")
  # not listed: the empty table and the missing line are both reported
  expect_setequal(scan_it(own('{"model":[1,2]}'), FALSE)$findings$rule, c("empty_content", "unlisted_page"))
  for (bad in c("", own(""), own("{}"), own('{"model":[1,'))) {
    expect_identical(scan_it(bad)$findings$rule, "broken_widget", info = bad)
  }
})

# ---- the allow-list ----

test_that("an allowed text is no fault, only for its page, rule and place", {
  allow <- no_allow()
  row <- function(...) write(paste(c(...), collapse = "\t"), allow, append = TRUE)
  row(core, "missing_value", "table row: Total runtime", "NA seconds", "a made-up reason for this test")
  bad <- page(faults$missing_value)
  expect_equal(scan_pages(site(stats::setNames(list(bad), core)), allow)$status, "pass")
  expect_equal(scan_pages(site(stats::setNames(list(bad), other)), allow)$status, "fail")
  elsewhere <- page(sub("Total runtime", "Average", faults$missing_value))
  expect_equal(scan_pages(site(stats::setNames(list(elsewhere), core)), allow)$status, "fail")
})

test_that("an allow-list row without a reason, or that is too wide, is refused", {
  rows <- list(
    c(core, "missing_value", "*", "NA", ""),
    c(core, "missing_value", "*", "*", "excuses a whole rule of a page"),
    c("*", "missing_value", "*", "NA", "excuses every page at once"),
    c(core, "no_such_rule", "*", "NA", "the rule does not exist")
  )
  for (r in rows) {
    allow <- no_allow()
    write(paste(r, collapse = "\t"), allow, append = TRUE)
    expect_error(read_page_scan_allow(allow), "Not usable", info = paste(r, collapse = "|"))
  }
})

test_that("the allow-list of the package can be read, and names known pages", {
  allow <- read_page_scan_allow(system.file("page_scan", "allow.tsv", package = "irishbuoys"))
  expect_gt(nrow(allow), 0L)
  expect_true(all(allow$page %in% page_scan_pages()$page))
})

# ---- captions: the rule, and the sources ----

test_that("only a style rule that gives every caption one colour is found", {
  expect_length(caption_colour_rules("caption, .table caption { color: white !important; }"), 1L)
  expect_length(caption_colour_rules("@media screen { table > caption{font-size:1em;color:#FFF} }"), 1L)
  expect_length(caption_colour_rules("body.dark-mode caption { color: #fff; }"), 0L)
  expect_length(caption_colour_rules("caption { color: inherit; background-color: red; }"), 0L)
  expect_length(caption_colour_rules("figcaption { color: red; } .caption-note { color: red; }"), 0L)
})

test_that("no source file gives a table caption a fixed colour", {
  root <- testthat::test_path("..", "..")
  skip_if_not(dir.exists(file.path(root, "vignettes")), "source tree not available")
  files <- c(
    list.files(file.path(root, c("R", "R/tar_plans")), "\\.R$", full.names = TRUE),
    list.files(file.path(root, c("vignettes", "inst/articles")), "\\.(qmd|scss)$", full.names = TRUE),
    list.files(file.path(root, "_includes"), "\\.html$", full.names = TRUE)
  )
  expect_gt(length(files), 20L)
  tag <- function(text) {
    calls <- regmatches(text, gregexpr("tags\\$caption\\(\\s*style = \"[^\"]*\"", text, perl = TRUE))[[1]]
    any(irishbuoys:::.fixed_colour(sub("^.*style = \"", "", calls)))
  }
  # it can go red
  expect_true(tag("htmltools::tags$caption(\n  style = \"caption-side: top; color: white;\", x)"))
  for (f in files) {
    text <- paste(readLines(f, warn = FALSE), collapse = "\n")
    expect_false(tag(text), info = basename(f))
    if (!endsWith(f, ".R")) expect_length(caption_colour_rules(text), 0L)
  }
})

test_that("dark mode gives captions a light colour", {
  path <- testthat::test_path("..", "..", "_includes", "toolbar.html")
  skip_if_not(file.exists(path), "source tree not available")
  css <- gsub("\\s+", " ", paste(readLines(path, warn = FALSE), collapse = " "))
  expect_match(css, "body\\.dark-mode caption,[^{}]*\\{ color: #ffffff !important; \\}")
})

# ---- the script and the workflow ----

run_scan_script <- function(site_dir, live = NULL) {
  root <- normalizePath(testthat::test_path("..", ".."))
  script <- file.path(root, "scripts", "scan_pages.R")
  skip_if_not(file.exists(script), "scripts/ is not in this checkout")
  out <- withr::local_tempfile()
  log <- withr::with_envvar(
    c(IRISHBUOYS_ROOT = root),
    suppressWarnings(system2(
      file.path(R.home("bin"), "Rscript"), c(
        shQuote(script), "--site", shQuote(site_dir), "--outputs", shQuote(out), if (!is.null(live)) c("--live", shQuote(live))
      ),
      stdout = TRUE, stderr = TRUE
    ))
  )
  list(
    exit = attr(log, "status") %||% 0L, log = log,
    outputs = if (file.exists(out)) readLines(out) else character()
  )
}

test_that("the script has one exit status per outcome and publishes the answer", {
  skip_on_cran()
  cases <- list(
    list(site(), 0L, "status=pass", "deploy=yes", "unchecked=no"),
    list(site(stats::setNames(list(page(faults$missing_value)), other)), 1L, "status=fail", "deploy=yes", "unchecked=no"),
    list(site(stats::setNames(list(page(faults$error_text)), core)), 1L, "status=fail", "deploy=no", "unchecked=no"),
    list(site(newest = NULL), 3L, "status=undecided", "deploy=yes", "unchecked=yes"),
    # a minor fault does not hide that something could not be checked
    list(
      site(stats::setNames(list(page(faults$missing_value)), other), newest = NULL),
      1L, "status=fail", "deploy=yes", "unchecked=yes"
    )
  )
  for (case in cases) {
    res <- run_scan_script(case[[1]])
    expect_equal(res$exit, case[[2]], info = paste(res$log, collapse = "\n"))
    expect_true(all(unlist(case[3:5]) %in% res$outputs), info = case[[3]])
  }
  expect_equal(run_scan_script("no-such-folder")$exit, 2L)
})

test_that("what was not checked is in the report, however many faults there are", {
  many <- sprintf("<p>Station %d: NA kn</p>", 1:60)
  lines <- page_scan_lines(scan_pages(site(stats::setNames(list(page(c(dt(), many))), core), newest = NULL), no_allow()))
  expect_length(lines, 41L)
  expect_match(lines, "^NOT CHECKED", all = FALSE)
})

test_that("a page text cannot end the code block of the report", {
  res <- scan_with(c(dt(), "<p>Error: ``` $(touch pwned) @someone</p>"))
  expect_no_match(page_scan_lines(res), "`", fixed = TRUE)
})

test_that("the scan runs on what will be published, before the upload and the deploy", {
  wf <- read_workflow("data-update.yml")
  steps <- workflow_steps(wf, "update-data")
  at <- function(pattern) {
    which(vapply(steps, function(s) grepl(pattern, paste(s$name, s$run, collapse = " ")), NA))[1]
  }
  scan <- at("scripts/scan_pages.R")
  expect_gt(scan, at("Generate landing page"))
  expect_lt(scan, at("Upload built site artifact"))
  expect_null(steps[[scan]][["if"]]) # also in a dry run
  expect_equal(steps[[scan]]$id, "scan")
  # the result travels in the outputs, so the Hugging Face copy does not wait for the pages
  expect_true(steps[[scan]][["continue-on-error"]])
  outputs <- wf$jobs[["update-data"]]$outputs
  expect_equal(outputs$scan_deploy, "${{ steps.scan-result.outputs.deploy }}")
  expect_equal(outputs$scan_older, "${{ steps.scan-result.outputs.older }}")
  expect_equal(outputs$scan_unchecked, "${{ steps.scan-result.outputs.unchecked }}")
  expect_equal(outputs$scan_outcome, "${{ steps.scan.outcome }}")
  expect_equal(steps[[scan]][["timeout-minutes"]], 10L)
  # the good copies come from the site this workflow publishes
  expect_match(steps[[scan]]$run, "--live https://johngavin.github.io/irishbuoys", fixed = TRUE)
  expect_match(wf$jobs[["deploy-pages"]][["if"]], "needs.update-data.outputs.scan_deploy != 'no'", fixed = TRUE)
  # a dry run turns red by itself
  dry <- steps[[at("Dry run - fail when the page scan did not pass")]]
  expect_match(dry[["if"]], "dry_run != 'false' && steps.scan-result.outputs.status != 'pass'", fixed = TRUE)
})

test_that("a step of its own publishes the result file, so a killed scan cannot lose it", {
  skip_on_os("windows")
  steps <- workflow_steps(read_workflow("data-update.yml"), "update-data")
  ids <- vapply(steps, function(s) s$id %||% "", "")
  scan <- which(ids == "scan")
  expect_identical(ids[scan + 1L], "scan-result")
  step <- steps[[scan + 1L]]
  expect_equal(step[["if"]], "always()")
  file <- regmatches(steps[[scan]]$run, regexpr("(?<=--outputs )\\S+?(?=\")", steps[[scan]]$run, perl = TRUE))
  expect_equal(file, "$RUNNER_TEMP/page_scan_outputs")
  run <- function(result) {
    dir <- withr::local_tempdir()
    if (!is.null(result)) writeLines(result, file.path(dir, "page_scan_outputs"))
    out <- file.path(dir, "out")
    file.create(out)
    withr::with_envvar(c(RUNNER_TEMP = dir, GITHUB_OUTPUT = out), {
      code <- system2("bash", c("-e", "-c", shQuote(step$run)), stdout = FALSE, stderr = FALSE)
    })
    expect_equal(code, 0L)
    readLines(out)
  }
  expect_equal(run(c("status=fail", "deploy=no")), c("status=fail", "deploy=no"))
  expect_length(run(NULL), 0L) # the scan never got that far: "did not finish"
})

test_that("the pages are moved, not copied, and a redirect stays at each old address", {
  skip_on_os("windows")
  steps <- workflow_steps(read_workflow("data-update.yml"), "update-data")
  step <- Filter(function(s) grepl("docs/articles", s$run %||% "") && grepl("^Move", s$name %||% ""), steps)
  expect_length(step, 1L)
  dir <- withr::local_tempdir()
  old <- file.path(dir, "docs", "vignettes")
  dir.create(file.path(old, "wave_analysis_files", "libs"), recursive = TRUE)
  dir.create(file.path(old, "data"))
  writeLines("rows", file.path(old, "data", "buoy_data.parquet"))
  writeLines("the page", file.path(old, "wave_analysis.html"))
  writeLines("a script", file.path(old, "wave_analysis_files", "libs", "a.js"))
  writeLines(step[[1]]$run, file.path(dir, "step.sh"))
  code <- withr::with_dir(dir, system2("bash", c("-e", "step.sh"), stdout = FALSE, stderr = FALSE))
  expect_equal(code, 0L)
  new <- file.path(dir, "docs", "articles")
  expect_equal(readLines(file.path(new, "wave_analysis.html")), "the page")
  expect_equal(readLines(file.path(new, "wave_analysis_files", "libs", "a.js")), "a script")
  expect_setequal(list.files(old), c(
    "data", "wave_analysis.html", "explore_waves.html", "telemetry.html", "dashboard_static.html", "api-usage.html"
  ))
  expect_equal(readLines(file.path(old, "data", "buoy_data.parquet")), "rows") # for the Hugging Face job
  left <- paste(readLines(file.path(old, "wave_analysis.html")), collapse = "\n")
  # the script keeps ?query and #anchor; the refresh is for a browser without scripts
  expect_match(left, 'location.replace("../articles/wave_analysis.html" + location.search + location.hash)', fixed = TRUE)
  expect_match(left, '<noscript><meta http-equiv="refresh" content="0; url=../articles/wave_analysis.html"></noscript>',
               fixed = TRUE)
  expect_true(.is_redirect(file.path(dir, "docs"), "vignettes/wave_analysis.html"))
})

test_that("the workflow renders and links the pages the scan expects", {
  wf <- read_workflow("data-update.yml")
  runs <- vapply(workflow_steps(wf, "update-data"), function(s) paste(s$run, collapse = ""), "")
  want <- sub("\\.html$", "", basename(grep("^articles/(?!validation)", page_scan_pages()$page, value = TRUE, perl = TRUE)))
  names_in <- function(pattern) {
    line <- regmatches(runs, regexpr(pattern, runs, perl = TRUE))
    strsplit(trimws(line[1]), "\\s+")[[1]]
  }
  expect_setequal(names_in("(?<=for qmd in )[^;]+"), want)
  expect_setequal(names_in("(?<=for name in )[^;]+"), want)
  links <- unlist(regmatches(runs, gregexpr("(?<=add_link \")[^\"]+", runs, perl = TRUE)))
  expect_setequal(sub("\\.html$", "", links), want)
})

test_that("the landing page links the pages with the data even when their render failed", {
  skip_on_os("windows")
  wf <- read_workflow("data-update.yml")
  step <- Filter(function(s) grepl("Generate landing page", s$name %||% ""), workflow_steps(wf, "update-data"))[[1]]
  dir <- withr::local_tempdir()
  script <- file.path(dir, "step.sh")
  writeLines(step$run, script)
  withr::with_dir(dir, suppressWarnings(system2("bash", "step.sh", stdout = FALSE, stderr = FALSE)))
  html <- paste(readLines(file.path(dir, "docs", "index.html")), collapse = "")
  expect_match(html, "articles/dashboard_static.html", fixed = TRUE)
  expect_match(html, "articles/wave_analysis.html", fixed = TRUE)
  expect_no_match(html, "telemetry.html", fixed = TRUE)
})

# ---- the report: scripts/page_scan_alert.sh, run for real with a fake gh ----

all_labels <- c("page-scan", "page-older-version", "site-held-back", "page-scan-unfinished")

# `open` are the labels under which the bot has an open issue; `wrote_today` are
# those it already wrote on today
run_scan_alert <- function(status, deploy = "yes", older = "", report = "a fault", open = character(),
                           wrote_today = character(), outcome = "failure", result = "success",
                           unchecked = if (status == "undecided") "yes" else "no") {
  skip_on_os("windows")
  need_jq()
  script <- testthat::test_path("..", "..", "scripts", "page_scan_alert.sh")
  skip_if_not(dir.exists(dirname(script)), "scripts/ is not in this checkout")
  bin <- withr::local_tempdir()
  log <- file.path(bin, "calls.log")
  body <- file.path(bin, "body.txt")
  for (label in open) {
    number <- match(label, all_labels)
    writeLines(sprintf('[{"number":%d,"author":{"login":"app/github-actions"}}]', number), file.path(bin, label))
    writeLines(if (label %in% wrote_today) "true" else "false", file.path(bin, paste0("view", number)))
  }
  writeLines(c(
    "#!/usr/bin/env bash",
    sprintf('echo "$@" >> %s', shQuote(log)),
    "dir=\"$(dirname \"$0\")\"; jqexpr=''; label=''; prev=''",
    'for a in "$@"; do',
    '  if [ "$prev" = "--jq" ]; then jqexpr="$a"; fi',
    '  if [ "$prev" = "--label" ]; then label="$a"; fi',
    sprintf('  if [ "$prev" = "--body-file" ]; then case "$a" in *body.md) cat "$a" >> %s;; esac; fi', shQuote(body)),
    '  prev="$a"',
    "done",
    "if [ \"$1 $2\" = 'issue list' ]; then",
    '  if [ -f "$dir/$label" ]; then jq -r "$jqexpr" "$dir/$label"; fi',
    "fi",
    "if [ \"$1 $2\" = 'issue view' ]; then cat \"$dir/view$3\"; fi",
    "exit 0"
  ), file.path(bin, "gh"))
  Sys.chmod(file.path(bin, "gh"), "0755")
  out <- withr::with_envvar(c(
    PATH = paste0(bin, ":", Sys.getenv("PATH")), RUNNER_TEMP = bin,
    GITHUB_REPOSITORY = "o/r", GITHUB_SERVER_URL = "https://example.org", GITHUB_RUN_ID = "1",
    GITHUB_STEP_SUMMARY = file.path(bin, "summary.md"),
    SCAN_STATUS = status, SCAN_DEPLOY = deploy, SCAN_OLDER = older, SCAN_REPORT = report,
    SCAN_OUTCOME = outcome, SCAN_UNCHECKED = unchecked, UPDATE_RESULT = result
  ), suppressWarnings(system2("bash", shQuote(normalizePath(script)), stdout = TRUE, stderr = TRUE)))
  calls <- if (file.exists(log)) readLines(log) else character()
  closed <- as.integer(sub("^issue close (\\d+).*$", "\\1", grep("^issue close", calls, value = TRUE)))
  list(
    exit = attr(out, "status") %||% 0L, out = out, calls = calls,
    created = sub("^.*--label ([a-z-]+),bug.*$", "\\1", grep("^issue create", calls, value = TRUE)),
    closed = all_labels[closed],
    body = if (file.exists(body)) paste(readLines(body), collapse = "\n") else ""
  )
}

test_that("every outcome but a pass opens one issue under its own label, and says what was published", {
  old <- "articles/wave_analysis.html (built 2026-12-20T08:00:00Z)"
  cases <- list(
    list(list("fail"), 0L, "::warning", "page-scan", "was published with the new data"),
    list(list("fail", older = old), 1L, "::error", "page-older-version", old),
    list(list("fail", "no"), 1L, "::error", "site-held-back", "keeps its previous content"),
    list(list("undecided"), 1L, "::error", "page-scan-unfinished", "nobody knows"),
    list(list("", "", outcome = "failure"), 1L, "::error", "page-scan-unfinished", "did not finish"),
    list(list("", "", outcome = "cancelled", result = "cancelled"), 1L, "::error", "page-scan-unfinished",
         "nothing was published by this run"),
    list(list("", "", outcome = "", result = "failure"), 1L, "::error", "page-scan-unfinished",
         "nothing was published by this run"),
    list(list("fail", result = "failure"), 0L, "::warning", "page-scan", "nothing was published by this run"),
    list(list("banana"), 1L, "::error", "page-scan-unfinished", "did not finish")
  )
  for (case in cases) {
    res <- do.call(run_scan_alert, case[[1]])
    info <- paste(unlist(case[[1]]), collapse = "|")
    expect_equal(res$exit, case[[2]], info = info)
    expect_true(any(startsWith(res$out, case[[3]])), info = info)
    expect_identical(res$created, case[[4]], info = info)
    expect_match(res$body, case[[5]], fixed = TRUE, info = info)
    expect_no_match(res$body, "found no broken page", fixed = TRUE)
  }
  # with an open issue: a comment, no second issue
  again <- run_scan_alert("fail", open = "page-scan")
  expect_true(any(grepl("^issue comment 1", again$calls)))
  expect_length(again$created, 0L)
})

test_that("a serious outcome after a minor one on the same day is not silent", {
  for (later in list(list("fail", "no"), list("fail", older = "x (built y)"), list("undecided"))) {
    res <- do.call(run_scan_alert, c(later, list(open = "page-scan", wrote_today = "page-scan")))
    expect_length(res$created, 1L)
    expect_false(res$created == "page-scan")
  }
  # held back after an older page was shown: again a label of its own
  expect_identical(
    run_scan_alert("fail", "no", open = "page-older-version", wrote_today = "page-older-version")$created,
    "site-held-back"
  )
})

test_that("an outcome closes the reports it proves wrong, and no other", {
  closed_by <- function(...) run_scan_alert(..., open = all_labels)$closed
  expect_setequal(closed_by("pass"), all_labels)
  expect_setequal(closed_by("fail"), setdiff(all_labels, "page-scan"))
  expect_setequal(closed_by("fail", unchecked = "yes"), c("page-older-version", "site-held-back"))
  expect_setequal(closed_by("fail", unchecked = ""), c("page-older-version", "site-held-back")) # nobody said "no"
  expect_identical(closed_by("fail", older = "x (built y)"), "site-held-back")
  expect_length(closed_by("fail", "no"), 0L)
  expect_length(closed_by("undecided"), 0L)
  expect_length(closed_by("", ""), 0L)
  # nothing was published, so the public site is as it was
  expect_length(closed_by("pass", result = "failure"), 0L)
})

test_that("a minor fault does not hide that something could not be checked", {
  # the report is cut off after 40 lines, so its words decide nothing
  res <- run_scan_alert("fail", unchecked = "yes", report = "report only | telemetry | NA")
  expect_equal(res$exit, 1L)
  expect_setequal(res$created, c("page-scan", "page-scan-unfinished"))
  expect_match(res$body, "nobody knows", fixed = TRUE)
  # also when the minor fault was written about today, and beside an older page
  muted <- run_scan_alert("fail", unchecked = "yes", open = "page-scan", wrote_today = "page-scan")
  expect_identical(muted$created, "page-scan-unfinished")
  expect_equal(muted$exit, 1L)
  expect_setequal(
    run_scan_alert("fail", older = "x (built y)", unchecked = "yes")$created, c("page-older-version", "page-scan-unfinished")
  )
  # nothing was published: one issue, whose report names what was not checked
  expect_identical(run_scan_alert("fail", "no", unchecked = "yes")$created, "site-held-back")
  expect_identical(run_scan_alert("undecided")$created, "page-scan-unfinished")
  # words of a page in the report raise nothing
  expect_identical(run_scan_alert("fail", report = "NOT CHECKED | x")$created, "page-scan")
})

test_that("a run that never reached the scan says nothing about the pages", {
  res <- run_scan_alert("", "", outcome = "skipped", result = "failure")
  expect_equal(res$exit, 0L)
  expect_length(res$calls, 0L)
})

test_that("page text in the report is never run as shell code", {
  text <- "Error: $(touch pwned) 'id'"
  expect_match(run_scan_alert("fail", report = text)$body, text, fixed = TRUE)
  expect_length(run_scan_alert("pass")$created, 0L)
})

test_that("the report is a job of its own that a dry run never starts", {
  wf <- read_workflow("data-update.yml")
  job <- wf$jobs[["page-scan-alert"]]
  expect_equal(job$permissions, list(contents = "read", issues = "write"))
  expect_match(job[["if"]], "needs.mode.outputs.dry_run == 'false'", fixed = TRUE)
  expect_match(job[["if"]], "always()", fixed = TRUE)
  # also when update-data failed or was stopped at the scan
  expect_match(job[["if"]], "needs.update-data.result != 'skipped'", fixed = TRUE)
  expect_setequal(unlist(job$needs), c("mode", "update-data"))
  step <- Filter(function(s) grepl("page_scan_alert.sh", s$run %||% "", fixed = TRUE), job$steps)
  expect_length(step, 1L)
  env <- step[[1]]$env
  for (name in c("status", "deploy", "older", "report", "outcome", "unchecked")) {
    expect_equal(env[[paste0("SCAN_", toupper(name))]], sprintf("${{ needs.update-data.outputs.scan_%s }}", name))
  }
  expect_equal(env$UPDATE_RESULT, "${{ needs.update-data.result }}")
  expect_no_match(step[[1]]$run, "${{", fixed = TRUE)
  expect_false("page-scan-alert" %in% unlist(wf$jobs[["deploy-pages"]]$needs))
})
