# scan_pages(): the rendered pages, read as a visitor sees them, before a deploy.
# Every rule is shown to fire on a small site with that one fault, and to stay
# quiet on the same site without it.

skip_if_not_installed("xml2")

widget <- function(x) {
  paste0(
    '<script type="application/json" data-for="w1">',
    jsonlite::toJSON(list(x = x), auto_unbox = TRUE, null = "null", na = "null"), "</script>"
  )
}
dt <- function(data = list(I(c("M2", "M3")), I(c(1.5, 2))), caption = "<caption>Heights</caption>") {
  widget(list(
    caption = caption, data = data,
    container = "<table><thead><tr><th>Station</th><th>Height</th></tr></thead></table>"
  ))
}
plotly <- function(y = 1:3, text = "Hs: 2 m", title = "Waves") {
  widget(list(
    data = list(list(x = I(seq_along(y)), y = I(y), text = I(text))),
    layout = list(title = list(text = title))
  ))
}
dygraph <- function(y = 1:3) {
  widget(list(attrs = list(title = "Hourly"), data = list(I(c("a", "b", "c")), I(y))))
}

page <- function(body = "", head = "", date = "2026-12-20") {
  c(
    "<!DOCTYPE html><html><head><title>T</title>", head, "</head><body>",
    paste0("<p>2019-01-21 to ", date, "</p>"), body, "</body></html>"
  )
}

# A small complete site; `change` replaces pages by name (NULL removes one)
site <- function(change = list(), newest = "2026-12-20T12:00:00", env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(dir, "articles"))
  dir.create(file.path(dir, "api", "v1"), recursive = TRUE)
  pages <- page_scan_pages()$page
  content <- stats::setNames(rep(list(page(c(dt(), plotly(), dygraph()))), length(pages)), pages)
  content[names(change)] <- change
  for (name in names(content)) {
    if (!is.null(content[[name]])) writeLines(content[[name]], file.path(dir, name))
  }
  if (!is.null(newest)) {
    jsonlite::write_json(
      list(data = list(observations = data.frame(time = newest))),
      file.path(dir, "api", "v1", "latest.json"), auto_unbox = TRUE
    )
  }
  dir
}
no_allow <- function(env = parent.frame()) {
  f <- withr::local_tempfile(fileext = ".tsv", .local_envir = env)
  writeLines("page\trule\twhere\ttext\treason", f)
  f
}
core <- "articles/wave_analysis.html"
other <- "articles/telemetry.html"
scan_with <- function(..., at = core) {
  scan_pages(site(stats::setNames(list(page(...)), at)), no_allow())
}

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
  no_content = "<p>Only words.</p>",
  missing_script = c(dt(), '<script src="libs/plotly.js"></script>'),
  degraded_text = c(dt(), "<p>The list could not be fetched when this page was built (today).</p>"),
  missing_value = c(dt(), "<table><tr><td>Total runtime</td><td>NA seconds</td></tr></table>"),
  empty_content = c(dt(), dt(data = list(I(character()), I(numeric())))),
  raw_output = c(dt(), "<pre><code>#&gt; [1] 3</code></pre>"),
  caption_colour = c(dt(), dt(caption = '<caption style="color: white;">Heights</caption>')),
  missing_file = c(dt(), '<img src="figure/plot.png" alt="a plot">')
)

test_that("each rule fires on its own fault, on a core page and on another page", {
  # no rule without a fixture: missing_page and data_date have tests of their own
  expect_setequal(c(names(faults), "missing_page", "data_date"), page_scan_rules()$rule)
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

test_that("what cannot be checked is undecided: never a pass, and it does not stop the deploy", {
  no_newest <- scan_pages(site(newest = NULL), no_allow())
  expect_equal(no_newest$status, "undecided")
  expect_true(no_newest$deploy)
  expect_match(no_newest$undecided, "latest.json", all = TRUE)

  no_date <- scan_pages(site(stats::setNames(list(sub("2019-01-21 to 2026-12-20", "", page(dt()))), core)), no_allow())
  expect_equal(no_date$status, "undecided")

  cut <- '<script type="application/json" data-for="w2">{"x":{"data":[1,</script>'
  broken <- scan_with(c(dt(), cut))
  expect_equal(broken$status, "undecided")
  expect_match(broken$undecided, "cannot be read")
  # a fault that was seen outranks it
  expect_equal(scan_with(c(dt(), cut, faults$missing_value))$status, "fail")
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

test_that("a page nobody listed is scanned too", {
  res <- scan_pages(site(list("articles/new.html" = page("<p>Error: no such thing</p>"))), no_allow())
  expect_identical(res$findings$page, "articles/new.html")
  expect_true(res$deploy)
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

run_scan_script <- function(site_dir) {
  root <- normalizePath(testthat::test_path("..", ".."))
  script <- file.path(root, "scripts", "scan_pages.R")
  skip_if_not(file.exists(script), "scripts/ is not in this checkout")
  out <- withr::local_tempfile()
  log <- withr::with_envvar(
    c(IRISHBUOYS_ROOT = root, GITHUB_OUTPUT = out),
    suppressWarnings(system2(
      file.path(R.home("bin"), "Rscript"), c(shQuote(script), "--site", shQuote(site_dir)),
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
    list(site(), 0L, "status=pass", "deploy=yes"),
    list(site(stats::setNames(list(page(faults$missing_value)), other)), 1L, "status=fail", "deploy=yes"),
    list(site(stats::setNames(list(page(faults$error_text)), core)), 1L, "status=fail", "deploy=no"),
    list(site(newest = NULL), 3L, "status=undecided", "deploy=yes")
  )
  for (case in cases) {
    res <- run_scan_script(case[[1]])
    expect_equal(res$exit, case[[2]], info = paste(res$log, collapse = "\n"))
    expect_true(all(c(case[[3]], case[[4]]) %in% res$outputs), info = case[[3]])
  }
  expect_equal(run_scan_script("no-such-folder")$exit, 2L)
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
  expect_equal(outputs$scan_deploy, "${{ steps.scan.outputs.deploy }}")
  expect_match(wf$jobs[["deploy-pages"]][["if"]], "needs.update-data.outputs.scan_deploy != 'no'", fixed = TRUE)
  # a dry run turns red by itself
  dry <- steps[[at("Dry run - fail when the page scan did not pass")]]
  expect_match(dry[["if"]], "dry_run != 'false' && steps.scan.outputs.status != 'pass'", fixed = TRUE)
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

# ---- the report: scripts/page_scan_alert.sh, run for real with a fake gh ----

run_scan_alert <- function(status, deploy = "yes", report = "a fault", open_issue = FALSE) {
  skip_on_os("windows")
  if (!nzchar(Sys.which("jq"))) skip("jq is not installed")
  script <- testthat::test_path("..", "..", "scripts", "page_scan_alert.sh")
  skip_if_not(dir.exists(dirname(script)), "scripts/ is not in this checkout")
  bin <- withr::local_tempdir()
  log <- file.path(bin, "calls.log")
  body <- file.path(bin, "body.txt")
  issues <- if (open_issue) '[{"number":7,"author":{"login":"app/github-actions"}}]' else "[]"
  writeLines(c(
    "#!/usr/bin/env bash",
    sprintf('echo "$@" >> %s', shQuote(log)),
    "jqexpr=''; prev=''",
    'for a in "$@"; do',
    '  if [ "$prev" = "--jq" ]; then jqexpr="$a"; fi',
    sprintf('  if [ "$prev" = "--body-file" ]; then cat "$a" > %s; fi', shQuote(body)),
    '  prev="$a"',
    "done",
    sprintf("if [ \"$1 $2\" = 'issue list' ]; then echo '%s' | jq -r \"$jqexpr\"; fi", issues),
    "if [ \"$1 $2\" = 'issue view' ]; then echo false; fi",
    "exit 0"
  ), file.path(bin, "gh"))
  Sys.chmod(file.path(bin, "gh"), "0755")
  out <- withr::with_envvar(c(
    PATH = paste0(bin, ":", Sys.getenv("PATH")), RUNNER_TEMP = bin,
    GITHUB_REPOSITORY = "o/r", GITHUB_SERVER_URL = "https://example.org", GITHUB_RUN_ID = "1",
    GITHUB_STEP_SUMMARY = file.path(bin, "summary.md"),
    SCAN_STATUS = status, SCAN_DEPLOY = deploy, SCAN_REPORT = report
  ), suppressWarnings(system2("bash", shQuote(normalizePath(script)), stdout = TRUE, stderr = TRUE)))
  list(
    exit = attr(out, "status") %||% 0L, out = out,
    calls = if (file.exists(log)) readLines(log) else character(),
    body = if (file.exists(body)) readLines(body) else character()
  )
}

test_that("every result but a pass opens one issue under the label page-scan", {
  cases <- list(
    list("fail", "yes", 0L, "::warning", "was published with the new data"),
    list("fail", "no", 1L, "::error", "keeps its previous content"),
    list("undecided", "yes", 1L, "::error", "was published"),
    list("", "", 1L, "::error", "was published"), # the scan never finished
    list("banana", "yes", 1L, "::error", "was published")
  )
  for (case in cases) {
    res <- run_scan_alert(case[[1]], case[[2]])
    expect_equal(res$exit, case[[3]], info = case[[1]])
    expect_true(any(startsWith(res$out, case[[4]])), info = case[[1]])
    expect_length(grep("^issue create .*--label page-scan,bug", res$calls), 1L)
    expect_match(paste(res$body, collapse = "\n"), case[[5]], fixed = TRUE)
  }
  # with an open issue: a comment, no second issue
  again <- run_scan_alert("fail", open_issue = TRUE)
  expect_true(any(grepl("^issue comment 7", again$calls)))
  expect_false(any(grepl("^issue create", again$calls)))
})

test_that("a pass closes the issue, and page text is never run as shell code", {
  res <- run_scan_alert("pass", open_issue = TRUE)
  expect_equal(res$exit, 0L)
  expect_true(any(grepl("^issue close 7", res$calls)))
  expect_false(any(grepl("^issue create", run_scan_alert("pass")$calls)))
  text <- "Error: $(touch pwned) 'id'"
  expect_true(text %in% run_scan_alert("fail", report = text)$body)
})

test_that("the report is a job of its own that a dry run never starts", {
  wf <- read_workflow("data-update.yml")
  job <- wf$jobs[["page-scan-alert"]]
  expect_equal(job$permissions, list(contents = "read", issues = "write"))
  expect_match(job[["if"]], "needs.mode.outputs.dry_run == 'false'", fixed = TRUE)
  expect_match(job[["if"]], "always()", fixed = TRUE)
  expect_setequal(unlist(job$needs), c("mode", "update-data"))
  step <- Filter(function(s) grepl("page_scan_alert.sh", s$run %||% "", fixed = TRUE), job$steps)
  expect_length(step, 1L)
  expect_equal(step[[1]]$env$SCAN_REPORT, "${{ needs.update-data.outputs.scan_report }}")
  expect_no_match(step[[1]]$run, "${{", fixed = TRUE)
  expect_false("page-scan-alert" %in% unlist(wf$jobs[["deploy-pages"]]$needs))
})
