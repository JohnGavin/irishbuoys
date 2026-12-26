# The page "Explore the waves": the JavaScript the reader runs, the page's
# markup, and the places that build and link it.

html <- explorer_html()

# The ends of every slider, extremes included, and beyond them the highest and
# steepest seas of the real record (the fixture is a small sea).
slider_grid <- function(d, h = NULL) {
  ends <- function(s) unique(c(s$min, s$min + s$step, s$value, s$max))
  s <- d$sliders
  expand.grid(
    h = if (is.null(h)) c(ends(s$height), 0.1, 60) else h,
    hs = c(ends(s$hs), 16, 20), tz = c(ends(s$tz), 2, 14), dur = d$durations_s
  )
}

test_that("the page's JavaScript gives the probabilities of p_hmax_exceedance", {
  js <- explorer_engine(html)
  d <- jsonlite::fromJSON(explorer_script(html, "wx-data"))
  g <- slider_grid(d)
  expect_gt(nrow(g), 500)
  js$assign("G", g)
  run <- function(alpha = "D.model.alpha") {
    js$get(sprintf(
      "G.map(function (r) { return WaveModel.pHigher(r.h, r.hs, r.tz, r.dur, {alpha: %s, beta: D.model.beta}); })",
      alpha
    ))
  }
  want <- mapply(function(h, hs, tz, dur) p_hmax_exceedance(h, hs, tz, dur), g$h, g$hs, g$tz, g$dur)
  got <- run()
  expect_true(any(want < 1e-300) && any(want > 1 - 1e-12)) # the grid reaches both tails
  expect_equal(got, want, tolerance = 1e-12)
  small <- want > 0 & want < 1e-3
  expect_lt(max(abs(got[small] / want[small] - 1)), 1e-9) # and relatively, in the tail
  # it can go red: a parameter that is off by one in the third decimal
  expect_gt(max(abs(run("(D.model.alpha + 0.001)") - want)), 1e-3)
})

test_that("the page's most likely and middle highest wave agree with R", {
  js <- explorer_engine(html)
  d <- jsonlite::fromJSON(explorer_script(html, "wx-data"))
  g <- slider_grid(d, h = 1)
  js$assign("G", g)
  each <- function(f) {
    js$get(sprintf("G.map(function (r) { return WaveModel.%s(r.hs, r.tz, r.dur, D.model); })", f))
  }
  expect_equal(each("mostLikely"), most_likely_hmax(g$hs, g$tz, g$dur), tolerance = 1e-9)
  middle <- each("middle")
  expect_equal(
    mapply(p_hmax_exceedance, middle, g$hs, g$tz, g$dur), rep(0.5, nrow(g)), tolerance = 1e-9
  )
})

test_that("chances are worded without false precision", {
  js <- explorer_engine(html)
  say <- function(p) js$call("WaveModel.chance", p)
  expect_equal(say(0), "less than 0.01%")
  expect_equal(say(0.00012), "0.01%")
  expect_equal(say(0.034), "3.4%")
  expect_equal(say(0.256), "26%")
  expect_equal(say(0.9951), "99.5%")
  expect_equal(say(0.99999), "more than 99.9%")
  # not js$call(): it would round the number on its way in
  one_in <- function(p) js$get(sprintf("WaveModel.oneIn(%.17g)", p))
  # at 10% and above the percentage is clear, and "1 in 3" for 40% would be wrong
  expect_equal(vapply(c(0.45, 0.4, 0.2, 0.1), one_in, ""), rep("", 4))
  expect_equal(one_in(0.099), "about 1 in 10")
  expect_equal(one_in(1 / 12345), "about 1 in 12,000")
  expect_equal(one_in(0.7), "")
  expect_equal(one_in(0), "")
})

test_that("the sentence says what the sliders say", {
  js <- explorer_engine(html)
  txt <- js$get("WaveModel.describe({hs: 5, tz: 7, dur: 3600, h: 8}, D.model)")
  p8 <- p_hmax_exceedance(8, 5, 7, 3600)
  p10 <- p_hmax_exceedance(5 * rogue_wave_rule()$ratio, 5, 7, 3600)
  above <- p_hmax_exceedance(round(most_likely_hmax(5, 7, 3600), 1), 5, 7, 3600)
  expect_match(txt, paste0(
    "That is not a ceiling: the chance of a higher one is ", js$call("WaveModel.chance", above), "."
  ), fixed = TRUE)
  expect_match(txt, "about 514 waves pass in 1 hour", fixed = TRUE)
  expect_match(txt, sprintf("most likely about %.1f m", most_likely_hmax(5, 7, 3600)), fixed = TRUE)
  expect_match(txt, paste0("higher than 8.0 m is ", js$call("WaveModel.chance", p8)), fixed = TRUE)
  expect_match(txt, paste0("higher than 10.0 m (2 times Hs), is ", js$call("WaveModel.chance", p10)), fixed = TRUE)
  expect_equal(rogue_wave_rule()$ratio, 2) # the page says "twice"
  expect_equal(js$call("WaveModel.duration", 1050), "17.5 minutes")
  expect_equal(js$call("WaveModel.duration", 5400), "1 hour 30 minutes")
  expect_equal(js$call("WaveModel.duration", 10800), "3 hours")
})

test_that("the two chances in the sentence agree when the asked height is the most likely one", {
  js <- explorer_engine(html)
  d <- jsonlite::fromJSON(explorer_script(html, "wx-data"))
  every <- function(s, more) unique(c(seq(s$min, s$max, s$step), more))
  # every setting of the sliders, and those of the real record's higher seas
  g <- expand.grid(
    hs = every(d$sliders$hs, c(10, 16, 20)), tz = every(d$sliders$tz, c(2, 14, 16)), dur = d$durations_s
  )
  g$h <- as.numeric(sprintf("%.1f", most_likely_hmax(g$hs, g$tz, g$dur)))
  js$assign("G", g)
  txt <- js$get("G.map(function (r) { return WaveModel.describe(r, D.model); })")
  part <- function(pattern) {
    found <- regmatches(txt, regexec(pattern, txt))
    expect_true(all(lengths(found) == 2L))
    vapply(found, function(x) x[2], "")
  }
  shown <- part("most likely about ([0-9.]+) m")
  expect_equal(part("at least one wave is higher than ([0-9.]+) m"), shown)
  first <- part("chance of a higher one is ([^(]*?%)")
  second <- part("at least one wave is higher than [0-9.]+ m is ([^(]*?%)")
  expect_gt(length(unique(first)), 5) # the chances differ from sea to sea
  expect_equal(sum(first != second), 0L)
})

test_that("a sea the buoys never recorded is called that", {
  js <- explorer_engine(html)
  note <- function(hs, tz) js$get(sprintf("WaveModel.seaNote(%s, %s, D.recorded_periods)", hs, tz))
  expect_match(note(3, 7), "have recorded", fixed = TRUE)
  expect_match(note(3, 2), "never recorded", fixed = TRUE)
  expect_match(note(0.5, 7), "never recorded", fixed = TRUE)
})

test_that("the summary counts missing hours and does not fill them", {
  js <- explorer_engine(html)
  s <- js$get("WaveModel.summary([1.5, null, 3, null], 0, 3)")
  expect_equal(s[c("hours", "read", "highest", "highestAt", "latest", "latestAt")],
               list(hours = 4L, read = 2L, highest = 3L, highestAt = 2L, latest = 3L, latestAt = 2L))
  none <- js$get("WaveModel.summary([null, null], 0, 1)")
  expect_equal(none$read, 0L)
  expect_null(none$highest)
})

test_that("both scripts of the page parse, and end no script tag early", {
  js <- explorer_engine(html)
  expect_no_error(js$validate(explorer_script(html, "wx-app")))
  expect_true(js$validate(explorer_script(html, "wx-app")))
  expect_false(js$validate("function ( {"))
  expect_false(grepl("<script|<!--", explorer_script(html, "wx-app")))
  expect_false(grepl("</", explorer_script(html, "wx-data"), fixed = TRUE))
})

# ---- without the chart library ------------------------------------------------

test_that("without the chart library the rest works, and a message stands where the charts would be", {
  d <- jsonlite::fromJSON(explorer_script(html, "wx-data"))
  with <- run_explorer_app(html, library = TRUE)
  without <- run_explorer_app(html, library = FALSE)
  expect_equal(with$charts_made, 2L)
  expect_equal(without$charts_made, 0L)
  for (id in c("wx-waves", "wx-winds")) {
    expect_match(without$text[[id]], "chart could not be drawn", fixed = TRUE)
    expect_match(without$label[[id]], "chart could not be drawn", fixed = TRUE)
    expect_no_match(with$text[[id]], "could not be drawn", fixed = TRUE)
  }
  # everything else says the same as with the library
  for (id in c("wx-sentence", "wx-sea-note", "wx-mid-model", "wx-about", "wx-summary", "wx-check")) {
    expect_gt(nchar(without$text[[id]]), 3)
    expect_equal(without$text[[id]], with$text[[id]], info = id)
  }
  # and the controls still answer: another buoy, other dates
  expect_match(without$after$about, "^M2")
  expect_false(identical(without$after$window, without$text[["wx-window"]]))
  expect_no_match(without$text[["wx-window"]], "strip under the wind chart", fixed = TRUE)
  expect_match(with$text[["wx-window"]], "strip under the wind chart", fixed = TRUE)
})

test_that("a buoy that reports off the full hour is not called silent, and a silent one is", {
  data <- wave_explorer_data(explorer_fixture_late(), explorer_periods(), get_station_reference())
  page <- explorer_html(data)
  late <- run_explorer_app(page, then = "M4")$after
  expect_match(late$about, "Last reading: 30 June 2024, 12:25 UTC", fixed = TRUE)
  expect_no_match(late$about, "silent", fixed = TRUE)
  # the table gives the true time, and counts the hours of the gap as missing
  expect_match(late$summary, "30 June 2024, 12:25 UTC", fixed = TRUE)
  expect_match(late$summary, "164 of 169", fixed = TRUE)
  silent <- run_explorer_app(page, then = "M2")$after
  expect_match(silent$about, "This buoy is silent. Its last reading was on 20 June 2024, 12:00 UTC", fixed = TRUE)
})

# ---- markup ------------------------------------------------------------------

test_that("every control has a label and every figure a text alternative", {
  # a document of its own: the tests of the ids need whole markup
  doc <- xml2::read_html(paste0("<html><body>", html, "</body></html>"))
  at <- function(path, attr) xml2::xml_attr(xml2::xml_find_all(doc, path), attr)
  ids <- at("//*[@id]", "id")
  expect_equal(anyDuplicated(ids), 0L)
  controls <- at("//input | //select", "id")
  expect_gte(length(controls), 4 + length(station_ids) + 1)
  expect_setequal(controls, intersect(controls, at("//label", "for")))
  figures <- xml2::xml_find_all(doc, "//*[@role='img']")
  expect_gte(length(figures), 5L)
  expect_true(all(nchar(xml2::xml_attr(figures, "aria-label")) > 20))
  expect_equal(
    length(xml2::xml_find_all(doc, "//figure/figcaption")),
    length(xml2::xml_find_all(doc, "//figure"))
  )
  # Quarto would rebuild the table and drop the id of its caption
  expect_equal(unique(at("//table", "data-quarto-disable-processing")), "true")
  # what the script looks up is on the page
  app <- explorer_script(html, "wx-app")
  used <- unique(regmatches(app, gregexpr("(?<=el\\(\")wx-[a-z-]+(?=\"\\))", app, perl = TRUE))[[1]])
  expect_gt(length(used), 10)
  expect_equal(setdiff(used, ids), character())
})

test_that("a missing target shows a warning on the page, not nothing", {
  path <- page_path("explore_waves.qmd")
  skip_if_not(file.exists(path), "source tree not available")
  code <- parse(text = qmd_r_chunks(readLines(path, warn = FALSE)))
  is_def <- vapply(code, function(x) is.call(x) && identical(x[[2]], quote(safe_tar_read)), logical(1))
  env <- new.env()
  eval(code[[which(is_def)]], env)
  withr::local_dir(withr::local_tempdir())
  expect_match(as.character(env$safe_tar_read("wave_explorer", "buoys")), "Data Not Available", fixed = TRUE)
})

test_that("no space stands before a full stop or comma", {
  prose <- gsub("<[^>]+>", "", sub("<style>.*", "", html))
  expect_gt(nchar(prose), 1000)
  expect_false(grepl("[[:alnum:])%]\\s+[.,](\\s|$)", prose))
})

test_that("the page needs no server and no new library", {
  expect_false(grepl("(src|href)=\"(https?:)?//[^\"]*\\.(js|css)", html))
  expect_false(grepl("fetch\\(|XMLHttpRequest|import\\(", html))
  deps <- htmltools::findDependencies(wave_explorer_page(explorer_fixture_data())$scripts)
  expect_equal(vapply(deps, function(x) x$name, ""), "dygraphs")
})

test_that("the page's own files hold no typed colour", {
  for (f in c("explorer.css", "explorer.js", "model.js")) {
    path <- system.file("explorer", f, package = "irishbuoys")
    lines <- readLines(path, warn = FALSE)
    expect_equal(grep("#[0-9a-fA-F]{3,8}\\b|rgba?\\(", lines, value = TRUE), character(), info = f)
  }
})

test_that("the limits of the calculator are on the page, with the medians of both types", {
  d <- explorer_fixture_data()
  expect_match(html, sprintf("%.2f", d$ratios$older), fixed = TRUE)
  expect_match(html, sprintf("%.2f", d$ratios$newer), fixed = TRUE)
  expect_match(html, "steady", fixed = TRUE)
  # directly after the result, before the chart
  after <- sub(".*id=\"wx-sentence\"", "", explorer_html(d))
  before_chart <- sub("id=\"wx-curve\".*", "", after)
  expect_match(before_chart, "Not for safety decisions", fixed = TRUE)
  expect_match(before_chart, "met.ie/warnings", fixed = TRUE)
  expect_match(html, "Data to 30 June 2024, 12:00 UTC", fixed = TRUE)
})

test_that("the page says how often the newer records run higher than the model, from the data", {
  d <- explorer_fixture_data()
  all_newer <- which(d$check$station_id == "All" & d$check$record_type == "newer")
  d$check[all_newer, c("below_pct", "within_pct", "above_pct")] <- c(1, 71.6, 27.4)
  high <- as.character(wave_explorer_page(d)$calculator)
  expect_match(high, "in 27% of the hours (10% expected)", fixed = TRUE)
  # not said when it is not so, or not known
  d$check$above_pct[all_newer] <- 9
  expect_no_match(as.character(wave_explorer_page(d)$calculator), "expected)", fixed = TRUE)
  d$check$above_pct[all_newer] <- NA
  expect_no_match(as.character(wave_explorer_page(d)$calculator), "expected)", fixed = TRUE)
})

test_that("the record length is called an assumption at each mention, with its source and its effect", {
  d <- explorer_fixture_data()
  page <- wave_explorer_page(d)
  text <- gsub("<[^>]+>", "", paste(page$calculator, page$limits, page$check))
  length_text <- paste(ib_record_duration_s() / 60, "minutes")
  said <- gregexpr(length_text, text, fixed = TRUE)[[1]]
  expect_gte(length(said), 4L)
  near <- substring(text, pmax(said - 60, 1), said + 170)
  expect_true(all(grepl("assume", near)))
  expect_match(as.character(page$limits), "erddap.marine.ie/erddap/info/IWBNetwork", fixed = TRUE)
  # the table of longer records: one row per length, shares from the data
  d$check_lengths$below_pct <- c(18.9, 1, 40.6, 5.2, 66.3, 21.6)
  d$check_lengths$above_pct <- c(5.1, 23.2, 2.8, 14.6, 1.3, 7.8)
  d$check_lengths$within_pct <- 100 - d$check_lengths$below_pct - d$check_lengths$above_pct
  rows <- gsub("<[^>]+>", " ", as.character(wave_explorer_page(d)$check))
  expect_match(rows, "30 minutes\\s+41% / 57% / 3%\\s+5% / 80% / 15%")
  expect_match(rows, "60 minutes\\s+66% / 32% / 1%\\s+22% / 71% / 8%")
})

# ---- the source page and its route to the site --------------------------------

test_that("the page's prose holds no typed figure", {
  path <- page_path("explore_waves.qmd")
  skip_if_not(file.exists(path), "source tree not available")
  lines <- readLines(path, warn = FALSE)
  expect_identical(unexplained_figures(lines, character())$figures, character())
  expect_length(unexplained_figures(c(lines, "The highest wave was 29.9 m."), character())$figures, 1L)
})

test_that("the page is rendered, copied and linked like the other pages", {
  wf <- read_workflow("data-update.yml")
  runs <- vapply(workflow_steps(wf, "update-data"), function(s) paste(s$run, collapse = "\n"), "")
  loops <- grep("for (qmd|name) in ", unlist(strsplit(runs, "\n")), value = TRUE)
  expect_length(loops, 2L)
  expect_true(all(grepl("\\bexplore_waves\\b", loops)))
  expect_true(any(grepl("add_link \"explore_waves.html\" \"articles/explore_waves.html\"", runs, fixed = TRUE)))
  nav <- yaml::read_yaml(testthat::test_path("..", "..", "_pkgdown.yml"))$articles
  shown <- unlist(lapply(nav, function(a) if (!is.null(a$navbar)) a$contents))
  expect_true("explore_waves" %in% shown)
})
