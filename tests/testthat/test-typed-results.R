# Prose about lags, M6 fits and trends takes its numbers from the pipeline: no
# figure may be typed in those sections of the pages.

# Lines of a section (from one heading to the next named one) that hold a digit
# once code chunks, inline code, links and station names are removed.
typed_figures <- function(lines, from, to) {
  start <- match(from, lines)
  end <- match(to, lines)
  if (is.na(start) || is.na(end) || end <= start) {
    cli::cli_abort("Section {.val {from}} to {.val {to}} not found.")
  }
  section <- lines[start:(end - 1)]
  fence <- grepl("^```", section)
  prose <- section[!fence & cumsum(fence) %% 2 == 0]
  bare <- gsub("`[^`]*`|\\]\\([^)]*\\)|\\{#[^}]*\\}|\\bM[2-6]\\b", "", prose)
  prose[grepl("[0-9]", bare)]
}

sections <- list(
  c("wave_analysis.qmd", "#### Cross-Correlations", "#### Joint Extremes"),
  c("api-usage.qmd", "### Annual trends", "## Correlations {#correlations}"),
  c("api-usage.qmd", "## Trends {#trends}", "## Extremes {#extremes}")
)

test_that("sections about lags and trends hold no typed figure", {
  root <- testthat::test_path("..", "..")
  skip_if_not(dir.exists(file.path(root, "vignettes")), "source tree not available")
  for (s in sections) {
    lines <- readLines(file.path(root, "vignettes", s[1]), warn = FALSE)
    expect_identical(typed_figures(lines, s[2], s[3]), character())
    # positive control: the same section with a typed result is caught
    at <- match(s[2], lines)
    typed <- append(lines, "M6 leads M3 by 8 hours.", after = at)
    expect_identical(typed_figures(typed, s[2], s[3]), "M6 leads M3 by 8 hours.")
  }
})

# ---- whole pages -------------------------------------------------------------

test_that("the allow-list gives a reason for every entry", {
  allowed <- read_typed_allowlist()
  expect_named(allowed, c("page", "fragment", "reason"))
  expect_true(all(nchar(trimws(allowed$reason)) >= 10))
  expect_true(all(grepl("[0-9\u03c3]", allowed$fragment)))
  expect_false(any(duplicated(allowed[c("page", "fragment")])))
})

test_that("no page holds a typed figure outside the allow-list", {
  skip_if_not(dir.exists(test_path("..", "..", "vignettes")), "source tree not available")
  allowed <- read_typed_allowlist()
  for (page in unique(allowed$page)) {
    mine <- allowed$fragment[allowed$page == page]
    found <- unexplained_figures(readLines(page_path(page), warn = FALSE), mine)
    expect_identical(found$figures, character(), label = paste("typed figures in", page))
    # an entry that nothing needs any more must go
    expect_identical(mine[!found$used], character(), label = paste("unused entries for", page))
  }
})

test_that("the page scan catches the figures it was written for (positive controls)", {
  skip_if_not(dir.exists(test_path("..", "..", "vignettes")), "source tree not available")
  allowed <- read_typed_allowlist()
  caught <- function(page, line, after) {
    lines <- readLines(page_path(page), warn = FALSE)
    at <- grep(after, lines, fixed = TRUE)[1]
    expect_false(is.na(at), label = paste("anchor found in", page))
    lines <- append(lines, line, after = at)
    length(unexplained_figures(lines, allowed$fragment[allowed$page == page])$figures)
  }
  expect_equal(caught("wave_analysis.qmd",
    "Wave ratios > 2.0 occur in ~1-2% of observations; gust ratios > 1.5 occur in ~3-5%.",
    "**Table: Rogue Event Thresholds**"), 1L)
  expect_equal(caught("dashboard_shinylive.qmd",
    '      "Max: ", x, "m (historical max ~23m individual wave)\\n",', "Data Validation ---"), 1L)
  expect_equal(caught("dashboard_static.qmd",
    '  "The table holds 3,830 rogue waves. ",', "Max Wave Statistics by Station"), 1L)
  expect_equal(caught("api-usage.qmd", "The file lists 1,659 events.",
                      "## Rogue Waves"), 1L)
})

test_that("rules typed on a page equal the rules in the code", {
  skip_if_not(dir.exists(test_path("..", "..", "vignettes")), "source tree not available")
  rule <- rogue_wave_rule()
  text <- function(page) paste(readLines(page_path(page), warn = FALSE), collapse = "\n")
  expect_equal(c(rule$ratio, rule$min_hs, rule$extreme_ratio), c(2, 2, 2.2))
  # the browser page cannot load the package
  live <- text("dashboard_shinylive.qmd")
  expect_match(live, sprintf("Max Wave above %g times Signif Wave, Signif Wave at least %g m",
                             rule$ratio, rule$min_hs), fixed = TRUE)
  expect_match(live, sprintf("data$wave_height >= %g", rule$min_hs), fixed = TRUE)
  expect_match(text("dashboard_static.qmd"),
               sprintf("Signif Wave of at least %g m", rule$min_hs), fixed = TRUE)
  wave <- text("wave_analysis.qmd")
  expect_match(wave, sprintf("Max Wave / Signif Wave = %.1f and %.1f definitions",
                             rule$ratio, rule$extreme_ratio), fixed = TRUE)
  expect_match(wave, sprintf("(Signif Wave of at least %g m)", rule$min_hs), fixed = TRUE)
  # gale 34, storm 48, hurricane force 64 kn
  expect_equal(knots_to_beaufort(c(34, 48, 64)), c(8, 10, 12))
})
