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
