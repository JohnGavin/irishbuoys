# Tests for R/quiz_part_b.R: statements quoted from project files, with a check
# that each quoted line still exists at its file and line.

make_part_b_project <- function() {
  root <- withr::local_tempdir(.local_envir = parent.frame())
  dir.create(file.path(root, "R"))
  writeLines(
    c(
      "# A header line that is long enough to quote but matches nothing",
      "The package provides tools to download and analyze buoy data for planners.",
      "Short",
      "Data come from a public server with a lag of about ten hours (delayed mode)."
    ),
    file.path(root, "README.qmd")
  )
  writeLines(
    c("x <- 1", "# Check wave_height is within physical bounds (0-30m)"),
    file.path(root, "R", "validation.R")
  )
  root
}

small_spec <- function() {
  list(
    list(id = "P1", phase = "before a build", title = "The decision",
         question = "What decision?", hint = "Pick one.",
         probes = list(list(glob = "README.qmd", pattern = "provides tools", max = 3L))),
    list(id = "P3", phase = "before a build", title = "The inputs",
         question = "Where from?", hint = "Pick one.",
         probes = list(
           list(glob = "README.qmd", pattern = "delayed mode", max = 3L),
           list(glob = "R/validation.R", pattern = "physical bounds", max = 3L)
         ))
  )
}

test_that("candidates carry the file, the line and the exact trimmed text", {
  root <- make_part_b_project()
  cand <- quiz_extract_candidates(root, small_spec())
  expect_equal(cand$screen, c("P1", "P3", "P3"))
  expect_equal(cand$file, c("README.qmd", "README.qmd", "R/validation.R"))
  expect_equal(cand$line, c(2L, 4L, 2L))
  expect_equal(cand$quote[1], "The package provides tools to download and analyze buoy data for planners.")
  expect_true(all(quiz_check_quotes(cand, root)$ok))
})

test_that("too-short and too-long lines are not offered", {
  root <- make_part_b_project()
  spec <- small_spec()
  spec[[1L]]$probes[[1L]]$pattern <- "Short|provides tools"
  cand <- quiz_extract_candidates(root, spec, min_len = 25L, max_len = 40L)
  expect_equal(nrow(cand), 0L)  # 'Short' < 25 chars, the other line > 40
})

test_that("a quote that no longer exists at its line fails the check (falsified)", {
  root <- make_part_b_project()
  cand <- quiz_extract_candidates(root, small_spec())

  # Red 1: the line was edited.
  readme <- file.path(root, "README.qmd")
  lines <- readLines(readme)
  lines[2L] <- "The package provides tools to do something else entirely, now."
  writeLines(lines, readme)
  expect_error(quiz_check_quotes(cand, root), class = "quiz_quote_drift")
  chk <- quiz_check_quotes(cand, root, strict = FALSE)
  expect_equal(chk$ok, c(FALSE, TRUE, TRUE))

  # Red 2: a line was inserted above, so the line number moved.
  writeLines(c("# new first line", readLines(file.path(root, "R", "validation.R"))),
             file.path(root, "R", "validation.R"))
  expect_error(quiz_check_quotes(cand, root), class = "quiz_quote_drift")

  # Red 3: the file is gone.
  unlink(file.path(root, "R", "validation.R"))
  chk2 <- quiz_check_quotes(cand, root, strict = FALSE)
  expect_false(chk2$ok[3L])

  # Green again on a fresh extraction, so the check can tell the cases apart.
  fresh <- quiz_extract_candidates(root, small_spec())
  expect_true(all(quiz_check_quotes(fresh, root)$ok))
})

test_that("the screens payload has one entry per spec, with checked candidates and links", {
  root <- make_part_b_project()
  screens <- quiz_build_part_b(root, small_spec())
  expect_length(screens, 2L)
  expect_equal(screens[[1L]]$id, "P1")
  expect_length(screens[[1L]]$candidates, 1L)
  expect_match(screens[[2L]]$candidates[[1L]]$href, "^https://github.com/JohnGavin/irishbuoys/blob/main/README.qmd#L4$")
  # a screen with no matching file still exists: the reader writes their own
  empty <- small_spec()
  empty[[1L]]$probes[[1L]]$pattern <- "no such text anywhere"
  s <- quiz_build_part_b(root, empty)
  expect_length(s[[1L]]$candidates, 0L)
})

test_that("part_b_files lists exactly the files the probes read", {
  root <- make_part_b_project()
  expect_equal(quiz_part_b_files(root, small_spec()), c("R/validation.R", "README.qmd"))
})

test_that("the eight screens are P1-P4 and Q1-Q4, and each finds a statement in this repository", {
  spec <- quiz_part_b_spec()
  expect_equal(vapply(spec, function(s) s$id, character(1L)), c("P1", "P2", "P3", "P4", "Q1", "Q2", "Q3", "Q4"))
  readme <- quiz_project_file("README.qmd")
  skip_if(is.na(readme), "project sources not available")
  root <- dirname(readme)
  cand <- quiz_extract_candidates(root)
  expect_setequal(unique(cand$screen), vapply(spec, function(s) s$id, character(1L)))
  expect_true(all(quiz_check_quotes(cand, root)$ok))
})
