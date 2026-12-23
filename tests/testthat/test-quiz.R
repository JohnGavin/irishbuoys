# Tests for R/quiz.R (Part A of the problem-audit quiz).
# The answers of the real page are proven by the CI build; these tests exercise
# the reducers and the builder on fixtures shaped like the real targets.

# ---- Reducers ---------------------------------------------------------------

test_that("reducers keep only the columns the questions use", {
  u <- quiz_fixture_upstream()
  m <- quiz_reduce_missing(u$wave_vignette_missing_summary)
  expect_named(m, c("station", "total_days", "pct_wave", "pct_hmax", "days_wind_missing"))
  expect_equal(m$days_wind_missing, c(10, 110, 100, 15, 80))

  t <- quiz_reduce_threshold(u$wave_vignette_threshold_sens)
  expect_equal(t$pct, c(90, 95, 99))

  r <- quiz_reduce_return_levels(u$return_levels_per_station)
  expect_equal(nrow(r), 5L)
  expect_equal(r$return_level[r$station == "M2"], 10)

  g <- quiz_reduce_rogue(u$rogue_wave_events)
  expect_equal(g$n[g$station == "M3"], 31)

  expect_equal(quiz_reduce_data_end(u$missing_data_grid), "2026-12-10")
})

test_that("a reducer given NULL or a changed schema warns and returns NULL", {
  expect_warning(expect_null(quiz_reduce_missing(NULL)), "is NULL")
  bad <- quiz_fixture_upstream()$wave_vignette_missing_summary
  bad$pct_wave <- NULL
  expect_warning(expect_null(quiz_reduce_missing(bad)), "lacks column")
  expect_warning(
    expect_null(quiz_reduce_return_levels(
      transform(quiz_fixture_upstream()$return_levels_per_station, return_period = 99)
    )),
    "No avg_wave return level"
  )
})

# ---- Options ----------------------------------------------------------------

test_that("ranked options: correct item is the extreme, distractors are the nearest", {
  r <- quiz_options_ranked(c("a", "b", "c", "d", "e"), c(5, 9, 8, 1, 7), "max")
  expect_equal(r$correct, "b")
  expect_equal(r$options, c("b", "c", "e", "a"))
  expect_equal(r$gap, (9 - 8) / 9)

  low <- quiz_options_ranked(c("a", "b", "c", "d", "e"), c(5, 9, 8, 1, 7), "min")
  expect_equal(low$correct, "d")
  expect_equal(low$options[1], "d")
})

test_that("a tie for first place is indeterminate, not a wrong answer", {
  expect_error(
    quiz_options_ranked(c("a", "b", "c", "d"), c(9, 9, 1, 2), "max"),
    class = "quiz_indeterminate"
  )
  expect_error(
    quiz_options_ranked(c("a", "b", "c"), c(1, 2, 3), "max"),
    class = "quiz_indeterminate"
  )
  expect_error(quiz_options_ranked(NULL, NULL, "max"), class = "quiz_indeterminate")
})

test_that("numeric options are distinct, bounded and carry a gap", {
  n <- quiz_options_numeric(450, spread = 0.25)
  expect_length(n$options, 4L)
  expect_false(anyDuplicated(n$options) > 0L)
  expect_equal(n$options[1], 450)
  expect_equal(n$gap, min(abs(n$options[-1] - 450)) / 450)

  p <- quiz_options_numeric(95, digits = 0L, pool = c(90, 95, 99), decoys = c(80, 98), lo = 50, hi = 100)
  expect_true(all(p$options <= 100 & p$options >= 50))
  expect_equal(sort(p$options), c(90, 95, 98, 99))

  # a value whose neighbours collapse after rounding still gets distinct options
  small <- quiz_options_numeric(3, spread = 0.05, lo = 1)
  expect_false(anyDuplicated(small$options) > 0L)
})

# ---- Difficulty -------------------------------------------------------------

test_that("twelve questions give 4 easy, 4 medium and 4 hard, easiest = biggest gap", {
  gap <- c(0.9, 0.01, 0.5, 0.3, 0.02, 0.7, 0.2, 0.03, 0.6, 0.04, 0.4, 0.8)
  d <- quiz_assign_difficulty(gap)
  expect_equal(as.vector(table(factor(d, levels = c("easy", "medium", "hard")))), c(4L, 4L, 4L))
  expect_true(all(d[gap >= 0.6] == "easy"))
  expect_true(all(d[gap <= 0.04] == "hard"))
  expect_equal(quiz_assign_difficulty(numeric()), character())
})

test_that("an empty difficulty tier fails the check (falsified)", {
  # Two questions cannot fill three tiers: the check must go red.
  d <- quiz_assign_difficulty(c(0.5, 0.1))
  expect_error(quiz_check_tiers(d), class = "quiz_empty_tier")
  # And it goes green when every tier is present, so it can tell the cases apart.
  expect_no_error(quiz_check_tiers(c("easy", "medium", "hard")))
})

# ---- Assembly ---------------------------------------------------------------

test_that("the fixture builds all twelve questions with 4/4/4 tiers (strict)", {
  a <- quiz_assemble(quiz_fixture_sources(), strict = TRUE)
  expect_equal(a$status, "ok")
  expect_length(a$questions, 12L)
  expect_equal(nrow(a$skipped), 0L)
  diff <- vapply(a$questions, function(q) q$difficulty, character(1L))
  expect_equal(as.vector(table(factor(diff, levels = c("easy", "medium", "hard")))), c(4L, 4L, 4L))
  expect_equal(diff, sort(factor(diff, levels = c("easy", "medium", "hard"))) |> as.character())
  tags <- vapply(a$questions, function(q) q$tag, character(1L))
  expect_setequal(unique(tags), quiz_settings()$tags)
  expect_equal(as.vector(table(tags)), rep(3L, 4L))
})

test_that("correct answers are recomputed independently of the builder", {
  a <- quiz_assemble(quiz_fixture_sources(), strict = TRUE)
  ans <- function(id) {
    q <- Filter(function(q) q$id == id, a$questions)[[1L]]
    q$options[q$correct_index]
  }
  u <- quiz_fixture_upstream()
  ms <- u$wave_vignette_missing_summary
  expect_equal(ans("cov_wave_lowest"), ms$station_id[which.min(ms$pct_wave)])
  expect_equal(ans("cov_hmax_lowest"), ms$station_id[which.min(ms$pct_hmax)])
  expect_equal(ans("cov_record_longest"), ms$station_id[which.max(ms$total_days)])
  expect_equal(ans("qual_wind_gap_days"), ms$station_id[which.max(ms$total_days - ms$days_wind_obs)])
  gp <- u$wave_vignette_gpd_params
  rw <- gp[gp$variable == "Rogue Wave", ]
  expect_equal(ans("qual_rogue_tail_fewest"), rw$station[which.min(rw$n_exceedances)])
  wg <- gp[gp$variable == "Wind Gust", ]
  expect_equal(ans("method_gust_shape"), wg$station[which.min(wg$shape)])
  expect_equal(ans("qual_m3_exceed"), "450")
  expect_equal(ans("method_threshold"), "95%")
  expect_equal(ans("method_gev_years"), "8")
  expect_equal(ans("out_rl_wave"), "M2")
  expect_equal(ans("out_rogue_station"), "M2")
  expect_equal(ans("out_rogue_total"), "126")
})

test_that("option order is stable and the correct index points at the right text", {
  a1 <- quiz_assemble(quiz_fixture_sources(), strict = TRUE)
  a2 <- quiz_assemble(quiz_fixture_sources(), strict = TRUE)
  expect_identical(a1$questions, a2$questions)
  for (q in a1$questions) {
    expect_length(q$options, 4L)
    expect_false(anyDuplicated(q$options) > 0L)
    expect_true(q$correct_index %in% 1:4)
  }
})

test_that("a tie degrades the quiz and says why; strict mode refuses", {
  src <- quiz_fixture_sources()
  src$missing$pct_wave[src$missing$station == "M5"] <- 90.0  # ties M4 for the lowest
  expect_warning(a <- quiz_assemble(src), "degraded")
  expect_equal(a$status, "degraded")
  expect_equal(a$skipped$id, "cov_wave_lowest")
  expect_match(a$skipped$reason, "tie for first place")
  expect_length(a$questions, 11L)
  expect_error(quiz_assemble(src, strict = TRUE), "could not be built")
})

test_that("a missing source skips only its own questions", {
  src <- quiz_fixture_sources()
  src["threshold"] <- list(NULL)
  expect_warning(a <- quiz_assemble(src), "degraded")
  expect_setequal(a$skipped$id, c("qual_m3_exceed", "method_threshold"))
  expect_length(a$questions, 10L)
})

# ---- Text and pop-up tokens ---------------------------------------------------

test_that("quiz_text_html escapes text and builds pop-up buttons", {
  keys <- c("Hs", "RL")
  h <- quiz_text_html("Is {{Hs}} < {{RL|return level}} & `x`?", keys)
  expect_match(h, "&lt;", fixed = TRUE)
  expect_match(h, "&amp;", fixed = TRUE)
  expect_match(h, '<button type="button" class="qz-term" data-term="Hs" aria-expanded="false">Hs</button>', fixed = TRUE)
  expect_match(h, ">return level</button>", fixed = TRUE)
  expect_match(h, "<code>x</code>", fixed = TRUE)
  expect_false(grepl("{{", h, fixed = TRUE))
  expect_equal(quiz_text_plain("Is {{Hs}} or {{RL|return level}} `x`?"), "Is Hs or return level x?")
})

test_that("an unknown glossary term fails the build instead of showing a dead term", {
  expect_error(quiz_text_html("What is {{Nope}}?", c("Hs")), "Unknown glossary term")
})

test_that("every pop-up term used by the questions is in the glossary", {
  keys <- wave_glossary()$acronym
  for (d in quiz_question_defs()) {
    expect_no_error(quiz_text_html(d$prompt, keys))
  }
  expect_true("Brier" %in% keys)  # used by the page script for table headers
})

# ---- The quiz constants still match the pipeline they describe ------------------

test_that("the pipeline choices the questions rely on are still in the plan sources", {
  plan <- quiz_project_file("R/tar_plans/plan_wave_analysis.R")
  skip_if(is.na(plan), "pipeline sources not available")
  txt <- paste(readLines(plan, warn = FALSE), collapse = "\n")
  start <- regexpr("tar_target\\(\\s*return_levels_per_station,", txt)
  expect_gt(start, 0L)
  rest <- substring(txt, start)
  rl_block <- substr(rest, 1L, regexpr("order_stats_ci_per_station", rest))
  has <- function(x, what) grepl(what, x, fixed = TRUE)
  expect_true(has(rl_block, sprintf('[["%s"]]', quiz_used_threshold())))
  expect_true(has(rl_block, sprintf("return_periods = c(1, 5, %d)", quiz_return_period())))
  expect_true(has(rl_block, "avg_wave"))

  wv <- quiz_project_file("R/tar_plans/plan_wave_vignette.R")
  skip_if(is.na(wv), "pipeline sources not available")
  wtxt <- paste(readLines(wv, warn = FALSE), collapse = "\n")
  for (lab in c('"Rogue Wave"', '"Wind Gust"', '"Signif Wave"')) {
    expect_true(has(wtxt, lab), info = lab)
  }
  # the "medium" threshold row is the 95% one
  expect_true(has(wtxt, 'c(low = "90%", medium = "95%", high = "99%")'))
})

test_that("each details link points at a page (level-1 heading) of the dashboard", {
  qmd <- quiz_project_file("vignettes/wave_analysis.qmd")
  skip_if(is.na(qmd), "vignette sources not available")
  lines <- readLines(qmd, warn = FALSE)
  in_chunk <- cumsum(grepl("^```", lines)) %% 2L == 1L
  h1 <- sub("^#\\s+", "", lines[!in_chunk & grepl("^#\\s+[A-Za-z]", lines)])
  ids <- gsub("\\s+", "-", tolower(gsub("[^A-Za-z0-9 _.-]", "", h1)))
  for (d in quiz_question_defs()) {
    expect_true(d$details %in% ids, info = paste(d$id, "->", d$details))
  }
})

test_that("quiz_settings keeps one home for the numbers the page shows", {
  s <- quiz_settings()
  expect_equal(s$n_options, 4L)
  expect_lt(s$conf_min, s$conf_max)
  expect_true(s$low_confidence_below > s$conf_min && s$low_confidence_below < s$conf_max)
  expect_equal(length(quiz_question_defs()), 12L)
})
