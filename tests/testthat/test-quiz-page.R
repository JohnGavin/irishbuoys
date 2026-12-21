# Tests for R/quiz_page.R and inst/quiz/quiz.js: the payload, the HTML
# fragment, and the page script's pure helpers (run under V8, no browser).

fixture_payload <- function(part_b = NULL) {
  a <- quiz_assemble(quiz_fixture_sources(), strict = TRUE)
  if (is.null(part_b)) {
    part_b <- list(list(
      id = "P1", phase = "before a build", title = "The decision",
      question = "What decision, by whom, changes because of this output?",
      hint = "Pick one.",
      candidates = list(list(
        file = "README.qmd", line = 12L,
        quote = "Tricky </script> and <!-- comment --> and ``` fence",
        href = "https://github.com/JohnGavin/irishbuoys/blob/main/README.qmd#L12"
      ))
    ))
  }
  quiz_make_payload(a, part_b, "2026-12-10")
}

test_that("the payload holds questions and definitions, nothing about any reader", {
  p <- fixture_payload()
  expect_equal(p$meta$status, "ok")
  expect_equal(p$meta$data_end, "2026-12-10")
  expect_length(p$questions, 12L)
  expect_true(all(vapply(p$questions, function(q) nzchar(q$prompt_text), logical(1L))))
  expect_true(any(grepl("qz-term", vapply(p$questions, function(q) q$prompt, character(1L)))))
  expect_true(all(c("key", "term", "definition", "link") %in% names(p$glossary[[1L]])))
  expect_setequal(names(p), c("meta", "questions", "part_b", "glossary"))
})

test_that("an inconsistent payload is refused (falsified)", {
  a <- quiz_assemble(quiz_fixture_sources(), strict = TRUE)
  a$questions[[1L]]$options[2L] <- a$questions[[1L]]$options[1L]
  expect_error(quiz_make_payload(a, list(), "2026-12-10"), "inconsistent")
  b <- quiz_assemble(quiz_fixture_sources(), strict = TRUE)
  b$questions[[1L]]$correct_index <- 7L
  expect_error(quiz_make_payload(b, list(), "2026-12-10"), "inconsistent")
})

test_that("the JSON can sit inside a script element and reads back unchanged", {
  p <- fixture_payload()
  json <- quiz_payload_json(p)
  expect_false(grepl("<", json, fixed = TRUE))
  back <- jsonlite::fromJSON(json, simplifyVector = FALSE)
  expect_equal(back$part_b[[1L]]$candidates[[1L]]$quote, "Tricky </script> and <!-- comment --> and ``` fence")
  expect_equal(back$meta$data_end, "2026-12-10")
  expect_length(back$questions, 12L)
  expect_equal(back$questions[[1L]]$options[[back$questions[[1L]]$correct_index]],
               p$questions[[1L]]$options[[p$questions[[1L]]$correct_index]])
})

test_that("a missing data end is null, not a made-up date", {
  a <- quiz_assemble(quiz_fixture_sources(), strict = TRUE)
  p <- quiz_make_payload(a, list(), NULL)
  expect_null(jsonlite::fromJSON(quiz_payload_json(p), simplifyVector = FALSE)$meta$data_end)
})

test_that("the page fragment is safe to print as a raw Pandoc block", {
  css <- quiz_asset_file("quiz.css")
  js <- quiz_asset_file("quiz.js")
  skip_if(is.na(css) || is.na(js) || !nzchar(css) || !nzchar(js), "quiz assets not available")
  html <- quiz_render_page(fixture_payload(), c(css, js))
  expect_match(html, '<div id="qz-root" class="qz"', fixed = TRUE)
  expect_equal(lengths(regmatches(html, gregexpr("<script", html, fixed = TRUE))), 2L)
  expect_equal(lengths(regmatches(html, gregexpr("</script>", html, fixed = TRUE))), 2L)
  lines <- strsplit(html, "\n", fixed = TRUE)[[1L]]
  # a line starting with a fence would end the raw block early
  expect_false(any(grepl("^`{3}", lines)))
  js_text <- paste(readLines(js, warn = FALSE), collapse = "\n")
  expect_false(grepl("`", js_text, fixed = TRUE))
  expect_false(grepl("</script", js_text, fixed = TRUE))
  # the embedded payload parses
  m <- regmatches(html, regexec('<script type="application/json" id="qz-data">(.*?)</script>', html, perl = TRUE))[[1L]]
  expect_equal(jsonlite::fromJSON(m[2L], simplifyVector = FALSE)$meta$version, 1L)
})

test_that("a page needs exactly one stylesheet and one script", {
  expect_error(quiz_render_page(fixture_payload(), "only.css"), "Expected one")
})

# ---- The page script's pure helpers, under V8 --------------------------------

js_ctx <- function() {
  skip_if_not_installed("V8")
  js <- quiz_asset_file("quiz.js")
  skip_if(is.na(js) || !nzchar(js), "quiz.js not available")
  ctx <- V8::v8()
  ctx$source(js)
  ctx
}

test_that("Brier score: confidence is the forecast, right or wrong is the outcome", {
  ctx <- js_ctx()
  expect_equal(ctx$get("IBQuiz.brier(100, true)"), 0)
  expect_equal(ctx$get("IBQuiz.brier(100, false)"), 1)
  expect_equal(ctx$get("IBQuiz.brier(50, true)"), 0.25)
  expect_equal(ctx$get("IBQuiz.brier(50, false)"), 0.25)
  expect_equal(ctx$get("IBQuiz.brier(80, true)"), 0.04)
  expect_equal(ctx$get("IBQuiz.brier(80, false)"), 0.64)
  # the same formula in R, so the two cannot drift apart unnoticed
  r_brier <- function(p, ok) (p / 100 - as.numeric(ok))^2
  expect_equal(ctx$get("IBQuiz.brier(70, false)"), r_brier(70, FALSE))
})

test_that("answers, summaries, candidate issues and the results file", {
  ctx <- js_ctx()
  p <- fixture_payload()
  ctx$eval(paste0("var data = ", quiz_payload_json(p), ";"))
  # q1 right at 90, q2 wrong at 80, q3 right at 60 (low confidence), rest unanswered
  ctx$eval("
    var st = { a: [], b: [], ticked: {}, startedAt: 't0' };
    data.questions.forEach(function (q, i) { st.a.push({ chosen: null, confidence: 75, touched: false, submitted: false, ms: 0 }); });
    function ans(i, right, conf) {
      var q = data.questions[i];
      var wrong = (q.correct_index % 4);
      st.a[i] = { chosen: right ? q.correct_index - 1 : wrong, confidence: conf, touched: true, submitted: true, ms: 1500 };
    }
    ans(0, true, 90); ans(1, false, 80); ans(2, true, 60);
    data.part_b.forEach(function () { st.b.push({ pick: null, text: '', loaded: false, loadedWords: '', done: false, ms: 0 }); });
    st.b[0] = { pick: 0, text: 'An edited statement', loaded: true, loadedWords: 'tricky', done: true, ms: 900 };
    st.ticked['A:' + data.questions[1].id] = true;
  ")
  rows <- ctx$get("IBQuiz.answerRows(data, st)")
  expect_equal(nrow(rows), 3L)
  expect_equal(rows$correct, c(TRUE, FALSE, TRUE))
  expect_equal(rows$brier, c(0.01, 0.64, 0.16))

  sm <- ctx$get("IBQuiz.summarise(IBQuiz.answerRows(data, st), data.meta.tags)")
  expect_equal(sm$overall$n, 3L)
  expect_equal(sm$overall$correct, 2L)
  expect_equal(sm$overall$meanBrier, mean(c(0.01, 0.64, 0.16)))

  issues <- ctx$get("IBQuiz.candidateIssues(data, st)")
  expect_equal(sort(issues$kind), sort(c("wrong", "low-confidence", "wording")))
  expect_false(paste0("A:", p$questions[[1L]]$id) %in% issues$key)

  res <- ctx$get("IBQuiz.buildResults(data, st, '2026-12-21T00:00:00Z')")
  expect_equal(res$schema, "irishbuoys-problem-quiz")
  expect_equal(res$data_end, "2026-12-10")
  expect_equal(res$started_at, "t0")
  expect_equal(res$part_a_summary$answered, 3L)
  expect_equal(nrow(res$part_a), 3L)
  expect_equal(res$part_a$correct_text[1L], p$questions[[1L]]$options[[p$questions[[1L]]$correct_index]])
  expect_equal(res$part_b$edited, TRUE)
  expect_equal(res$part_b$loaded_words, "tricky")
  ticked <- res$candidate_issues$key[res$candidate_issues$ticked]
  expect_equal(ticked, paste0("A:", p$questions[[2L]]$id))
})

test_that("a question answered right with high confidence is not a candidate issue (falsified)", {
  ctx <- js_ctx()
  p <- fixture_payload()
  ctx$eval(paste0("var data = ", quiz_payload_json(p), ";"))
  ctx$eval("
    var st = { a: [], b: [], ticked: {} };
    data.questions.forEach(function (q) { st.a.push({ chosen: q.correct_index - 1, confidence: 95, touched: true, submitted: true, ms: 1 }); });
  ")
  expect_length(ctx$get("IBQuiz.candidateIssues(data, st)"), 0L)
  # lower the confidence on one answer below the threshold: it must appear
  ctx$eval("st.a[4].confidence = 55;")
  expect_equal(nrow(ctx$get("IBQuiz.candidateIssues(data, st)")), 1L)
})
