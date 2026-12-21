#' Problem-audit quiz: payload and page assembly
#'
#' @description
#' Turns the assembled questions, the Part B screens and the glossary into one
#' JSON payload, and wraps it with the page's CSS and JavaScript into a single
#' HTML fragment that `vignettes/problem_quiz.qmd` prints as raw HTML.
#' The payload holds questions and definitions only, never anyone's answers.
#'
#' @name quiz_page
#' @keywords internal
#' @noRd
NULL

#' Plain-text form of quiz text: pop-up tokens become their label
#' @noRd
quiz_text_plain <- function(text) {
  vapply(as.character(text), function(one) {
    one <- gsub("\\{\\{([^}|]+)\\|([^}]+)\\}\\}", "\\2", one)
    one <- gsub("\\{\\{([^}]+)\\}\\}", "\\1", one)
    gsub("`", "", one, fixed = TRUE)
  }, character(1L), USE.NAMES = FALSE)
}

#' Glossary rows the page's pop-ups use
#' @noRd
quiz_glossary_payload <- function(glossary = wave_glossary()) {
  lapply(seq_len(nrow(glossary)), function(i) {
    list(
      key = glossary$acronym[i],
      term = glossary$term[i],
      definition = glossary$definition[i],
      link = glossary$link[i]
    )
  })
}

#' Check the invariants the page relies on; a violation is a bug, so it aborts
#' @noRd
quiz_validate_payload <- function(payload) {
  s <- quiz_settings()
  qs <- payload$questions
  ids <- vapply(qs, function(q) q$id, character(1L))
  problems <- character()
  if (anyDuplicated(ids) > 0L) {
    problems <- c(problems, "question ids are not unique")
  }
  for (q in qs) {
    if (length(q$options) != s$n_options || anyDuplicated(q$options) > 0L) {
      problems <- c(problems, sprintf("%s: options are not %d distinct values", q$id, s$n_options))
    }
    if (length(q$correct_index) != 1L || is.na(q$correct_index) ||
        !q$correct_index %in% seq_len(s$n_options)) {
      problems <- c(problems, sprintf("%s: correct_index is out of range", q$id))
    }
    if (!q$tag %in% s$tags) {
      problems <- c(problems, sprintf("%s: unknown tag %s", q$id, q$tag))
    }
    if (!q$difficulty %in% s$tiers) {
      problems <- c(problems, sprintf("%s: unknown difficulty %s", q$id, q$difficulty))
    }
    if (!grepl("^wave_analysis\\.html#[a-z0-9-]+$", q$details_href)) {
      problems <- c(problems, sprintf("%s: details link is not a wave_analysis anchor", q$id))
    }
  }
  links <- vapply(payload$glossary, function(g) g$link, character(1L))
  if (!all(grepl("^https://", links))) {
    problems <- c(problems, "a glossary link is not https")
  }
  if (length(problems) > 0L) {
    cli::cli_abort(c(
      "x" = "The quiz payload is inconsistent.",
      stats::setNames(problems, rep("i", length(problems)))
    ))
  }
  invisible(payload)
}

#' Assemble the payload the page renders
#' @param assembled Output of `quiz_assemble()`.
#' @param part_b Output of `quiz_build_part_b()`.
#' @param data_end Last day with data (`quiz_reduce_data_end()`), or NULL.
#' @noRd
quiz_make_payload <- function(assembled, part_b, data_end,
                              glossary = wave_glossary()) {
  s <- quiz_settings()
  keys <- glossary$acronym
  questions <- lapply(assembled$questions, function(q) {
    list(
      id = q$id,
      tag = q$tag,
      difficulty = q$difficulty,
      gap = round(q$gap, 4),
      prompt = quiz_text_html(q$prompt, keys),
      prompt_text = quiz_text_plain(q$prompt),
      options = as.list(q$options),
      option_values = if (is.null(q$option_values)) NULL else as.list(q$option_values),
      correct_index = q$correct_index,
      explanation = quiz_text_html(q$explanation, keys),
      details_href = q$details_href,
      details_label = q$details_label,
      source_target = q$source_target
    )
  })
  screens <- lapply(part_b, function(sc) {
    sc$question <- quiz_text_html(sc$question, keys)
    sc$hint <- quiz_text_html(sc$hint, keys)
    sc
  })
  skipped <- lapply(seq_len(nrow(assembled$skipped)), function(i) {
    list(id = assembled$skipped$id[i], reason = assembled$skipped$reason[i])
  })
  payload <- list(
    meta = list(
      version = s$version,
      data_end = if (is.null(data_end)) NULL else data_end,
      status = assembled$status,
      n_expected = assembled$n_expected,
      skipped = skipped,
      conf_min = s$conf_min,
      conf_max = s$conf_max,
      low_confidence_below = s$low_confidence_below,
      tiers = as.list(s$tiers),
      tags = as.list(s$tags)
    ),
    questions = questions,
    part_b = screens,
    glossary = quiz_glossary_payload(glossary)
  )
  quiz_validate_payload(payload)
}

#' JSON safe to place inside a <script type="application/json"> element
#'
#' Every `<` becomes `\u003c`, so the text can never contain `</script>` or
#' `<!--`; JSON.parse reads it back to the same value.
#' @noRd
quiz_payload_json <- function(payload) {
  json <- jsonlite::toJSON(
    payload,
    auto_unbox = TRUE, null = "null", na = "null", digits = NA, pretty = FALSE
  )
  gsub("<", "\\u003c", as.character(json), fixed = TRUE)
}

quiz_read_asset <- function(path) {
  if (!file.exists(path)) {
    cli::cli_abort(c("x" = "Quiz asset {.file {path}} does not exist."))
  }
  paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}

#' The page fragment: root element, payload, styles, script
#'
#' @param payload Output of `quiz_make_payload()`.
#' @param assets Paths of `quiz.css` and `quiz.js` (the `quiz_assets` target).
#' @return One string of raw HTML.
#' @noRd
quiz_render_page <- function(payload, assets) {
  css <- assets[grepl("quiz\\.css$", assets)]
  js <- assets[grepl("quiz\\.js$", assets)]
  if (length(css) != 1L || length(js) != 1L) {
    cli::cli_abort(c(
      "x" = "Expected one quiz.css and one quiz.js in {.arg assets}.",
      "i" = "Got {.val {assets}}."
    ))
  }
  paste0(
    '<div id="qz-root" class="qz" data-qz-version="', quiz_settings()$version, '">\n',
    "<noscript><p>This quiz needs JavaScript. Nothing is sent anywhere; ",
    "your answers stay in your browser.</p></noscript>\n",
    "</div>\n",
    '<script type="application/json" id="qz-data">', quiz_payload_json(payload), "</script>\n",
    "<style>\n", quiz_read_asset(css), "\n</style>\n",
    "<script>\n", quiz_read_asset(js), "\n</script>\n"
  )
}
