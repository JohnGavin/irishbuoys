#' Problem-audit quiz: Part B (eight screens, not scored)
#'
#' @description
#' Part B asks the eight problem-audit questions (P1-P4 before a build, Q1-Q4
#' after it). Each screen shows candidate statements that code extracted from
#' this repository's own files, with file and line, so the reader can pick one,
#' edit it, or write their own, and mark any loaded word.
#'
#' The extraction and its check are pure functions of the files, so they are
#' tested on fixture directories. `quiz_check_quotes()` fails when a quoted
#' line no longer exists at its file and line.
#'
#' @name quiz_part_b
#' @keywords internal
#' @noRd
NULL

#' The eight screens and where to look for candidate statements
#'
#' `probes` are regular expressions (PCRE, case-insensitive) matched line by
#' line against files matching `glob` (relative to the project root).
#' @noRd
quiz_part_b_spec <- function() {
  probe <- function(glob, pattern, max = 3L) {
    list(glob = glob, pattern = pattern, max = max)
  }
  list(
    list(
      id = "P1", phase = "before a build", title = "The decision",
      question = "What decision, by whom, changes because of this output?",
      hint = "Pick the statement that comes closest to naming a decision and its owner, edit it, or write your own.",
      probes = list(
        probe("README.qmd", "(provides tools|predictive models)", 2L),
        probe("DESCRIPTION", "(Provides tools|predictive models)", 2L),
        probe("README.qmd", "^- \\*\\*[A-Z][^*]+\\*\\*:", 3L)
      )
    ),
    list(
      id = "P2", phase = "before a build", title = "The wording",
      question = "Pick one variable name, metric or model target. How could its wording or choice bias the answer?",
      hint = "Look for a name that sounds like a conclusion, and mark any word that leads the reader.",
      probes = list(
        probe("R/tar_plans/plan_wave_analysis.R", "label = \"", 4L),
        probe("vignettes/wave_analysis.qmd", "abbr title=", 4L),
        probe("R/rogue_waves.R", "(Extreme definition|Standard rogue wave threshold)", 2L)
      )
    ),
    list(
      id = "P3", phase = "before a build", title = "The inputs",
      question = "For each input: what is its source, how late can it arrive, and what happens when it is missing?",
      hint = "Pick the statement that says most about the data source and how late the data arrive.",
      probes = list(
        probe(".github/workflows/data-update.yml", "(~10h lag|delayed mode|ERDDAP is unreachable|168h)", 4L),
        probe("README.qmd", "(real-time|ERDDAP server)", 3L)
      )
    ),
    list(
      id = "P4", phase = "before a build", title = "The falsifier",
      question = "What output, if you saw it, would show the approach is wrong?",
      hint = "Pick a check or caveat that could make the output visibly wrong, or write the output that would.",
      probes = list(
        probe("R/tar_plans/plan_wave_analysis.R", "validate_[a-z_]+\\(.*min_rows = ", 3L),
        probe("R/validation.R", "within physical bounds", 3L),
        probe("vignettes/wave_analysis.qmd", "illustrative", 2L)
      )
    ),
    list(
      id = "Q1", phase = "after a build", title = "Drift",
      question = "Does the output answer the question you gave in P1, or an easier one?",
      hint = "Pick the statement the output most directly supports, and compare it with your P1 statement.",
      probes = list(
        probe("README.qmd", "(Rogue|forecast|predict|return level)", 3L),
        probe("vignettes/wave_analysis.qmd", "(Rogue Wave Definition|Max Wave / Signif Wave)", 3L)
      )
    ),
    list(
      id = "Q2", phase = "after a build", title = "Evidence or plausibility",
      question = "For one real output, how would a sceptic tell a correct value from a plausible wrong one?",
      hint = "Pick an output that looks right but that nothing here checks, and say how it could be checked.",
      probes = list(
        probe("vignettes/wave_analysis.qmd", "(delta-method|block bootstrap)", 3L),
        probe("R/tar_plans/plan_wave_analysis.R", "(Bootstrap CIs|Order-statistics CIs)", 3L)
      )
    ),
    list(
      id = "Q3", phase = "after a build", title = "An unseen input",
      question = "Take one real input outside the test fixtures, such as a buoy outage or a sensor spike. What does the system do?",
      hint = "Pick the statement that says what happens, and mark it if it only describes the intended behaviour.",
      probes = list(
        probe(".github/workflows/data-update.yml", "(outage|offline|stale|unreachable)", 4L),
        probe(".github/workflows/data-update.yml", "(Warn at|do NOT abort)", 2L)
      )
    ),
    list(
      id = "Q4", phase = "after a build", title = "Decision readiness",
      question = "What can be decided from this today, and what is still unverified?",
      hint = "Pick a known limitation, or write what you would still want verified before acting on the output.",
      probes = list(
        probe("CHANGELOG.md", "(not changed|has no |does not|cannot|still say)", 4L),
        probe("vignettes/wave_analysis.qmd", "(illustrative|may not exist)", 2L)
      )
    )
  )
}

#' Files the probes read (relative to the project root)
#' @noRd
quiz_part_b_files <- function(root = ".", spec = quiz_part_b_spec()) {
  root <- sub("/+$", "", root)
  globs <- unique(unlist(lapply(spec, function(s) {
    vapply(s$probes, function(p) p$glob, character(1L))
  })))
  paths <- unlist(lapply(globs, function(g) Sys.glob(file.path(root, g))))
  sort(unique(substring(paths, nchar(root) + 2L)))
}

#' Extract candidate statements, with file and line, from the probe files
#' @return Data frame: screen, file, line, quote (the trimmed line).
#' @noRd
quiz_extract_candidates <- function(root = ".", spec = quiz_part_b_spec(),
                                    min_len = 25L, max_len = 320L) {
  root <- sub("/+$", "", root)
  rows <- list()
  for (s in spec) {
    for (p in s$probes) {
      files <- sort(Sys.glob(file.path(root, p$glob)))
      taken <- 0L
      for (f in files) {
        lines <- readLines(f, warn = FALSE, encoding = "UTF-8")
        hits <- which(grepl(p$pattern, lines, perl = TRUE, ignore.case = TRUE))
        for (i in hits) {
          if (taken >= p$max) break
          quote <- trimws(lines[i])
          if (nchar(quote) < min_len || nchar(quote) > max_len) next
          rows[[length(rows) + 1L]] <- data.frame(
            screen = s$id,
            file = substring(f, nchar(root) + 2L),
            line = i,
            quote = quote,
            stringsAsFactors = FALSE
          )
          taken <- taken + 1L
        }
      }
    }
  }
  if (length(rows) == 0L) {
    return(data.frame(screen = character(), file = character(),
                      line = integer(), quote = character(),
                      stringsAsFactors = FALSE))
  }
  out <- do.call(rbind, rows)
  out[!duplicated(out[, c("screen", "file", "line")]), , drop = FALSE]
}

#' Check that every quoted line still exists at its file and line
#'
#' @param strict When `TRUE` (the pipeline and the tests), drift is an error.
#' @return Invisibly, the candidates with an `ok` column.
#' @noRd
quiz_check_quotes <- function(candidates, root = ".", strict = TRUE) {
  root <- sub("/+$", "", root)
  ok <- vapply(seq_len(nrow(candidates)), function(i) {
    path <- file.path(root, candidates$file[i])
    if (!file.exists(path)) {
      return(FALSE)
    }
    lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
    n <- candidates$line[i]
    n >= 1L && n <= length(lines) && identical(trimws(lines[n]), candidates$quote[i])
  }, logical(1L))
  candidates$ok <- ok
  if (strict && !all(ok)) {
    bad <- sprintf("%s:%d", candidates$file[!ok], candidates$line[!ok])
    cli::cli_abort(
      c(
        "x" = "{length(bad)} quoted line(s) no longer exist at their file and line.",
        "i" = "{bad}"
      ),
      class = "quiz_quote_drift"
    )
  }
  invisible(candidates)
}

#' Part B payload: the eight screens with their checked candidates
#' @noRd
quiz_build_part_b <- function(root = ".", spec = quiz_part_b_spec()) {
  candidates <- quiz_extract_candidates(root, spec)
  quiz_check_quotes(candidates, root, strict = TRUE)
  base <- quiz_settings()$repo_blob_base
  lapply(spec, function(s) {
    rows <- candidates[candidates$screen == s$id, , drop = FALSE]
    list(
      id = s$id,
      phase = s$phase,
      title = s$title,
      question = s$question,
      hint = s$hint,
      candidates = lapply(seq_len(nrow(rows)), function(i) {
        list(
          file = rows$file[i],
          line = rows$line[i],
          quote = rows$quote[i],
          href = paste0(base, rows$file[i], "#L", rows$line[i])
        )
      })
    )
  })
}
