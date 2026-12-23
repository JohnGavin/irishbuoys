#' Problem-audit quiz: Part A (scored questions about this project)
#'
#' @description
#' Builders for the "Do you know your project?" quiz page (pilot for a
#' problem-audit interview). Every question is a small reducing step over an
#' existing target: the correct answer and the three distractors are computed
#' by code, so the answers change with the data and are never typed here.
#'
#' The page holds questions only. The reader's answers stay in their browser.
#'
#' @details
#' Pipeline shape (see `R/tar_plans/plan_quiz.R`):
#' reducers (`quiz_reduce_*`) -> `quiz_assemble()` -> `quiz_make_payload()` ->
#' `quiz_page_html()`. All functions here are pure and unit-tested on
#' fixtures; the real answers are proven by the CI build.
#'
#' @name quiz
#' @keywords internal
#' @noRd
NULL

# ---- Settings (one home) ----------------------------------------------------

#' Quiz settings: the one home for every number the page uses
#' @noRd
quiz_settings <- function() {
  list(
    version = 1L,
    n_options = 4L,
    conf_min = 50L,
    conf_max = 100L,
    # A right answer given with less confidence than this is a candidate issue
    low_confidence_below = 70L,
    tiers = c("easy", "medium", "hard"),
    tags = c("data coverage", "data quality", "method", "outputs"),
    repo_blob_base = "https://github.com/JohnGavin/irishbuoys/blob/main/"
  )
}

# The pipeline choices the questions rely on. Each one is checked against the
# pipeline source by tests/testthat/test-quiz.R, so a change there fails a test
# instead of silently making a quiz answer wrong.
quiz_used_threshold <- function() "medium"   # plan_wave_analysis.R: return_levels_per_station
quiz_return_period <- function() 10          # plan_wave_analysis.R: return_periods = c(1, 5, 10)

# ---- Conditions -------------------------------------------------------------

# A question that cannot be built from today's data (a tie for first place, a
# source target that is absent) is "indeterminate", not an error: the page then
# shows fewer questions and says why. Any other error is a bug and propagates.
quiz_indeterminate <- function(msg) {
  cli::cli_abort(
    c("x" = "{msg}"),
    class = "quiz_indeterminate",
    reason = msg,
    call = NULL
  )
}

# TRUE when `x` is a data frame with rows and all of `cols`; otherwise warns
# (visible in the tar_make log) and returns FALSE so the reducer yields NULL.
quiz_cols_ok <- function(x, cols, name) {
  if (is.null(x)) {
    cli::cli_warn("Quiz source {.val {name}} is NULL; its questions are skipped.")
    return(FALSE)
  }
  if (!is.data.frame(x) || nrow(x) == 0L) {
    cli::cli_warn("Quiz source {.val {name}} is not a non-empty data frame; its questions are skipped.")
    return(FALSE)
  }
  absent <- setdiff(cols, names(x))
  if (length(absent) > 0L) {
    cli::cli_warn(c(
      "Quiz source {.val {name}} lacks column{?s} {.field {absent}}; its questions are skipped.",
      "i" = "It has {.field {names(x)}}."
    ))
    return(FALSE)
  }
  TRUE
}

# ---- Reducers: one small table per upstream target --------------------------

#' Coverage per station from `wave_vignette_missing_summary`
#' @noRd
quiz_reduce_missing <- function(missing_summary) {
  cols <- c("station_id", "total_days", "days_wind_obs", "pct_wave", "pct_hmax")
  if (!quiz_cols_ok(missing_summary, cols, "wave_vignette_missing_summary")) {
    return(NULL)
  }
  data.frame(
    station = as.character(missing_summary$station_id),
    total_days = as.numeric(missing_summary$total_days),
    pct_wave = as.numeric(missing_summary$pct_wave),
    pct_hmax = as.numeric(missing_summary$pct_hmax),
    days_wind_missing = as.numeric(missing_summary$total_days) -
      as.numeric(missing_summary$days_wind_obs),
    stringsAsFactors = FALSE
  )
}

#' GPD fit sizes and shapes from `wave_vignette_gpd_params`
#' @noRd
quiz_reduce_gpd <- function(gpd_params) {
  cols <- c("variable", "station", "n_exceedances", "shape")
  if (!quiz_cols_ok(gpd_params, cols, "wave_vignette_gpd_params")) {
    return(NULL)
  }
  data.frame(
    variable = as.character(gpd_params$variable),
    station = as.character(gpd_params$station),
    n_exceedances = as.numeric(gpd_params$n_exceedances),
    shape = as.numeric(gpd_params$shape),
    stringsAsFactors = FALSE
  )
}

#' Threshold sensitivity rows from `wave_vignette_threshold_sens`
#' @noRd
quiz_reduce_threshold <- function(threshold_sens) {
  cols <- c("threshold", "quantile", "n_exceed")
  if (!quiz_cols_ok(threshold_sens, cols, "wave_vignette_threshold_sens")) {
    return(NULL)
  }
  data.frame(
    threshold = as.character(threshold_sens$threshold),
    pct = as.numeric(sub("%", "", as.character(threshold_sens$quantile), fixed = TRUE)),
    n_exceed = as.numeric(threshold_sens$n_exceed),
    stringsAsFactors = FALSE
  )
}

#' Pooled GEV sample sizes from `wave_vignette_gev_pooled_params`
#' @noRd
quiz_reduce_gev <- function(gev_params) {
  cols <- c("Variable", "N_years")
  if (!quiz_cols_ok(gev_params, cols, "wave_vignette_gev_pooled_params")) {
    return(NULL)
  }
  data.frame(
    variable = as.character(gev_params$Variable),
    n_years = as.numeric(gev_params$N_years),
    stringsAsFactors = FALSE
  )
}

#' One return level per station from `return_levels_per_station`
#' @noRd
quiz_reduce_return_levels <- function(return_levels,
                                      variable = "avg_wave",
                                      period = quiz_return_period()) {
  cols <- c("station", "variable", "return_period", "return_level")
  if (!quiz_cols_ok(return_levels, cols, "return_levels_per_station")) {
    return(NULL)
  }
  keep <- return_levels$variable == variable &
    return_levels$return_period == period &
    !is.na(return_levels$return_level)
  out <- data.frame(
    station = as.character(return_levels$station[keep]),
    return_level = as.numeric(return_levels$return_level[keep]),
    stringsAsFactors = FALSE
  )
  if (nrow(out) == 0L) {
    cli::cli_warn("No {variable} return level for period {period} in return_levels_per_station; its question is skipped.")
    return(NULL)
  }
  out
}

#' Rogue-wave event counts per station from `rogue_wave_events`
#' @noRd
quiz_reduce_rogue <- function(rogue_events) {
  if (!quiz_cols_ok(rogue_events, "station_id", "rogue_wave_events")) {
    return(NULL)
  }
  counts <- table(as.character(rogue_events$station_id))
  data.frame(
    station = names(counts),
    n = as.numeric(counts),
    stringsAsFactors = FALSE
  )
}

#' Last day with data, from `missing_data_grid`
#' @noRd
quiz_reduce_data_end <- function(missing_grid) {
  if (!quiz_cols_ok(missing_grid, "date", "missing_data_grid")) {
    return(NULL)
  }
  format(max(as.Date(missing_grid$date), na.rm = TRUE), "%Y-%m-%d")
}

# ---- Option builders --------------------------------------------------------

quiz_fmt <- function(x, digits = 0L, unit = "") {
  paste0(formatC(x, format = "f", digits = digits, big.mark = ","), unit)
}

#' Correct item plus its nearest rivals, for "which station ...?" questions
#'
#' The correct item is the max (or min). The distractors are the items closest
#' to it in value, so the gap to the runner-up is the difficulty. A tie for
#' first place has no correct answer and is reported as indeterminate.
#' @noRd
quiz_options_ranked <- function(items, values, direction = c("max", "min"),
                                n_options = quiz_settings()$n_options) {
  direction <- match.arg(direction)
  if (is.null(items) || is.null(values)) {
    quiz_indeterminate("The source for this question is not available.")
  }
  ok <- !is.na(items) & !is.na(values)
  items <- as.character(items[ok])
  values <- as.numeric(values[ok])
  if (anyDuplicated(items) > 0L) {
    quiz_indeterminate("The source has the same item more than once.")
  }
  if (length(items) < n_options) {
    quiz_indeterminate(sprintf(
      "Only %d items have a value; %d are needed for the options.",
      length(items), n_options
    ))
  }
  ord <- order(values, items, decreasing = c(direction == "max", FALSE),
               method = "radix")
  items <- items[ord]
  values <- values[ord]
  if (values[1L] == values[2L]) {
    quiz_indeterminate(sprintf(
      "%s and %s tie for first place (%s), so there is no single correct answer.",
      items[1L], items[2L], format(values[1L])
    ))
  }
  list(
    correct = items[1L],
    options = items[seq_len(n_options)],
    values = values[seq_len(n_options)],
    gap = abs(values[1L] - values[2L]) / max(abs(values[1L]), abs(values[2L])),
    all_items = items,
    all_values = values
  )
}

#' Correct number plus computed distractors, for "how many ...?" questions
#'
#' Distractors are the correct value scaled by `1 +/- spread` multiples
#' (bounded by `lo` and `hi`), or the nearest values of `pool`/`decoys`. The
#' difficulty gap is the relative distance to the nearest distractor.
#' @noRd
quiz_options_numeric <- function(value, spread = 0.3, digits = 0L,
                                 lo = 0, hi = Inf,
                                 pool = NULL, decoys = NULL,
                                 n_options = quiz_settings()$n_options) {
  if (is.null(value) || length(value) != 1L || is.na(value)) {
    quiz_indeterminate("The source for this question is not available.")
  }
  value <- round(as.numeric(value), digits)
  tidy <- function(x) {
    x <- round(as.numeric(x), digits)
    unique(x[!is.na(x) & x != value & x >= lo & x <= hi])
  }
  cand <- tidy(if (is.null(pool) && is.null(decoys)) {
    value * (1 + spread * c(-1, 1, 2, -2, 3, -3, 4))
  } else {
    c(pool, decoys)
  })
  if (length(cand) < n_options - 1L) {
    # Rounding can collapse small values onto each other: fall back to
    # neighbours one unit of the last digit apart.
    step <- 10^(-digits)
    cand <- unique(c(cand, tidy(value + step * c(1, -1, 2, -2, 3, -3, 4, -4))))
  }
  if (length(cand) < n_options - 1L) {
    quiz_indeterminate("Not enough distinct distractors could be computed.")
  }
  cand <- cand[order(abs(cand - value), cand)][seq_len(n_options - 1L)]
  list(
    correct = value,
    options = c(value, cand),
    gap = min(abs(cand - value)) / max(abs(value), .Machine$double.eps)
  )
}

# ---- Difficulty -------------------------------------------------------------

#' Tier by gap: the largest gaps are the easiest third
#'
#' Rank-based so the tiers are always as even as the count allows (4/4/4 for
#' 12 questions), whatever the data are.
#' @noRd
quiz_assign_difficulty <- function(gap, tiers = quiz_settings()$tiers) {
  n <- length(gap)
  if (n == 0L) {
    return(character())
  }
  r <- rank(-gap, ties.method = "first")
  tiers[ceiling(r * length(tiers) / n)]
}

#' Fail when a difficulty tier has no question
#' @noRd
quiz_check_tiers <- function(difficulty, tiers = quiz_settings()$tiers) {
  counts <- table(factor(difficulty, levels = tiers))
  empty <- names(counts)[counts == 0L]
  if (length(empty) > 0L) {
    cli::cli_abort(
      c(
        "x" = "Difficulty tier{?s} {.val {empty}} {?has/have} no question.",
        "i" = "Counts: {paste(names(counts), counts, sep = '=', collapse = ', ')}."
      ),
      class = "quiz_empty_tier"
    )
  }
  invisible(counts)
}

# ---- Text with glossary pop-ups ---------------------------------------------

#' Escape text and turn `{{key}}` / `{{key|label}}` into pop-up buttons
#'
#' Also turns `code` into <code>. Unknown glossary keys abort, so a typo or a
#' removed glossary row fails the build instead of showing a dead term.
#' @noRd
quiz_text_html <- function(text, keys) {
  vapply(as.character(text), function(one) {
    esc <- htmltools::htmlEscape(one)
    m <- gregexpr("\\{\\{[^}]+\\}\\}", esc)
    tokens <- regmatches(esc, m)[[1L]]
    if (length(tokens) > 0L) {
      repl <- vapply(tokens, function(tok) {
        inner <- substr(tok, 3L, nchar(tok) - 2L)
        parts <- strsplit(inner, "|", fixed = TRUE)[[1L]]
        key <- parts[1L]
        label <- if (length(parts) > 1L) parts[2L] else key
        # keys are matched against the unescaped glossary acronym
        raw_key <- gsub("&amp;", "&", gsub("&lt;", "<", gsub("&gt;", ">", key)))
        if (!raw_key %in% keys) {
          cli::cli_abort(c(
            "x" = "Unknown glossary term {.val {raw_key}} in quiz text.",
            "i" = "Add it to {.fn wave_glossary} or fix the text."
          ))
        }
        sprintf(
          '<button type="button" class="qz-term" data-term="%s" aria-expanded="false">%s</button>',
          htmltools::htmlEscape(raw_key, attribute = TRUE), label
        )
      }, character(1L), USE.NAMES = FALSE)
      regmatches(esc, m) <- list(repl)
    }
    gsub("`([^`]+)`", "<code>\\1</code>", esc)
  }, character(1L), USE.NAMES = FALSE)
}

# ---- Question definitions ---------------------------------------------------

# Ranked question over a column of a source table.
quiz_build_ranked <- function(src, value_col, direction, what, unit = "",
                              digits = 0L, item_col = "station",
                              noun = "station") {
  if (is.null(src)) quiz_indeterminate("The source for this question is not available.")
  r <- quiz_options_ranked(src[[item_col]], src[[value_col]], direction)
  shown <- paste0(
    r$all_items, " ", quiz_fmt(r$all_values, digits, unit),
    collapse = ", "
  )
  list(
    correct = r$correct,
    options = r$options,
    option_values = quiz_fmt(r$values, digits, unit),
    gap = r$gap,
    summary = sprintf(
      "%s per %s, %s first: %s.", what, noun,
      if (direction == "max") "highest" else "lowest", shown
    )
  )
}

# Numeric question over a single value.
quiz_build_numeric <- function(value, what, unit = "", digits = 0L, ...) {
  r <- quiz_options_numeric(value, digits = digits, ...)
  list(
    correct = quiz_fmt(r$correct, digits, unit),
    options = quiz_fmt(r$options, digits, unit),
    option_values = NULL,
    gap = r$gap,
    summary = sprintf("%s: %s.", what, quiz_fmt(r$correct, digits, unit))
  )
}

# Pick one variable's rows from the GPD table.
quiz_gpd_rows <- function(gpd, variable) {
  if (is.null(gpd)) quiz_indeterminate("The source for this question is not available.")
  rows <- gpd[gpd$variable == variable, , drop = FALSE]
  if (nrow(rows) == 0L) {
    quiz_indeterminate(sprintf("No GPD rows for %s.", variable))
  }
  rows
}

#' The twelve fixed Part A questions
#'
#' Each definition names its reducer source (`src`), the target it proves it
#' from, and the dashboard page (`details`) whose section shows the numbers.
#' `build()` receives the named list of reducer outputs.
#' @noRd
quiz_question_defs <- function() {
  overview <- "overview"
  extremes <- "hourly-max"
  rogue <- "rogue-waves"
  list(
    list(
      id = "cov_wave_lowest", tag = "data coverage",
      prompt = "Which buoy station has the lowest share of days with wave height ({{Hs}}) observations?",
      target = "wave_vignette_missing_summary", details = overview,
      details_label = "Overview: Missing Data by Station",
      build = function(s) {
        quiz_build_ranked(s$missing, "pct_wave", "min",
          "Share of days with wave height observations", "%", 1L)
      }
    ),
    list(
      id = "cov_hmax_lowest", tag = "data coverage",
      prompt = "Which buoy station has the lowest share of days with maximum wave height ({{Hmax}}) observations?",
      target = "wave_vignette_missing_summary", details = overview,
      details_label = "Overview: Missing Data by Station",
      build = function(s) {
        quiz_build_ranked(s$missing, "pct_hmax", "min",
          "Share of days with maximum wave height observations", "%", 1L)
      }
    ),
    list(
      id = "cov_record_longest", tag = "data coverage",
      prompt = "Which buoy station has the longest record, counted in days from its first to its last observation?",
      target = "wave_vignette_missing_summary", details = overview,
      details_label = "Overview: Missing Data by Station",
      build = function(s) {
        quiz_build_ranked(s$missing, "total_days", "max",
          "Days from first to last observation", " days")
      }
    ),
    list(
      id = "qual_wind_gap_days", tag = "data quality",
      prompt = "Which buoy station has the most days with no wind observation at all?",
      target = "wave_vignette_missing_summary", details = overview,
      details_label = "Overview: Missing Data by Station",
      build = function(s) {
        quiz_build_ranked(s$missing, "days_wind_missing", "max",
          "Days with no wind observation", " days")
      }
    ),
    list(
      id = "qual_rogue_tail_fewest", tag = "data quality",
      prompt = "Which buoy station has the fewest observations above the {{GPD}} threshold for maximum wave height ({{Hmax}}), so the least data behind its tail estimate?",
      target = "wave_vignette_gpd_params", details = extremes,
      details_label = "Hourly Max: GPD Parameters",
      build = function(s) {
        rows <- quiz_gpd_rows(s$gpd, "Rogue Wave")
        quiz_build_ranked(rows, "n_exceedances", "min",
          "Observations above the threshold (Rogue Wave fit)")
      }
    ),
    list(
      id = "qual_m3_exceed", tag = "data quality",
      prompt = "How many observations above the threshold does the {{GPD}} fit for wave height at station M3 use?",
      target = "wave_vignette_threshold_sens", details = extremes,
      details_label = "Hourly Max: Threshold sensitivity",
      build = function(s) {
        t <- s$threshold
        if (is.null(t)) quiz_indeterminate("The source for this question is not available.")
        n <- t$n_exceed[t$threshold == quiz_used_threshold()]
        if (length(n) != 1L) quiz_indeterminate("No single threshold row is used for return levels.")
        quiz_build_numeric(n, "Observations above the threshold at M3", spread = 0.25)
      }
    ),
    list(
      id = "method_threshold", tag = "method",
      prompt = "Which percentile of the data is the threshold behind the per-station {{GPD}} return levels?",
      target = "wave_vignette_threshold_sens", details = extremes,
      details_label = "Hourly Max: Threshold sensitivity",
      build = function(s) {
        t <- s$threshold
        if (is.null(t)) quiz_indeterminate("The source for this question is not available.")
        used <- t$pct[t$threshold == quiz_used_threshold()]
        if (length(used) != 1L) quiz_indeterminate("No single threshold row is used for return levels.")
        quiz_build_numeric(
          used, "Threshold percentile used for return levels", unit = "%",
          pool = t$pct, decoys = c(80, 98), lo = 50, hi = 100
        )
      }
    ),
    list(
      id = "method_gev_years", tag = "method",
      prompt = "How many years of annual maxima feed the pooled {{GEV}} fit for significant wave height ({{Hs}})?",
      target = "wave_vignette_gev_pooled_params", details = extremes,
      details_label = "Hourly Max: GEV Pooled (Illustrative)",
      build = function(s) {
        g <- s$gev
        if (is.null(g)) quiz_indeterminate("The source for this question is not available.")
        n <- g$n_years[g$variable == "Signif Wave"]
        if (length(n) != 1L) quiz_indeterminate("No single pooled GEV row for Signif Wave.")
        quiz_build_numeric(n, "Years of annual maxima in the pooled GEV fit", spread = 0.4, lo = 1)
      }
    ),
    list(
      id = "method_gust_shape", tag = "method",
      prompt = "Which buoy station has the smallest {{GPD}} shape parameter for wind gusts?",
      target = "wave_vignette_gpd_params", details = extremes,
      details_label = "Hourly Max: GPD Parameters",
      build = function(s) {
        rows <- quiz_gpd_rows(s$gpd, "Wind Gust")
        quiz_build_ranked(rows, "shape", "min",
          "GPD shape parameter (Wind Gust fit)", digits = 3L)
      }
    ),
    list(
      id = "out_rl_wave", tag = "outputs",
      prompt = "Which buoy station has the highest 10-year {{RL|return level}} for average wave height?",
      target = "return_levels_per_station", details = extremes,
      details_label = "Hourly Max: Return Levels",
      build = function(s) {
        quiz_build_ranked(s$return_levels, "return_level", "max",
          "10-year return level of average wave height", " m", 2L)
      }
    ),
    list(
      id = "out_rogue_station", tag = "outputs",
      prompt = "Which buoy station recorded the most {{Rogue|rogue wave}} events?",
      target = "rogue_wave_events", details = rogue,
      details_label = "Rogue Waves",
      build = function(s) {
        quiz_build_ranked(s$rogue, "n", "max", "Rogue wave events", " events")
      }
    ),
    list(
      id = "out_rogue_total", tag = "outputs",
      prompt = "How many {{Rogue|rogue wave}} events are in the analysis data?",
      target = "rogue_wave_events", details = overview,
      details_label = "Overview: Key Metrics",
      build = function(s) {
        if (is.null(s$rogue)) quiz_indeterminate("The source for this question is not available.")
        quiz_build_numeric(sum(s$rogue$n), "Rogue wave events in total", spread = 0.3, lo = 1)
      }
    )
  )
}

# ---- Assembly ---------------------------------------------------------------

# Stable option order that does not depend on the RNG: sort by a hash of
# question id and option text, so a rebuild with the same data gives the same page.
quiz_shuffle <- function(options, id) {
  keys <- vapply(options, function(o) rlang::hash(paste(id, o)), character(1L))
  order(keys, method = "radix")
}

quiz_make_question <- function(def, built) {
  ord <- quiz_shuffle(built$options, def$id)
  options <- built$options[ord]
  list(
    id = def$id,
    tag = def$tag,
    gap = built$gap,
    prompt = def$prompt,
    options = options,
    option_values = if (is.null(built$option_values)) NULL else built$option_values[ord],
    correct_index = match(built$correct, options),
    explanation = paste0(built$summary, " Computed from the `", def$target, "` target."),
    details_href = paste0("wave_analysis.html#", def$details),
    details_label = def$details_label,
    source_target = def$target
  )
}

#' Build every question from the reducer outputs
#'
#' @param src Named list of reducer outputs (`missing`, `gpd`, `threshold`,
#'   `gev`, `return_levels`, `rogue`).
#' @param defs Question definitions.
#' @param strict When `TRUE`, an unbuildable question or an empty difficulty
#'   tier is an error (used by tests). The pipeline uses `FALSE` so a data
#'   tie cannot block the daily data update; the page then says it is degraded.
#' @return List with `questions`, `skipped` (id and reason), `status`.
#' @noRd
quiz_assemble <- function(src, defs = quiz_question_defs(), strict = FALSE) {
  questions <- list()
  skipped <- data.frame(id = character(), reason = character(), stringsAsFactors = FALSE)
  for (def in defs) {
    res <- tryCatch(
      list(question = quiz_make_question(def, def$build(src))),
      quiz_indeterminate = function(e) list(reason = e$reason)
    )
    if (is.null(res$question)) {
      if (strict) {
        reason <- res$reason
        cli::cli_abort(c("x" = "Question {.val {def$id}} could not be built.", "i" = "{reason}"))
      }
      skipped[nrow(skipped) + 1L, ] <- list(def$id, res$reason)
    } else {
      questions[[length(questions) + 1L]] <- res$question
    }
  }
  difficulty <- quiz_assign_difficulty(vapply(questions, function(q) q$gap, numeric(1L)))
  for (i in seq_along(questions)) {
    questions[[i]]$difficulty <- difficulty[i]
  }
  tiers <- quiz_settings()$tiers
  if (strict) {
    quiz_check_tiers(difficulty)
  }
  # easy first, then medium, then hard; stable within a tier
  if (length(questions) > 0L) {
    questions <- questions[order(match(difficulty, tiers), seq_along(questions))]
  }
  tier_ok <- all(tiers %in% difficulty)
  status <- if (nrow(skipped) == 0L && length(questions) == length(defs) && tier_ok) {
    "ok"
  } else {
    "degraded"
  }
  if (status == "degraded") {
    n_built <- length(questions)
    n_defs <- length(defs)
    why <- paste(sprintf("%s (%s)", skipped$id, skipped$reason), collapse = "; ")
    cli::cli_warn(c(
      "Quiz is degraded: {n_built} of {n_defs} questions built.",
      "i" = "Skipped: {why}"
    ))
  }
  list(questions = questions, skipped = skipped, status = status, n_expected = length(defs))
}
