#' Targets Plan: Problem-audit quiz page
#'
#' Pre-computed data for `vignettes/problem_quiz.qmd` (a pilot of
#' "problem-audit" interviews). MANDATORY: the vignette holds no computation.
#'
#' @details
#' Targets:
#' - quiz_src_*        : one small reducing target per upstream target
#'                       (the answers of Part A come from these)
#' - quiz_questions    : the 12 questions, answers and distractors computed
#' - quiz_source_files : files Part B quotes (file format: a change reruns it)
#' - quiz_part_b       : eight screens with statements quoted from those files,
#'                       checked to still exist at their file and line
#' - quiz_assets       : the page's JavaScript and CSS (file format)
#' - quiz_payload      : questions + screens + glossary as one list
#' - quiz_page_html    : the raw HTML fragment the vignette prints
#'
#' A question that cannot be built from today's data (a tie for first place)
#' is skipped and the page says so, so a data quirk cannot block the daily
#' data update. A quoted line that no longer exists is a bug and fails the build.

plan_quiz <- list(

  # ---- Reducers: each keeps only the columns its questions use -------------
  targets::tar_target(quiz_src_missing, quiz_reduce_missing(wave_vignette_missing_summary)),
  targets::tar_target(quiz_src_gpd, quiz_reduce_gpd(wave_vignette_gpd_params)),
  targets::tar_target(quiz_src_threshold, quiz_reduce_threshold(wave_vignette_threshold_sens)),
  targets::tar_target(quiz_src_gev, quiz_reduce_gev(wave_vignette_gev_pooled_params)),
  targets::tar_target(quiz_src_return_levels, quiz_reduce_return_levels(return_levels_per_station)),
  targets::tar_target(quiz_src_rogue, quiz_reduce_rogue(rogue_wave_events)),
  targets::tar_target(quiz_src_data_end, quiz_reduce_data_end(missing_data_grid)),

  # ---- Part A ---------------------------------------------------------------
  targets::tar_target(
    quiz_questions,
    quiz_assemble(list(
      missing = quiz_src_missing,
      gpd = quiz_src_gpd,
      threshold = quiz_src_threshold,
      gev = quiz_src_gev,
      return_levels = quiz_src_return_levels,
      rogue = quiz_src_rogue
    ))
  ),

  # ---- Part B ---------------------------------------------------------------
  targets::tar_target(quiz_source_files, quiz_part_b_files(), format = "file"),
  targets::tar_target(
    quiz_part_b,
    {
      quiz_source_files  # dependency: rebuild when a quoted file changes
      quiz_build_part_b()
    }
  ),

  # ---- Page -----------------------------------------------------------------
  targets::tar_target(
    quiz_assets,
    c("inst/quiz/quiz.css", "inst/quiz/quiz.js"),
    format = "file"
  ),
  targets::tar_target(
    quiz_payload,
    quiz_make_payload(quiz_questions, quiz_part_b, quiz_src_data_end)
  ),
  targets::tar_target(quiz_page_html, quiz_render_page(quiz_payload, quiz_assets))
)
