# Tables and metrics of the telemetry page.
#
# The page also loads this file by itself with source(), so it must not need
# anything else of the package.

#' Create a DT datatable with export buttons
#' @param data Data frame to display
#' @param caption Table caption
#' @param pageLength Number of rows per page
#' @param order First sort order; `list()` keeps the order of the rows, `NULL` is the default of DT.
#' @noRd
create_telemetry_dt <- function(data, caption = NULL, pageLength = 10, order = NULL) {
  cap <- if (inherits(caption, "shiny.tag")) {
    # Already an htmltools tag (e.g., htmltools::tags$caption()) — use as-is
    caption
  } else if (!is.null(caption) && is.character(caption) && nzchar(caption)) {
    # Plain string — wrap in styled caption tag
    htmltools::tags$caption(
      style = "caption-side: top; font-size: 0.9em;",
      caption
    )
  } else {
    NULL
  }
  options <- list(
    dom = "Bfrtip",
    buttons = c("csv", "excel", "print"),
    pageLength = pageLength,
    scrollX = TRUE
  )
  if (!is.null(order)) options$order <- order
  DT::datatable(
    data,
    caption = cap,
    extensions = "Buttons",
    options = options,
    rownames = FALSE,
    class = "display compact"
  )
}

#' Metrics of the pipeline run, from the metadata of its store
#'
#' For the telemetry page, which calls it after the pipeline has finished. A
#' target cannot: `targets::tar_meta()` stops inside the pipeline it describes.
#' (The former targets swallowed that error, and the page said "NA seconds".)
#'
#' @param meta Result of `targets::tar_meta(targets_only = TRUE)`.
#' @param current Names of the targets of the pipeline as it is now
#'   (`targets::tar_manifest()`). The store keeps the metadata of targets that
#'   were deleted from the pipeline; they are left out. The branches of a target
#'   (`meta$parent`) stay with it.
#' @return `NULL` when no target has a recorded run, else a list of data frames:
#'   `status` (targets by state), `timing` (one row, seconds), `by_plan` (a TOTAL
#'   row, then one row per group) and `by_target`.
#' @noRd
pipeline_run_metrics <- function(meta, current) {
  if (!is.null(meta)) {
    meta <- meta[meta$name %in% current | meta$parent %in% current, , drop = FALSE]
  }
  if (is.null(meta) || nrow(meta) == 0L || all(is.na(meta$seconds))) {
    return(NULL)
  }
  # groups by the name of the target; the first group that fits
  groups <- c(
    data_acquisition = "buoy_data|station_metadata|erddap",
    quality_control = "validated|qc_",
    telemetry = "^(table_|plot_)?telemetry_",
    wave_analysis = paste0(
      "analysis_data|rogue_|extreme_|gev_|gpd_|return_|stl_|trend_|gust_|plot_"
    ),
    dashboard = "dashboard_|dash_|caption_",
    doc_examples = "code_readme_|code_parsed_|src_|readme_examples"
  )
  group <- vapply(meta$name, function(n) {
    fits <- vapply(groups, grepl, NA, x = n, ignore.case = TRUE)
    if (any(fits)) names(groups)[which(fits)[1]] else "other"
  }, "", USE.NAMES = FALSE)

  by_target <- data.frame(
    plan = group, target = meta$name, bytes = as.numeric(meta$bytes),
    seconds = as.numeric(meta$seconds),
    status = ifelse(is.na(meta$error), "completed", "errored")
  )
  total <- function(d, plan) {
    data.frame(
      plan = plan, n_targets = nrow(d), completed = sum(d$status == "completed"),
      total_mb = round(sum(d$bytes, na.rm = TRUE) / 1024^2, 2),
      total_seconds = round(sum(d$seconds, na.rm = TRUE), 1),
      # a group whose targets have no recorded time took none
      avg_seconds = if (all(is.na(d$seconds))) 0 else round(mean(d$seconds, na.rm = TRUE), 2)
    )
  }
  parts <- lapply(split(by_target, by_target$plan), function(d) total(d, d$plan[1]))
  parts <- do.call(rbind, parts)
  parts <- parts[order(-parts$n_targets), ]
  by_plan <- rbind(total(by_target, "TOTAL"), parts)
  rownames(by_plan) <- NULL
  status <- as.data.frame(table(status = by_target$status), responseName = "n_targets")
  status$status <- as.character(status$status)

  list(
    status = status,
    timing = data.frame(
      total_runtime_sec = sum(by_target$seconds, na.rm = TRUE),
      avg_runtime_sec = mean(by_target$seconds, na.rm = TRUE),
      max_runtime_sec = max(by_target$seconds, na.rm = TRUE),
      last_run = max(meta$time, na.rm = TRUE)
    ),
    by_plan = by_plan,
    by_target = by_target
  )
}

#' Tables of the pipeline metrics
#'
#' @param metrics Result of [pipeline_run_metrics()].
#' @param by `"bytes"` or `"seconds"`.
#' @param n Number of targets to show.
#' @noRd
pipeline_top_table <- function(metrics, by = c("bytes", "seconds"), n = 5L) {
  by <- match.arg(by)
  d <- metrics$by_target
  d <- utils::head(d[order(-d[[by]], na.last = NA), ], n)
  if (by == "bytes") {
    d$size_mb <- round(d$bytes / 1024^2, 2)
    return(create_telemetry_dt(
      d[c("plan", "target", "size_mb")],
      caption = paste("The", n, "largest targets by stored size, in MB. Source: targets::tar_meta().")
    ))
  }
  d$seconds <- round(d$seconds, 1)
  create_telemetry_dt(
    d[c("plan", "target", "seconds")],
    caption = paste("The", n, "slowest targets, in seconds. Source: targets::tar_meta().")
  )
}

#' @noRd
pipeline_plan_table <- function(metrics) {
  create_telemetry_dt(
    metrics$by_plan,
    caption = "Targets by group: number, stored size (MB) and time of the latest build (seconds). The TOTAL row is first, in bold.",
    pageLength = 15, order = list()
  ) |>
    DT::formatStyle("plan", target = "row", fontWeight = DT::styleEqual("TOTAL", "bold"))
}
