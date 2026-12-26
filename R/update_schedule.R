# When the public data is refreshed, in words.
#
# The one home of the schedule is the cron line of
# .github/workflows/data-update.yml. Every sentence about it (storm email, API
# page, sources.json) is made here from that line; none is typed.

#' The Cron Line of the Data Update
#'
#' @param path Workflow file. By default the one of the source tree the package
#'   is loaded from (or of the working directory); an installed package has none.
#' @return The cron expression, or `NA` when there is no file or no schedule.
#' @noRd
buoy_update_cron <- function(path = NULL) {
  if (is.null(path)) {
    roots <- c(".", getNamespaceInfo("irishbuoys", "path"))
    path <- file.path(roots, ".github", "workflows", "data-update.yml")
  }
  path <- path[file.exists(path)]
  if (length(path) == 0L) {
    return(NA_character_)
  }
  lines <- grep("^\\s*-\\s*cron:", readLines(path[1], warn = FALSE), value = TRUE)
  if (length(lines) == 0L) {
    return(NA_character_)
  }
  sub("^\\s*-\\s*cron:\\s*['\"]?([^'\"#]*[^'\"# ]).*$", "\\1", lines[1])
}

#' How Often a Cron Line Runs, in Words
#'
#' Handles whole hours of the day, on all days or on each n-th day of the month. Any other line is described as "on a schedule", never guessed.
#'
#' @param cron Cron expression of five fields, or `NA`.
#' @param times Add the times of day (UTC)?
#' @return A phrase such as `"every second day"` or, with `times`,
#'   `"every second day (odd days of the month) at 06:00 UTC"`.
#' @noRd
cron_in_words <- function(cron, times = FALSE) {
  unknown <- "on a schedule"
  field <- strsplit(trimws(cron), "\\s+")[[1]]
  if (is.na(cron) || length(field) != 5L || !grepl("^[0-9]+$", field[1]) ||
      !identical(field[4:5], c("*", "*"))) {
    return(unknown)
  }
  hours <- cron_hours(field[2])
  step <- if (field[3] == "*") {
    1L
  } else if (grepl("^[*]/[1-9][0-9]?$", field[3])) {
    as.integer(sub("^[*]/", "", field[3]))
  } else {
    NA_integer_
  }
  if (anyNA(hours) || is.na(step)) {
    return(unknown)
  }
  n <- length(hours)
  if (step > 1L && n > 1L) {
    return(unknown)
  }
  gap <- unique(diff(c(hours, hours[1] + 24L)))
  words <- if (step == 2L) {
    "every second day"
  } else if (step > 2L) {
    paste("every", step, "days")
  } else if (n == 1L) {
    "every day"
  } else if (length(gap) == 1L) {
    if (gap == 1L) "every hour" else paste("every", gap, "hours")
  } else {
    paste(n, "times a day")
  }
  if (!times || n == 24L) {
    return(words)
  }
  paste0(
    words, if (step == 2L) " (odd days of the month)", " at ",
    paste(sprintf("%02d:%02d", hours, as.integer(field[1])), collapse = ", "), " UTC"
  )
}

# Hours of a cron hour field: "6", "0,6,12,18", "*" or "*/6"; NA for any other.
cron_hours <- function(field) {
  if (grepl("^[0-9]+(,[0-9]+)*$", field)) {
    hours <- sort(unique(as.integer(strsplit(field, ",")[[1]])))
    return(if (all(hours <= 23L)) hours else NA_integer_)
  }
  if (field == "*") {
    return(0:23)
  }
  if (grepl("^[*]/[1-9][0-9]?$", field)) {
    return(seq.int(0L, 23L, by = as.integer(sub("^[*]/", "", field))))
  }
  NA_integer_
}

#' The Update Schedule as a Phrase for a Page or the API
#'
#' @param cron Cron expression; by default that of data-update.yml.
#' @return For example `"Every second day (odd days of the month) at 06:00 UTC"`.
#' @noRd
buoy_update_text <- function(cron = buoy_update_cron()) {
  words <- cron_in_words(cron, times = TRUE)
  paste0(toupper(substr(words, 1, 1)), substring(words, 2))
}
