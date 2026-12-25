# Dry-run guard for the pipeline.
#
# data-update.yml computes ONE value, `dry_run`, and exports it to the
# pipeline as the environment variable IRISHBUOYS_DRY_RUN. In a dry run the
# workflow also withholds the Gmail secrets; the helpers here are the second
# lock, so a credential that reached the process still cannot send mail.
#
# Rule: only an unset / empty variable or exactly "false" means "live".
# Every other value ("true", "1", a typo) is a dry run (fail safe).

#' Is this pipeline run a dry run?
#'
#' @return `TRUE` when `IRISHBUOYS_DRY_RUN` is set to anything except
#'   an empty string or `"false"` (case-insensitive, whitespace ignored).
#'   Unset means a normal run, which keeps local runs and the storm-alert
#'   workflow unchanged.
#' @noRd
ib_dry_run <- function() {
  value <- tolower(trimws(Sys.getenv("IRISHBUOYS_DRY_RUN", unset = "")))
  nzchar(value) && !identical(value, "false")
}

#' Gmail user name for sending, or "" when sending is not allowed
#'
#' @return The `GMAIL_USERNAME` variable, or `""` in a dry run.
#' @noRd
ib_gmail_user <- function() {
  if (ib_dry_run()) {
    return("")
  }
  Sys.getenv("GMAIL_USERNAME")
}

#' Gmail app password for sending, or "" when sending is not allowed
#'
#' @return The `GMAIL_APP_PASSWORD` variable, or `""` in a dry run.
#' @noRd
ib_gmail_pass <- function() {
  if (ib_dry_run()) {
    return("")
  }
  Sys.getenv("GMAIL_APP_PASSWORD")
}
