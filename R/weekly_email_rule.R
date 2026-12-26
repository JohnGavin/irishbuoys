# When the weekly email is sent.
#
# data-update.yml runs every second day, and more often in storms; the email goes
# out in at most one of those runs per 7 days. The record of the last email is a
# git tag on the remote, `weekly-email-sent/YYYY-MM-DD`, read and written by
# scripts/weekly_email_record.sh. The workflow hands the date to the pipeline in
# WEEKLY_EMAIL_LAST_SENT. Nothing else counts as a record: a runner keeps no
# files, and the targets cache can hold the result of an earlier run or be lost.
#
#   never sent, or 7 days ago or more   due: send. Missed weeks give one email, at
#                                       the next run that works
#   less than 7 days ago                not due
#   the record could not be read        held: nothing is sent, the workflow opens
#                                       an issue, and the next run asks again. An
#                                       email that waits is not lost; and a remote
#                                       that cannot be read could not record the
#                                       send either, so every run would send one.
#
# Only a send that the mail server accepted is recorded, so a refused or failed
# email stays due.

# The one home of the interval and of the days the email covers
.weekly_email_days <- 7L

#' How Often the Weekly Email Is Sent, in Words
#'
#' @return A phrase that follows "this email is", for the email, its help page
#'   and the README.
#' @noRd
weekly_email_rule_text <- function() {
  paste0(
    "sent at most once every ", .weekly_email_days, " days, by the first data update after it is due, ",
    "and covers the ", .weekly_email_days, " days before the day it is sent"
  )
}

#' Is the Weekly Email Due?
#'
#' @param last_sent Day (UTC) of the last weekly email as `"YYYY-MM-DD"`,
#'   `"none"` when none was ever sent. Anything else means that the record could
#'   not be read.
#' @param today Current day (UTC).
#' @return List with `verdict` (`"due"`, `"not_due"` or `"unknown"`) and `reason`.
#' @noRd
weekly_email_due <- function(last_sent = Sys.getenv("WEEKLY_EMAIL_LAST_SENT"),
                             today = as.Date(format(Sys.time(), "%Y-%m-%d", tz = "UTC"))) {
  if (identical(last_sent, "none")) {
    return(list(verdict = "due", reason = "no earlier weekly email is recorded"))
  }
  is_day <- is.character(last_sent) && length(last_sent) == 1L &&
    grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", last_sent)
  last <- if (is_day) as.Date(last_sent, format = "%Y-%m-%d") else as.Date(NA)
  if (is.na(last) || last > today) {
    return(list(
      verdict = "unknown",
      reason = "the day of the last weekly email could not be read, so none was sent; the next live data update tries again"
    ))
  }
  next_day <- last + .weekly_email_days
  list(
    verdict = if (today >= next_day) "due" else "not_due",
    reason = paste0("the last weekly email was sent on ", last, "; the next is due from ", next_day)
  )
}

#' Which Workflow Run Is This?
#'
#' Stored with the result of `email_sent`, so that a result left in the targets
#' cache by an earlier run, or an earlier attempt, is not taken for this one's.
#'
#' @return Run id and attempt, or `"local"` outside GitHub Actions.
#' @noRd
weekly_email_run_id <- function() {
  id <- Sys.getenv("GITHUB_RUN_ID")
  if (nzchar(id)) paste0(id, "-", Sys.getenv("GITHUB_RUN_ATTEMPT", unset = "1")) else "local"
}
