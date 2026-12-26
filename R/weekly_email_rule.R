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
#                                       the next run that works, for all the days
#                                       since the last one (up to a limit)
#   less than 7 days ago                not due
#   the record could not be read        held: nothing is sent, the workflow opens
#                                       an issue, and the next run asks again. An
#                                       email that waits is not lost; and a remote
#                                       that cannot be read could not record the
#                                       send either, so every run would send one.
#
# Only a send that the mail server accepted is recorded, so a refused or failed
# email stays due.
#
# Days covered: an email sent on day L ends with the day before L. The next one, on
# day T, therefore covers L to T - 1, day L included: no day is missed or counted
# twice. That holds only if the day recorded is the day the report was made for, so
# a report made before midnight UTC is not sent after it (weekly_email_covers()).

# The one home of the interval and of the fewest days the email covers
.weekly_email_days <- 7L

# The one home of the most days it covers. Beyond it the email says which days it
# leaves out.
.weekly_email_max_days <- 31L

# Name of the record on the remote; scripts/weekly_email_record.sh has the same
.weekly_email_tag <- "weekly-email-sent"

# Current day in UTC, the time zone of the readings, the schedule and the record
utc_today <- function() as.Date(format(Sys.time(), "%Y-%m-%d", tz = "UTC"))

#' How Often the Weekly Email Is Sent, in Words
#'
#' @return A phrase that follows "this email is", for the email, its help page
#'   and the README.
#' @noRd
weekly_email_rule_text <- function() {
  paste0(
    "sent at most once every ", .weekly_email_days, " days, by the first data update after it is due, ",
    "and covers all days from that of the last one to the day before it is sent (at least ",
    .weekly_email_days, " days, at most ", .weekly_email_max_days, ")"
  )
}

# The recorded day as a Date; NA when it is none, or a day that does not exist or
# is still to come
weekly_email_last_day <- function(last_sent, today) {
  is_day <- is.character(last_sent) && length(last_sent) == 1L &&
    grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", last_sent)
  last <- if (is_day) as.Date(last_sent, format = "%Y-%m-%d") else as.Date(NA)
  if (is.na(last) || last > today) as.Date(NA) else last
}

# Why the record is not usable. The script hands on the names of wrong tags as
# "unknown:<tag> <tag>"; they stay wrong until somebody deletes them. Git allows
# names that a shell or GitHub would run or format, so any other character than the
# plain ones is shown as "?", and only a plain name gets a command.
weekly_email_unknown_reason <- function(last_sent) {
  text <- if (is.character(last_sent) && length(last_sent) == 1L && !is.na(last_sent)) last_sent else ""
  tags <- if (startsWith(text, "unknown:")) {
    strsplit(sub("^unknown:", "", text), " ", fixed = TRUE)[[1]]
  } else if (grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", text)) {
    paste0(.weekly_email_tag, "/", text)
  }
  if (length(tags) == 0L) {
    return("the day of the last weekly email could not be read, so none was sent; the next live data update tries again")
  }
  tags <- gsub("[^A-Za-z0-9._/-]", "?", tags, perl = TRUE, useBytes = TRUE)
  plain <- !grepl("?", tags, fixed = TRUE)
  remedy <- c(
    if (any(plain)) paste0("`git push origin --delete ", paste0("refs/tags/", tags[plain], collapse = " "), "`"),
    if (any(!plain)) {
      paste0("on the repository's tags page delete ", paste0("`", tags[!plain], "`", collapse = ", "),
             " (each ? is a character not shown here)")
    }
  )
  paste0(
    "the record of the last weekly email is wrong, so none was sent: ", paste0("`", tags, "`", collapse = ", "),
    " on the remote does not name a day up to today. No email is sent until it is deleted: ",
    paste(remedy, collapse = ", and "),
    ". If an email was sent, then record its day: scripts/weekly_email_record.sh record YYYY-MM-DD"
  )
}

#' Is the Weekly Email Due?
#'
#' @param last_sent Day (UTC) of the last weekly email as `"YYYY-MM-DD"`,
#'   `"none"` when none was ever sent. Anything else means that the record could
#'   not be read, or is wrong.
#' @param today Current day (UTC).
#' @return List with `verdict` (`"due"`, `"not_due"` or `"unknown"`) and `reason`.
#' @noRd
weekly_email_due <- function(last_sent = Sys.getenv("WEEKLY_EMAIL_LAST_SENT"),
                             today = utc_today()) {
  if (identical(last_sent, "none")) {
    return(list(verdict = "due", reason = "no earlier weekly email is recorded"))
  }
  last <- weekly_email_last_day(last_sent, today)
  if (is.na(last)) {
    return(list(verdict = "unknown", reason = weekly_email_unknown_reason(last_sent)))
  }
  next_day <- last + .weekly_email_days
  list(
    verdict = if (today >= next_day) "due" else "not_due",
    reason = paste0("the last weekly email was sent on ", last, "; the next is due from ", next_day)
  )
}

#' Which Days Does the Weekly Email Cover?
#'
#' From the day of the last email to yesterday, at least `.weekly_email_days` and at
#' most `.weekly_email_max_days` days. The least number of days when no email is
#' recorded, when the record is unknown, and in a dry run.
#'
#' @inheritParams weekly_email_due
#' @return List with `days`, `start`, `end` (first and last day covered) and
#'   `left_out`: `NULL`, or the `start` and `end` of the days since the last email
#'   that are beyond the limit.
#' @noRd
weekly_email_cover <- function(last_sent = if (ib_dry_run()) "none" else Sys.getenv("WEEKLY_EMAIL_LAST_SENT"),
                               today = utc_today()) {
  last <- weekly_email_last_day(last_sent, today)
  since <- if (is.na(last)) .weekly_email_days else as.integer(today - last)
  days <- min(max(since, .weekly_email_days), .weekly_email_max_days)
  start <- today - days
  list(
    days = days, start = start, end = today - 1L,
    left_out = if (since > days) list(start = last, end = start - 1L)
  )
}

# Is `period` (of a summary) exactly the days that an email sent today must cover?
weekly_email_covers <- function(period, today = utc_today()) {
  isTRUE(all.equal(period, weekly_email_cover(today = today)[c("start", "end")]))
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
