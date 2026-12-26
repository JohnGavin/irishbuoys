#!/usr/bin/env bash
# Report a weekly email that was not sent; clear the report when one is.
# Run by the email-alert job of data-update.yml, in a live run only.
#
# Input (environment): EMAIL_STATUS and EMAIL_REASON from
# scripts/email_status.R, EMAIL_RECORDED from scripts/weekly_email_record.sh, all
# by way of the outputs of update-data; UPDATE_RESULT, the result of that job, and
# PIPELINE_REACHED, "true" once it got to the pipeline; and what
# gh_issue_for_label.sh needs (GH_TOKEN, GITHUB_REPOSITORY).
#
#   cancelled before the pipeline (replaced while it waited, or by a person)
#                   a notice only: no email was tried, and one that is due stays due.
#   sent            and recorded: close an open issue labelled email-not-sent
#                   (opened by the bot). Not recorded: report it, because the next
#                   run would send a second email.
#   not_due         a notice. No issue is opened or closed: an email that failed
#                   earlier is still due, so this status cannot follow it.
#   anything else   an ::error annotation, and one issue (one comment a day at
#                   most). An empty status counts: the step that reads it never ran.
#
# Exit status: 0 done; anything else is a gh failure.

set -euo pipefail

here="$(cd "$(dirname "$0")" && pwd)"
label="email-not-sent"
status="${EMAIL_STATUS:-}"
reason="${EMAIL_REASON:-}"
run_url="${GITHUB_SERVER_URL}/${GITHUB_REPOSITORY}/actions/runs/${GITHUB_RUN_ID}"
body="${RUNNER_TEMP}/email_body.md"

if [ "${UPDATE_RESULT:-}" = "cancelled" ] && [ -z "${PIPELINE_REACHED:-}" ]; then
  echo "::notice title=Weekly email::the data update was cancelled before it reached the pipeline, so no email was tried; one that is due stays due"
  echo "Weekly email: the data update was cancelled before it reached the pipeline." >>"$GITHUB_STEP_SUMMARY"
  exit 0
fi

if [ "$status" = "not_due" ]; then
  echo "::notice title=Weekly email::not due in this run: ${reason}"
  echo "Weekly email: not due in this run (${reason})." >>"$GITHUB_STEP_SUMMARY"
  exit 0
fi

if [ "$status" = "sent" ] && [ "${EMAIL_RECORDED:-}" = "true" ]; then
  {
    echo "- **What:** the weekly email was sent."
    echo "- **Run:** ${run_url}"
  } >"$body"
  bash "$here/gh_issue_for_label.sh" --resolve "$label" "$body"
  exit 0
fi

title="Weekly email not sent"
effect="nobody received this report. It stays due: the next live data update tries again. The site does not depend on it."
case "$status" in
  sent)
    title="Weekly email sent but not recorded"
    what="the weekly email was sent, but its day could not be recorded."
    reason="the tag that records it could not be pushed, or the step ran out of time; the log of the step has the error"
    effect="the next live data update may send a second email for the same week. To stop it, run scripts/weekly_email_record.sh record with the day of this run."
    ;;
  held_unknown)
    what="the weekly email was held back, because it is not known when the last one was sent."
    effect="nobody received this report. None is sent until the day of the last one can be read; a wrong tag has to be deleted first. The site does not depend on it."
    ;;
  held_period) what="the weekly email was held back, because its report was made for other days." ;;
  blocked_stale) what="the weekly email was refused, because the buoy data is too old." ;;
  error) what="the weekly email could not be delivered." ;;
  preview) what="the weekly email was not sent, because no mail credentials were available." ;;
  not_run) what="this run sent no weekly email." ;;
  *)
    what="it is not known whether the weekly email was sent."
    effect="none is recorded for this run, so the next live data update sends one if it is due, which can be a second one."
    ;;
esac

echo "::error title=${title}::${what} ${reason//\`/}"
{
  echo "- **What:** ${what}"
  echo "- **Reason:** ${reason:-none was recorded (the status is '${status}')}"
  echo "- **Effect:** ${effect}"
  echo "- **Run:** ${run_url}"
  echo ""
  echo "Opened by the data-update workflow under its own label, ${label}. At most one comment a day; the issue closes itself after the next email that is sent."
} >"$body"
cat "$body" >>"$GITHUB_STEP_SUMMARY"
bash "$here/gh_issue_for_label.sh" "$label" "$title" "$body"
