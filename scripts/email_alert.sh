#!/usr/bin/env bash
# Report a weekly email that was not sent; clear the report when one is.
# Run by the email-alert job of data-update.yml, in a live run only.
#
# Input (environment): EMAIL_STATUS and EMAIL_REASON, from
# scripts/email_status.R by way of the outputs of update-data, and what
# gh_issue_for_label.sh needs (GH_TOKEN, GITHUB_REPOSITORY).
#
#   sent            close an open issue labelled email-not-sent (opened by the bot)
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

if [ "$status" = "sent" ]; then
  {
    echo "- **What:** the weekly email was sent."
    echo "- **Run:** ${run_url}"
  } >"$body"
  bash "$here/gh_issue_for_label.sh" --resolve "$label" "$body"
  exit 0
fi

case "$status" in
  blocked_stale) what="the weekly email was refused, because the buoy data is too old." ;;
  error) what="the weekly email could not be delivered." ;;
  preview) what="the weekly email was not sent, because no mail credentials were available." ;;
  not_run) what="this run sent no weekly email." ;;
  *) what="it is not known whether the weekly email was sent." ;;
esac

echo "::error title=Weekly email not sent::${what} ${reason}"
{
  echo "- **What:** ${what}"
  echo "- **Reason:** ${reason:-none was recorded (the status is '${status}')}"
  echo "- **Effect:** nobody received this report. The site does not depend on it."
  echo "- **Run:** ${run_url}"
  echo ""
  echo "Opened by the data-update workflow under its own label, ${label}. At most one comment a day; the issue closes itself after the next email that is sent."
} >"$body"
cat "$body" >>"$GITHUB_STEP_SUMMARY"
bash "$here/gh_issue_for_label.sh" "$label" "Weekly email not sent" "$body"
