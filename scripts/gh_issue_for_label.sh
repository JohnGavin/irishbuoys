#!/usr/bin/env bash
# Open an issue, comment on the open one, or resolve it, keyed by a LABEL.
#
# Usage:
#   gh_issue_for_label.sh LABEL TITLE BODY_FILE
#       No open issue carries LABEL: create one. One does: add BODY_FILE as a
#       comment, but at most one comment per UTC day (the issue's creation and
#       every earlier comment by the Actions bot count), so a monitor that runs
#       twice a day does not write twice a day.
#   gh_issue_for_label.sh --resolve LABEL MESSAGE_FILE
#       The problem is gone: for each open issue that carries LABEL AND was
#       opened by the Actions bot, comment MESSAGE_FILE and close it. An issue
#       a person opened is left alone (it is reported on stdout).
#
# Each monitor uses its own label, so an open issue of one monitor (for example
# the old ERDDAP freshness issue) cannot silence another. The lookup is by
# label and state only, never by title. Needs GH_TOKEN and GITHUB_REPOSITORY
# (both set in GitHub Actions) and the issues: write permission. The body
# files must not contain a secret. ISSUE_TODAY (YYYY-MM-DD) replaces the clock,
# for tests.
#
# Exit status: 0 done, 2 usage error, anything else is a gh failure (the step
# fails: an alert that could not be raised must not look like success).

set -euo pipefail

# Logins the Actions bot has: `gh` shows "app/github-actions"; the REST API
# says "github-actions[bot]".
bot_jq='def bot: . as $l | ["app/github-actions","github-actions[bot]","github-actions"] | index($l) != null;'

usage() {
  echo "usage: $0 LABEL TITLE BODY_FILE" >&2
  echo "       $0 --resolve LABEL MESSAGE_FILE" >&2
  exit 2
}

mode=raise
if [ "${1:-}" = "--resolve" ]; then
  mode=resolve
  shift
  [ "$#" -eq 2 ] || usage
  label="$1"
  title=""
  body_file="$2"
else
  [ "$#" -eq 3 ] || usage
  label="$1"
  title="$2"
  body_file="$3"
fi
if [ ! -f "$body_file" ]; then
  echo "body file not found: $body_file" >&2
  exit 2
fi

today="${ISSUE_TODAY:-$(date -u +%F)}"

# "number<TAB>author login" of every open issue with the label
open_issues="$(gh issue list --repo "${GITHUB_REPOSITORY}" \
  --label "$label" --state open --json number,author \
  --jq '.[] | [.number, .author.login] | @tsv')"

if [ "$mode" = "resolve" ]; then
  if [ -z "$open_issues" ]; then
    echo "No open issue carries label '${label}': nothing to resolve."
    exit 0
  fi
  while IFS=$'\t' read -r number author; do
    [ -n "$number" ] || continue
    case "$author" in
      app/github-actions | github-actions[bot] | github-actions)
        echo "Resolving #${number} (label '${label}', opened by ${author})."
        gh issue comment "$number" --repo "${GITHUB_REPOSITORY}" --body-file "$body_file"
        gh issue close "$number" --repo "${GITHUB_REPOSITORY}" --reason completed
        ;;
      *)
        echo "Leaving #${number} open: label '${label}' but opened by '${author}', not by the workflow."
        ;;
    esac
  done <<<"$open_issues"
  exit 0
fi

existing="$(printf '%s\n' "$open_issues" | head -n 1 | cut -f 1)"

if [ -n "$existing" ]; then
  # Has the bot already written on this issue today (UTC)? Opening it counts.
  wrote_today="$(gh issue view "$existing" --repo "${GITHUB_REPOSITORY}" \
    --json comments,createdAt,author \
    --jq "${bot_jq} [ (select(.author.login | bot) | .createdAt), (.comments[] | select(.author.login | bot) | .createdAt) ] | map(.[0:10]) | any(. == \"${today}\")")"
  if [ "$wrote_today" = "true" ]; then
    echo "Open issue #${existing} carries label '${label}' and the workflow already wrote on it today (${today}): no second comment."
    exit 0
  fi
  echo "Open issue #${existing} carries label '${label}': commenting."
  gh issue comment "$existing" --repo "${GITHUB_REPOSITORY}" --body-file "$body_file"
else
  # the label must exist before an issue can carry it; an existing label is fine
  gh label create "$label" --repo "${GITHUB_REPOSITORY}" \
    --description "Opened by an automated monitor" --color BFD4F2 2>/dev/null || true
  echo "No open issue carries label '${label}': creating one."
  gh issue create --repo "${GITHUB_REPOSITORY}" \
    --title "$title" --label "${label},bug" --body-file "$body_file"
fi
