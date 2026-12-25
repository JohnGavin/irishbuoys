#!/usr/bin/env bash
# Open an issue, or comment on the open one, keyed by a LABEL.
#
# Usage: gh_issue_for_label.sh LABEL TITLE BODY_FILE
#
# Each monitor uses its own label, so an open issue of one monitor (for example
# the ERDDAP freshness issue) cannot silence another (the Hugging Face copy or
# the live API). The lookup is by label and state only, never by title.
# Needs GH_TOKEN and GITHUB_REPOSITORY (both set in GitHub Actions) and the
# issues: write permission. BODY_FILE must not contain a secret.
#
# Exit status: 0 done, 2 usage error, anything else is a gh failure (the step
# fails: an alert that could not be raised must not look like success).

set -euo pipefail

if [ "$#" -ne 3 ]; then
  echo "usage: $0 LABEL TITLE BODY_FILE" >&2
  exit 2
fi
label="$1"
title="$2"
body_file="$3"
if [ ! -f "$body_file" ]; then
  echo "body file not found: $body_file" >&2
  exit 2
fi

existing="$(gh issue list --repo "${GITHUB_REPOSITORY}" \
  --label "$label" --state open --json number --jq '.[0].number // empty')"

if [ -n "$existing" ]; then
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
