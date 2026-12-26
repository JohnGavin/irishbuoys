#!/usr/bin/env bash
# One freshness decision for one source, end to end (data-freshness-check.yml
# and website-freshness-check.yml only fetch the reply and call this).
#
# Usage: freshness_monitor.sh SOURCE BODY_FILE
#   SOURCE     erddap | live-api | live-parquet | hf | website
#   BODY_FILE  the reply fetched from the source (may be missing or empty: that
#              is "could not check")
# Environment: URL (the address, for the issue text), ISSUE_SCRIPT (default
# gh_issue_for_label.sh next to this file), RUNNER_TEMP, FRESHNESS_NOW (tests).
#
# Reads the newest timestamp (freshness_stamp.sh), classifies it against the
# source's limit (freshness_classify.sh), and then
#   fresh (0)    resolves this source's stale and could-not-check issues
#   stale (1)    raises "stale-SOURCE", resolves "check-failed-SOURCE"
#   unknown (3)  raises "check-failed-SOURCE"; a reply that cannot be read is
#                never reported as fresh or as stale
# Every source has its own two labels, so an open issue of one source (or the
# old ERDDAP issue #104, label data-freshness) cannot silence another. The stale
# label of the website is "website-stale", which it had before it used this script.
#
# Exit status: 0 fresh, 1 stale, 3 could not check, 2 usage error, 4 an issue
# call failed (the alert could not be raised or resolved).
#
# Limits, in hours of age (the one home; the tests pin them by behaviour):
#   data-update.yml runs on the odd days of the month (cron '0 6 */2 * *'), so
#   the gap between runs is 2 days, or 1 day across a month end (31st to 1st,
#   and 29th to 1st in a leap February); it is never 3 days. The newest ERDDAP
#   observation is about 10 h behind the run, and the run takes up to 2 h, so
#   an observation is about 11.5 h old when the site is deployed.
#   live-api, live-parquet (age of the newest observation): worst healthy case
#     48 + 11.5 = 59.5 h just before the next deploy, about 62 h allowing for
#     a late start. Limit 72 h: 10 h of margin for ERDDAP lag, and it fires at
#     the first check about 12 h after a missed run.
#   hf (age of the Parquet's last commit, which is the push time and moves only
#     when the file changes): worst healthy case about 50 h. Limit 72 h, the
#     same as the others. Content is not checked for Hugging Face: that needs
#     the 7 MB Parquet downloaded and read (no Parquet reader on the runner),
#     and the file's own last-commit date is the cheap proxy. A push of an old
#     file would look fresh; the pre-upload check in data-update.yml covers the
#     content that is pushed.
#   erddap (age of the newest observation at the source): about 10 h of lag
#     plus a day of slack: 24 h.
#   website (age of the last day in the period the dashboard states): a day has
#     no time, so it counts from 00:00 and looks up to 24 h older than its newest
#     reading: 72 + 24 = 96 h. (The former limit of 48 h was passed before every
#     second update, also when all was well.)

set -u

if [ "$#" -ne 2 ]; then
  echo "usage: $0 SOURCE BODY_FILE" >&2
  exit 2
fi
source_name="$1"
body="$2"
here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
issue_script="${ISSUE_SCRIPT:-$here/gh_issue_for_label.sh}"
url="${URL:-}"

case "$source_name" in
  erddap)
    limit=24
    what="newest ERDDAP observation"
    stale_title="Stale ERDDAP data"
    failed_title="ERDDAP server unreachable" ;;
  live-api)
    limit=72
    what="live latest.json (newest observation)"
    stale_title="Stale: live latest.json"
    failed_title="Could not check: live latest.json" ;;
  live-parquet)
    limit=72
    what="live Parquet download (newest observation inside the file, from status.json)"
    stale_title="Stale: live Parquet"
    failed_title="Could not check: live Parquet" ;;
  hf)
    limit=72
    what="Hugging Face copy (last commit of buoy_data.parquet)"
    stale_title="Stale: Hugging Face copy"
    failed_title="Could not check: Hugging Face copy" ;;
  website)
    limit=96
    what="published dashboard (last day of the period it states)"
    stale_title="Website dashboard data is stale"
    failed_title="Website dashboard unreachable or without a stated period" ;;
  *)
    echo "unknown source: $source_name" >&2
    exit 2 ;;
esac
stale_label="stale-${source_name}"
failed_label="check-failed-${source_name}"
monitor="data-freshness-check"
if [ "$source_name" = "website" ]; then
  stale_label="website-stale"
  monitor="website-freshness-check"
fi

tmp="$(mktemp -d "${RUNNER_TEMP:-${TMPDIR:-/tmp}}/freshness.XXXXXX")"
trap 'rm -rf "$tmp"' EXIT

stamp="$(bash "$here/freshness_stamp.sh" "$source_name" "$body")" || stamp=""
result="$(bash "$here/freshness_classify.sh" "$limit" "$stamp")"
code=$?
echo "${source_name}: ${result} (exit ${code})"

issue_failed=0
raise() { # LABEL TITLE BODY_FILE
  bash "$issue_script" "$1" "$2" "$3" || {
    echo "::error title=Issue not raised::could not open or update an issue with label $1"
    issue_failed=1
  }
}
resolve() { # LABEL MESSAGE_FILE
  bash "$issue_script" --resolve "$1" "$2" || {
    echo "::error title=Issue not resolved::could not resolve the issue with label $1"
    issue_failed=1
  }
}

case "$code" in
  0)
    {
      echo "- **What:** the ${what} is fresh again."
      echo "- **Result:** ${result}"
      [ -z "$url" ] || echo "- **Source:** ${url}"
      echo ""
      echo "Closed by ${monitor}, which opened this issue under label ${stale_label} or ${failed_label}."
    } >"$tmp/fresh.md"
    resolve "$stale_label" "$tmp/fresh.md"
    resolve "$failed_label" "$tmp/fresh.md"
    ;;
  1)
    {
      echo "- **What:** the ${what} is older than its limit of ${limit} h."
      echo "- **Result:** ${result}"
      [ -z "$url" ] || echo "- **Source:** ${url}"
      echo ""
      echo "Opened by ${monitor} under its own label, ${stale_label}, so another open issue cannot hide it. Check the latest data-update runs. At most one comment a day is added; the issue closes itself when the source is fresh again."
    } >"$tmp/stale.md"
    raise "$stale_label" "$stale_title" "$tmp/stale.md"
    {
      echo "- **What:** the ${what} could be read again."
      echo "- **Result:** ${result}"
    } >"$tmp/readable.md"
    resolve "$failed_label" "$tmp/readable.md"
    echo "::error title=Stale ${source_name}::${result}"
    ;;
  3)
    {
      echo "- **What:** the freshness of the ${what} could not be checked."
      echo "- **Result:** ${result}"
      [ -z "$url" ] || echo "- **Source:** ${url}"
      echo ""
      echo "This is not a statement that the copy is stale or fresh. Opened by ${monitor} under label ${failed_label}. At most one comment a day is added; the issue closes itself when the check works again."
    } >"$tmp/failed.md"
    raise "$failed_label" "$failed_title" "$tmp/failed.md"
    echo "::error title=Could not check ${source_name}::${result}"
    ;;
  *)
    echo "::error title=Freshness check error::unexpected exit ${code}"
    exit "$code"
    ;;
esac

if [ "$issue_failed" -ne 0 ]; then
  exit 4
fi
exit "$code"
