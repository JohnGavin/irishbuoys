#!/usr/bin/env bash
# Report the result of the page scan; clear the report when the pages are clean.
# Run by the page-scan-alert job of data-update.yml, in a live run only.
#
# Input (environment): SCAN_STATUS, SCAN_DEPLOY and SCAN_REPORT, from
# scripts/scan_pages.R by way of the outputs of update-data, and what
# gh_issue_for_label.sh needs (GH_TOKEN, GITHUB_REPOSITORY).
#
#   pass                close an open issue labelled page-scan (opened by the bot)
#   fail, deploy yes    a ::warning and one issue (one comment a day at most)
#   fail, deploy no     an ::error, the same issue, and exit 1: the site was held back
#   anything else       an ::error, the same issue, and exit 1: the pages were
#                       published without a complete scan. An empty status counts:
#                       the scan never finished.
#
# Exit status: 0 reported and nothing is held back; 1 see above; or a gh failure.

set -euo pipefail

here="$(cd "$(dirname "$0")" && pwd)"
label="page-scan"
status="${SCAN_STATUS:-}"
report="${SCAN_REPORT:-}"
run_url="${GITHUB_SERVER_URL}/${GITHUB_REPOSITORY}/actions/runs/${GITHUB_RUN_ID}"
body="${RUNNER_TEMP}/page_scan_body.md"

if [ "$status" = "pass" ]; then
  {
    echo "- **What:** the page scan found no fault."
    echo "- **Run:** ${run_url}"
  } >"$body"
  bash "$here/gh_issue_for_label.sh" --resolve "$label" "$body"
  exit 0
fi

code=1
if [ "$status" = "fail" ] && [ "${SCAN_DEPLOY:-}" = "no" ]; then
  what="a page that carries the buoy data is broken, so the new site was not published."
  effect="the public site, its data files included, keeps its previous content until this is repaired."
elif [ "$status" = "fail" ]; then
  code=0
  what="the published pages have faults."
  effect="the site was published with the new data; the faults below are on it."
else
  what="the pages could not be checked completely."
  effect="the site was published, because the scan found no broken page; nobody has checked the part named below."
fi

if [ "$code" -eq 0 ]; then
  echo "::warning title=Page scan::${what}"
else
  echo "::error title=Page scan::${what}"
fi
{
  echo "- **What:** ${what}"
  echo "- **Effect:** ${effect}"
  echo "- **Run:** ${run_url}"
  echo ""
  echo "<details>"
  echo "<summary>What the scan found (script: scan_pages.R)</summary>"
  echo ""
  echo '```text'
  printf '%s\n' "${report:-the scan did not finish; see the log of the run}"
  echo '```'
  echo ""
  echo "</details>"
  echo ""
  echo "Opened by the data-update workflow under its own label, ${label}. At most one comment a day; the issue closes itself after the next scan without a fault."
} >"$body"
cat "$body" >>"$GITHUB_STEP_SUMMARY"
bash "$here/gh_issue_for_label.sh" "$label" "Faults on the public pages" "$body"
exit "$code"
