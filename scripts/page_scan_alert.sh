#!/usr/bin/env bash
# Report the result of the page scan; clear the reports that no longer hold.
# Run by the page-scan-alert job of data-update.yml, in a live run only.
#
# Input (environment), from the outputs of update-data:
#   SCAN_STATUS, SCAN_DEPLOY, SCAN_OLDER, SCAN_UNCHECKED, SCAN_REPORT
#                   see scripts/scan_pages.R. The report is cut off after 40 lines:
#                   it is shown, and nothing is decided from it.
#   SCAN_OUTCOME    how the scan step ended (success, failure, skipped, ...)
#   UPDATE_RESULT   how the update-data job ended; the site is published only
#                   after "success"
# and what gh_issue_for_label.sh needs (GH_TOKEN, GITHUB_REPOSITORY).
#
# Each outcome has a label of its own: gh_issue_for_label.sh writes at most once a
# day per label, so with one label a serious outcome after a minor one on the same
# day would say nothing.
#   outcome                          label                  exit
#   pass                             none, all four closed  0
#   fail, published                  page-scan              0
#   fail, an older page is shown     page-older-version     1
#   fail, site held back             site-held-back         1
#   undecided, or never finished     page-scan-unfinished   1
#   published with faults or an      page-scan-unfinished   1
#   older page, and something was    beside the label above
#   not checked
#   the scan was never reached       none (an earlier step  0
#                                    failed: update-data is red)
# An outcome also closes the reports it proves wrong: a published site is not held
# back. When update-data did not succeed nothing was published, so nothing is closed.
#
# Exit status: see the table; 1 also for a gh failure.

set -euo pipefail

here="$(cd "$(dirname "$0")" && pwd)"
status="${SCAN_STATUS:-}"
deploy="${SCAN_DEPLOY:-}"
older="${SCAN_OLDER:-}"
outcome="${SCAN_OUTCOME:-}"
result="${UPDATE_RESULT:-success}"
report="${SCAN_REPORT:-}"
unchecked="${SCAN_UNCHECKED:-}"
run_url="${GITHUB_SERVER_URL}/${GITHUB_REPOSITORY}/actions/runs/${GITHUB_RUN_ID}"
body="${RUNNER_TEMP}/page_scan_body.md"
gone="${RUNNER_TEMP}/page_scan_gone.md"

resolve() { # LABEL... : close the bot's issues under these labels
  [ "$result" = "success" ] || return 0
  {
    echo "- **What:** this no longer holds after the latest page scan."
    echo "- **Run:** ${run_url}"
  } >"$gone"
  for l in "$@"; do
    bash "$here/gh_issue_for_label.sh" --resolve "$l" "$gone"
  done
}

if [ "$outcome" = "skipped" ]; then
  echo "::notice title=Page scan::the scan was not reached: an earlier step of update-data failed."
  exit 0
fi

if [ "$status" = "pass" ]; then
  resolve page-scan page-older-version site-held-back page-scan-unfinished
  exit 0
fi

code=1
closes=()
unchecked_what="the pages could not be checked completely."
unchecked_effect="the site was published, so that the data does not wait; nobody knows whether the parts named below as NOT CHECKED are in order."
if [ "$status" = "fail" ] && [ "$deploy" = "no" ]; then
  label="site-held-back"
  title="The site was not published: a page is broken"
  what="a page that carries the buoy data is broken and no good copy could be put in its place, so the new site was not published."
  effect="the public site, its data files included, keeps its previous content until this is repaired."
elif [ "$status" = "fail" ] && [ -n "$older" ]; then
  label="page-older-version"
  title="An older version of a page is shown"
  what="a page that carries the buoy data is broken; its last good copy is shown in its place."
  effect="the new data files and the other pages were published. Shown in an older version: ${older}. The page says so at its top."
  closes=(site-held-back)
elif [ "$status" = "fail" ]; then
  code=0
  label="page-scan"
  title="Faults on the public pages"
  what="the published pages have faults."
  effect="the site was published with the new data; the faults below are on it."
  closes=(site-held-back page-older-version)
  [ "$unchecked" != "no" ] || closes+=(page-scan-unfinished)
else
  label="page-scan-unfinished"
  title="The public pages could not be checked"
  if [ "$status" = "undecided" ]; then
    what="$unchecked_what"
    effect="$unchecked_effect"
  else
    what="the page scan did not finish (the step ended with: ${outcome:-no result})."
    effect="the site was published, so that the data does not wait; nobody knows whether its pages are in order."
  fi
fi

raise() { # LABEL TITLE WHAT EFFECT : open the issue of this label, or comment on it
  local effect="$4"
  if [ "$result" != "success" ]; then
    effect="nothing was published by this run, because its update-data job ended with: ${result}. The public site, its data files included, keeps its previous content."
  fi
  {
    echo "- **What:** $3"
    echo "- **Effect:** ${effect}"
    echo "- **Run:** ${run_url}"
    echo ""
    echo "<details>"
    echo "<summary>What the scan found (script: scan_pages.R)</summary>"
    echo ""
    echo '```text'
    printf '%s\n' "${report:-nothing was recorded; see the log of the run}"
    echo '```'
    echo ""
    echo "</details>"
    echo ""
    echo "Opened by the data-update workflow under its own label, $1. At most one comment a day; the issue closes itself when a later scan shows that it no longer holds."
  } >"$body"
  cat "$body" >>"$GITHUB_STEP_SUMMARY"
  bash "$here/gh_issue_for_label.sh" "$1" "$2" "$body"
}

# The more serious issue first: a gh failure stops the script. A site that was held
# back has one issue: nobody sees its pages, and the report names what was not checked.
if [ "$status" = "fail" ] && [ "$deploy" != "no" ] && [ "$unchecked" != "no" ]; then
  code=1
  echo "::error title=Page scan::${unchecked_what}"
  raise page-scan-unfinished "The public pages could not be checked" "$unchecked_what" "$unchecked_effect"
fi
if [ "$code" -eq 0 ]; then
  echo "::warning title=Page scan::${what}"
else
  echo "::error title=Page scan::${what}"
fi
raise "$label" "$title" "$what" "$effect"
[ "${#closes[@]}" -eq 0 ] || resolve "${closes[@]}"
exit "$code"
