#!/usr/bin/env bash
# The record of the weekly email: one git tag on the remote per email that was
# sent, weekly-email-sent/YYYY-MM-DD (UTC day). Run by data-update.yml in a live
# run only. The rule that uses it is in R/weekly_email_rule.R.
#
# Usage:
#   weekly_email_record.sh read
#       Writes last_sent=YYYY-MM-DD (the newest tag), last_sent=none (the remote
#       answered and has no such tag), last_sent=unknown (no answer after 3 tries)
#       or last_sent=unknown:TAG [TAG ...] (tags that do not name a day up to
#       today; R/weekly_email_rule.R puts them and the remedy in the issue; a
#       character other than A-Z a-z 0-9 . _ / - is written as "?").
#       Exit status: 0 known, 3 unknown.
#   weekly_email_record.sh record YYYY-MM-DD
#       Adds the tag. Writes recorded=true or recorded=false. A tag that is
#       already there counts as recorded.
#       Exit status: 0 recorded, 1 not recorded.
#   Exit status 2: usage error, also for a day that does not exist or is still to
#   come (UTC): such a tag would hold back every later email.
#
# Results go to stdout and, in GitHub Actions, to $GITHUB_OUTPUT.
#
# Why a tag: the remote is asked at the time of the run, while the checkout holds
# the commit the run was started for, which can be older than the last email. A
# tag needs no commit on main, cannot conflict with one, and needs no permission
# beyond the contents: write that the commit step of the job has. Each tag points
# at an empty commit of its own, so it carries no file of the repository.
#
# By hand: `record DATE` marks an email as sent; deleting the newest tag on the
# remote makes the email due again at the next live run.

set -uo pipefail
export GIT_TERMINAL_PROMPT=0
export LC_ALL=C # so that A-Z means these letters only

prefix="weekly-email-sent"
remote="origin"
wait="${WEEKLY_EMAIL_RETRY_WAIT:-10}" # seconds between tries
day_pattern='^[0-9]{4}-[0-9]{2}-[0-9]{2}$'

# Is $1 a day of the calendar, and not after today (UTC)? In plain bash, because
# the date command differs between systems.
is_past_day() {
  [[ "$1" =~ $day_pattern ]] || return 1
  local y=$((10#${1:0:4})) m=$((10#${1:5:2})) d=$((10#${1:8:2})) last
  case "$m" in
    1 | 3 | 5 | 7 | 8 | 10 | 12) last=31 ;;
    4 | 6 | 9 | 11) last=30 ;;
    2) last=$((y % 4 == 0 && (y % 100 != 0 || y % 400 == 0) ? 29 : 28)) ;;
    *) return 1 ;;
  esac
  [ "$d" -ge 1 ] && [ "$d" -le "$last" ] && [[ ! "$1" > "$(date -u +%F)" ]]
}

usage() {
  echo "usage: $0 read | record YYYY-MM-DD" >&2
  exit 2
}

emit() {
  echo "$1"
  if [ -n "${GITHUB_OUTPUT:-}" ]; then
    echo "$1" >>"$GITHUB_OUTPUT"
  fi
}

# Full names of the tags, one per line. Non-zero when the remote did not answer,
# which is not the same as an empty list. Git matches the pattern at the end of a
# name too, so x/refs/tags/PREFIX/DAY is listed; read_last() finds it wrong.
recorded_tags() {
  local refs
  refs="$(git ls-remote --refs --tags "$remote" "refs/tags/${prefix}/*")" || return 1
  [ -z "$refs" ] || printf '%s\n' "$refs" | cut -f 2 | sed -e 's|^refs/tags/||'
}

read_last() {
  local try tags tag bad="" plain="" odd="" remedy
  for try in 1 2 3; do
    if tags="$(recorded_tags)"; then
      if [ -z "$tags" ]; then
        emit "last_sent=none"
        return 0
      fi
      while IFS= read -r tag; do
        if [[ "$tag" == "$prefix"/* ]] && is_past_day "${tag#"$prefix"/}"; then
          continue
        fi
        # Git allows names that a shell, the log or GitHub would run or format
        tag="${tag//[^A-Za-z0-9._\/-]/?}"
        bad="${bad}${bad:+ }${tag}"
        case "$tag" in
          *\?*) odd="${odd}${odd:+ }${tag}" ;;
          *) plain="${plain} refs/tags/${tag}" ;;
        esac
      done <<<"$tags"
      if [ -n "$bad" ]; then
        remedy="${plain:+git push origin --delete${plain}}"
        if [ -n "$odd" ]; then
          remedy="${remedy}${remedy:+, and }on the repository's tags page delete ${odd}"
        fi
        echo "::warning title=Weekly email record::not a day up to today: ${bad}. Every email is held back until this is deleted: ${remedy}"
        emit "last_sent=unknown:${bad}"
        return 3
      fi
      tag="$(printf '%s\n' "$tags" | sort | tail -n 1)"
      emit "last_sent=${tag#"$prefix"/}"
      return 0
    fi
    echo "try ${try}: the remote did not answer"
    [ "$try" -eq 3 ] || sleep "$wait"
  done
  echo "::warning title=Weekly email record::the remote did not answer, so the day of the last email is not known"
  emit "last_sent=unknown"
  return 3
}

record_day() {
  local day="$1" try tags tree commit
  for try in 1 2 3; do
    if tags="$(recorded_tags)" && printf '%s\n' "$tags" | grep -Fxq "${prefix}/${day}"; then
      emit "recorded=true"
      return 0
    fi
    if tree="$(git mktree </dev/null)" &&
      commit="$(git -c user.name="GitHub Action" -c user.email="action@github.com" \
        commit-tree "$tree" -m "Weekly email sent on ${day}")" &&
      git push --quiet "$remote" "${commit}:refs/tags/${prefix}/${day}"; then
      emit "recorded=true"
      return 0
    fi
    echo "try ${try}: the tag ${prefix}/${day} could not be pushed"
    [ "$try" -eq 3 ] || sleep "$wait"
  done
  echo "::error title=Weekly email not recorded::the email of ${day} was sent, but the tag ${prefix}/${day} could not be pushed; the next live run would send another"
  emit "recorded=false"
  return 1
}

case "${1:-}" in
  read)
    [ "$#" -eq 1 ] || usage
    read_last
    ;;
  record)
    [ "$#" -eq 2 ] || usage
    if ! is_past_day "$2"; then
      echo "not a day up to today (UTC): $2" >&2
      usage
    fi
    record_day "$2"
    ;;
  *) usage ;;
esac
