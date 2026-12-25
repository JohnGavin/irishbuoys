#!/usr/bin/env bash
# Is a timestamp newer than a limit?
#
# Usage: freshness_classify.sh LIMIT_HOURS TIMESTAMP
#   TIMESTAMP is ISO 8601 UTC ("2026-12-25T10:00:00Z"; the Z, a fraction and
#   a space instead of the T are all optional) or an HTTP date
#   ("Wed, 23 Dec 2026 13:09:32 GMT"). Anything else is "could not decide".
#
# Prints one line starting "fresh", "stale" or "unknown" and exits
#   0 fresh (age <= limit), 1 stale (age > limit),
#   2 usage error (bad limit),
#   3 could not decide (empty, "null", unparseable, or in the future).
# "Could not decide" is never reported as fresh. FRESHNESS_NOW (epoch seconds)
# replaces the clock, for tests.

set -u

limit="${1:-}"
stamp="${2:-}"
if ! [[ "$limit" =~ ^[0-9]+$ ]]; then
  echo "usage: $0 LIMIT_HOURS TIMESTAMP (LIMIT_HOURS must be a whole number)" >&2
  exit 2
fi

stamp="${stamp#"${stamp%%[![:space:]]*}"}"
if [ -z "$stamp" ] || [ "$stamp" = "null" ]; then
  echo "unknown: no timestamp"
  exit 3
fi

# Epoch seconds of a timestamp, or failure. Only two shapes are accepted, so a
# word that GNU date would take ("yesterday", "now") is "could not decide":
#   ISO 8601 UTC, with or without a trailing Z or fractional seconds, with a T
#   or a space between date and time ("2026-12-25T10:00:00", "2026-12-25 10:00",
#   "2026-12-25T10:00:00.000Z"); the JSON writer in this package omits the Z.
#   An HTTP date ("Wed, 23 Dec 2026 13:09:32 GMT").
# Works with GNU date (Linux, Nix) and BSD date (macOS system tools).
to_epoch() {
  local s="$1" iso out
  local iso_re='^([0-9]{4}-[0-9]{2}-[0-9]{2})[T ]([0-9]{2}:[0-9]{2})(:[0-9]{2})?(\.[0-9]+)?(Z|\+00:?00)?$'
  local http_re='^[A-Za-z]{3}, [0-9]{2} [A-Za-z]{3} [0-9]{4} [0-9]{2}:[0-9]{2}:[0-9]{2} GMT$'
  if [[ "$s" =~ $iso_re ]]; then
    iso="${BASH_REMATCH[1]}T${BASH_REMATCH[2]}${BASH_REMATCH[3]:-:00}"
    if out="$(date -u -d "${iso}Z" +%s 2>/dev/null)"; then printf '%s' "$out"; return 0; fi
    if command -v gdate >/dev/null 2>&1 && out="$(gdate -u -d "${iso}Z" +%s 2>/dev/null)"; then printf '%s' "$out"; return 0; fi
    if out="$(date -j -u -f '%Y-%m-%dT%H:%M:%S' "$iso" +%s 2>/dev/null)"; then printf '%s' "$out"; return 0; fi
    return 1
  fi
  if [[ "$s" =~ $http_re ]]; then
    if out="$(date -u -d "$s" +%s 2>/dev/null)"; then printf '%s' "$out"; return 0; fi
    if command -v gdate >/dev/null 2>&1 && out="$(gdate -u -d "$s" +%s 2>/dev/null)"; then printf '%s' "$out"; return 0; fi
    if out="$(date -j -u -f '%a, %d %b %Y %H:%M:%S' "${s% GMT}" +%s 2>/dev/null)"; then printf '%s' "$out"; return 0; fi
  fi
  return 1
}

if ! then_epoch="$(to_epoch "$stamp")" || ! [[ "$then_epoch" =~ ^[0-9]+$ ]]; then
  echo "unknown: cannot read timestamp '$stamp'"
  exit 3
fi

now_epoch="${FRESHNESS_NOW:-$(date -u +%s)}"
if [ "$then_epoch" -gt "$((now_epoch + 3600))" ]; then
  echo "unknown: timestamp '$stamp' is in the future"
  exit 3
fi

age_hours=$(( (now_epoch - then_epoch) / 3600 ))
[ "$age_hours" -lt 0 ] && age_hours=0
if [ "$age_hours" -gt "$limit" ]; then
  echo "stale: ${age_hours}h old, limit ${limit}h (timestamp $stamp)"
  exit 1
fi
echo "fresh: ${age_hours}h old, limit ${limit}h (timestamp $stamp)"
exit 0
