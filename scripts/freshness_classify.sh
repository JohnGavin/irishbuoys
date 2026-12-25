#!/usr/bin/env bash
# Is a timestamp newer than a limit?
#
# Usage: freshness_classify.sh LIMIT_HOURS TIMESTAMP
#   TIMESTAMP is ISO 8601 UTC ("2026-12-25T10:00:00Z", fractional seconds
#   allowed) or an HTTP date ("Wed, 23 Dec 2026 13:09:32 GMT").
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

to_epoch() {
  local s="$1" iso http out
  iso="$(printf '%s' "$s" | sed -E 's/\.[0-9]+Z$/Z/')"
  # GNU date (Linux runners, nix)
  if out="$(date -u -d "$s" +%s 2>/dev/null)"; then printf '%s' "$out"; return 0; fi
  if command -v gdate >/dev/null 2>&1 && out="$(gdate -u -d "$s" +%s 2>/dev/null)"; then printf '%s' "$out"; return 0; fi
  # BSD date (macOS)
  if out="$(date -j -u -f '%Y-%m-%dT%H:%M:%SZ' "$iso" +%s 2>/dev/null)"; then printf '%s' "$out"; return 0; fi
  http="$(printf '%s' "$s" | sed -E 's/ GMT$//')"
  if out="$(date -j -u -f '%a, %d %b %Y %H:%M:%S' "$http" +%s 2>/dev/null)"; then printf '%s' "$out"; return 0; fi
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
