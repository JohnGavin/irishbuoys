#!/usr/bin/env bash
# The newest timestamp a source's reply holds.
#
# Usage: freshness_stamp.sh SOURCE BODY_FILE
#   SOURCE  live-api      latest.json: the newest observation time
#           live-parquet  status.json: data.parquet_newest, the newest time INSIDE
#                         the published Parquet (its HTTP Last-Modified is the
#                         deploy time, which moves without the data moving)
#           hf            the Hugging Face file listing: the date of the last
#                         commit that touched buoy_data.parquet (not the repo's
#                         lastModified, which any commit moves)
#           erddap        the CSV reply of the ERDDAP "newest time" query
#           website       a page: the latest last day of a period it states
#                         ("2019-01-21 to 2026-12-26"), at 00:00
#
# Prints the timestamp and exits 0; prints nothing and exits 3 when none could
# be read (missing or empty file, not the expected shape, field absent or
# null). Exit 2: usage error. "Not read" is never a date, so a caller cannot
# mistake it for a fresh one. Needs jq (present on GitHub-hosted runners).

set -u

source_name="${1:-}"
body="${2:-}"
if [ "$#" -ne 2 ]; then
  echo "usage: $0 SOURCE BODY_FILE" >&2
  exit 2
fi

case "$source_name" in
  live-api | live-parquet | hf | erddap | website) ;;
  *)
    echo "unknown source: $source_name" >&2
    exit 2
    ;;
esac

if [ ! -s "$body" ]; then
  exit 3
fi

stamp=""
if [ "$source_name" = "erddap" ]; then
  # header line "time", units line "UTC", then the value; an HTML error page or
  # a header-only reply has no line that looks like a time
  candidate="$(tail -n 1 "$body" | tr -d '"\r')"
  if [[ "$candidate" =~ ^[0-9]{4}-[0-9]{2}-[0-9]{2}T ]]; then
    stamp="$candidate"
  fi
elif [ "$source_name" = "website" ]; then
  day='[0-9]{4}-[0-9]{2}-[0-9]{2}'
  last="$(LC_ALL=C grep -aoE "${day} to ${day}" "$body" | sed 's/^.* to //' | sort | tail -n 1)"
  [ -z "$last" ] || stamp="${last}T00:00:00Z"
else
  if ! command -v jq >/dev/null 2>&1; then
    echo "jq is not installed" >&2
    exit 3
  fi
  case "$source_name" in
    live-api)
      filter='[.data.observations[]?.time | select(. != null)] | max // empty' ;;
    live-parquet)
      filter='.data.parquet_newest // empty' ;;
    hf)
      filter='[.[]? | select(.path == "buoy_data.parquet") | .lastCommit.date | select(. != null)] | max // empty' ;;
  esac
  stamp="$(jq -r "$filter" "$body" 2>/dev/null)" || stamp=""
fi

if [ -z "$stamp" ] || [ "$stamp" = "null" ]; then
  exit 3
fi
printf '%s\n' "$stamp"
