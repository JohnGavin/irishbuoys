#!/usr/bin/env bash
# Is ERDDAP reachable? Probe it with a bounded retry and, when it is not, say WHY.
#
# Usage: erddap_probe.sh            (used by the probe-erddap job of data-update.yml)
# Environment (all optional):
#   ERDDAP_URL              the query to send (default: the newest-time query)
#   PROBE_ATTEMPTS          attempts (default 3)
#   PROBE_BACKOFF_STEP      seconds slept after attempt n is n times this (default 30)
#   PROBE_MAX_TIME          curl --max-time per attempt (default 60)
#   PROBE_CONNECT_TIMEOUT   curl --connect-timeout per attempt (default 30)
#   GITHUB_OUTPUT, GITHUB_STEP_SUMMARY   the Actions files, when set
#
# Writes to GITHUB_OUTPUT: erddap_up (true|false), reason (a short code),
# probe_report (one safe line with every attempt). Always exits 0: the jobs
# after it act on erddap_up (update-data is skipped when false, and an issue is
# raised), so a failed probe is reported, not hidden and not a crash.
#
# A reason is one of: timeout_before_connect (no connection within the time:
# the server or the network did not answer), timeout_after_connect (connected,
# then the reply did not finish: the server is slow or stuck), dns_failure,
# connection_refused, tls_error, empty_reply, receive_failure, send_failure,
# http_NNN (the server answered with that status), curl_exit_N.

set -u

url="${ERDDAP_URL:-https://erddap.marine.ie/erddap/tabledap/IWBNetwork.csv?time&orderByMax(%22time%22)}"
attempts="${PROBE_ATTEMPTS:-3}"
step="${PROBE_BACKOFF_STEP:-30}"
max_time="${PROBE_MAX_TIME:-60}"
connect_timeout="${PROBE_CONNECT_TIMEOUT:-30}"
out="${GITHUB_OUTPUT:-/dev/null}"
summary="${GITHUB_STEP_SUMMARY:-/dev/null}"

# why LAST_CURL_EXIT HTTP_CODE CONNECT_TIME -> a reason code, or "ok"
why() {
  local ce="$1" http="$2" conn="$3"
  if [ "$ce" -eq 0 ]; then
    case "$http" in
      2?? | 3??) echo ok ;;
      *) echo "http_${http}" ;;
    esac
    return
  fi
  case "$ce" in
    6) echo dns_failure ;;
    7) echo connection_refused ;;
    28)
      if awk -v c="$conn" 'BEGIN { exit !(c + 0 == 0) }'; then
        echo timeout_before_connect
      else
        echo timeout_after_connect
      fi ;;
    35 | 51 | 53 | 54 | 58 | 59 | 60 | 64 | 66 | 77 | 80 | 82 | 83 | 90 | 91) echo tls_error ;;
    52) echo empty_reply ;;
    55) echo send_failure ;;
    56) echo receive_failure ;;
    *) echo "curl_exit_${ce}" ;;
  esac
}

report=""
reason="unknown"
up=false
attempt=1
while [ "$attempt" -le "$attempts" ]; do
  w="$(curl -s -o /dev/null --max-time "$max_time" --connect-timeout "$connect_timeout" \
    -w '%{http_code} %{time_namelookup} %{time_connect} %{time_appconnect} %{time_total}' "$url")"
  ce=$?
  read -r http dns conn tls total <<<"$w"
  http="${http:-000}"
  dns="${dns:-0}"
  conn="${conn:-0}"
  tls="${tls:-0}"
  total="${total:-0}"
  reason="$(why "$ce" "$http" "$conn")"
  detail="curl exit ${ce}, HTTP ${http}, dns ${dns}s, connect ${conn}s, tls ${tls}s, total ${total}s"
  if [ "$reason" = "ok" ]; then
    echo "attempt ${attempt}/${attempts}: OK (${detail})"
    up=true
    break
  fi
  echo "attempt ${attempt}/${attempts}: FAILED ${reason} (${detail})"
  attempt_lines="${attempt_lines:-}- attempt ${attempt}/${attempts}: ${reason} (${detail})"$'\n'
  report="${report:+${report}; }attempt ${attempt}: ${reason} (${detail})"
  if [ "$attempt" -lt "$attempts" ]; then
    sleep $((attempt * step))
  fi
  attempt=$((attempt + 1))
done

if [ "$up" = "true" ]; then
  echo "erddap_up=true" >>"$out"
  exit 0
fi

{
  echo "erddap_up=false"
  echo "reason=${reason}"
  echo "probe_report=${report}"
} >>"$out"
echo "::warning title=ERDDAP unreachable::${reason}: no update this run. ${report}"
{
  echo "### ERDDAP probe failed: the update was skipped"
  echo ""
  echo "The data update and the site deploy did not run; the site keeps its previous content. Last reason: \`${reason}\`."
  echo ""
  printf '%s' "${attempt_lines}"
} >>"$summary"
exit 0
