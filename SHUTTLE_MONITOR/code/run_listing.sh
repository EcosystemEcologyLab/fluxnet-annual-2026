#!/bin/sh
# Wrapper used by launchd for the weekly SHUTTLE_MONITOR listing.
# Runs run_listing.R from the repository root (so renv activates), and if R
# itself cannot start or exits non-zero without leaving a failure marker,
# writes one here -- so a silent failure is impossible. Never runs git.

REPO="/Users/setanta/Research/R/fluxnet-annual-2026"
LOGS="$REPO/SHUTTLE_MONITOR/logs"
RSCRIPT="/usr/local/bin/Rscript"

export HOME="${HOME:-/Users/setanta}"
export PATH="/opt/homebrew/bin:/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin"
export LANG="en_US.UTF-8"

mkdir -p "$LOGS"
cd "$REPO" || {
  echo "$(date +%Y-%m-%dT%H:%M:%S%z) FAILED reason=cannot cd to $REPO" >> "$LOGS/run_log.txt"
  printf 'time: %s\nreason: cannot cd to %s\n' "$(date +%Y-%m-%dT%H:%M:%S%z)" "$REPO" > "$LOGS/LAST_RUN_FAILED"
  exit 1
}

before=$(wc -l < "$LOGS/run_log.txt" 2>/dev/null || echo 0)
"$RSCRIPT" SHUTTLE_MONITOR/code/run_listing.R
status=$?
after=$(wc -l < "$LOGS/run_log.txt" 2>/dev/null || echo 0)

if [ "$status" -ne 0 ] && [ "$after" -le "$before" ]; then
  now=$(date +%Y-%m-%dT%H:%M:%S%z)
  echo "$now FAILED reason=Rscript exited with status $status before writing a log line" >> "$LOGS/run_log.txt"
  printf 'time: %s\nreason: Rscript exited with status %s before writing a log line (see launchd_stderr.log)\n' "$now" "$status" > "$LOGS/LAST_RUN_FAILED"
fi
exit "$status"
