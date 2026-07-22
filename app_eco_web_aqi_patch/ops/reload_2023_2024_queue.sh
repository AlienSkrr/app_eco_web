#!/usr/bin/env bash
set -u

PROJECT_DIR="/home/vc/app_eco_web"
LOG_FILE="${1:-$PROJECT_DIR/logs/reload_2023_2024.log}"
STATE_FILE="${2:-$PROJECT_DIR/logs/reload_2023_2024_state.txt}"
WAIT_PID="${3:-}"
CURRENT_STATE_FILE="$PROJECT_DIR/logs/reload_max_raw20_replace_state.txt"

cd "$PROJECT_DIR" || exit 1

log_msg() {
  echo "[$(date '+%F %T')] $*" | tee -a "$LOG_FILE"
}

if [ -n "$WAIT_PID" ]; then
  log_msg "waiting for current reload pid $WAIT_PID"
  while kill -0 "$WAIT_PID" 2>/dev/null; do
    current_state="$(cat "$CURRENT_STATE_FILE" 2>/dev/null || true)"
    log_msg "current reload still running; state=${current_state:-unknown}"
    sleep 300
  done
fi

current_state="$(cat "$CURRENT_STATE_FILE" 2>/dev/null || true)"
log_msg "current reload finished or pid missing; state=${current_state:-unknown}"
log_msg "reload 2023-2024 start"

month_start="2023-01-01"
while [ "$(date -d "$month_start" '+%Y-%m-%d')" != "2025-01-01" ]; do
  from="$(date -d "$month_start" '+%Y-%m-%d')"
  to="$(date -d "$month_start +1 month -1 day" '+%Y-%m-%d')"
  log_msg "fetch $from to $to"
  if ! flock -w 3600 logs/fetch.lock Rscript processing/fetch.R --from "$from" --to "$to" --skip-rebuild --replace >> "$LOG_FILE" 2>&1; then
    log_msg "failed $from to $to"
    exit 1
  fi
  echo "$to" > "$STATE_FILE"
  log_msg "done $from to $to"
  month_start="$(date -d "$month_start +1 month" '+%Y-%m-%d')"
done

log_msg "rebuild summaries/reports 2023-2024"
if ! flock -w 3600 logs/fetch.lock Rscript processing/fetch.R --rebuild-only --from 2023-01-01 --to 2024-12-31 >> "$LOG_FILE" 2>&1; then
  log_msg "rebuild failed"
  exit 1
fi

echo "2024-12-31" > "$STATE_FILE"
log_msg "reload 2023-2024 done"
