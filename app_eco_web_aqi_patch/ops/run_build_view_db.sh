#!/usr/bin/env bash
set -u

cd /home/vc/app_eco_web || exit 1

stamp="$(date +%Y%m%d_%H%M%S)"
log="logs/build_view_db_${stamp}.log"
status_file="${log}.status"
pid_file="logs/build_view_db.pid"

nohup bash -c "
  flock -n /tmp/app_eco_web_fetch.lock -c 'Rscript /home/vc/app_eco_web/ops/build_view_db.R' > '${log}' 2>&1
  status=\$?
  echo \"\${status}\" > '${status_file}'
" >/dev/null 2>&1 &

echo "$!" > "${pid_file}"
echo "${log}"
