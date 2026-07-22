#!/usr/bin/env bash
set -euo pipefail

ROOT_DIR="${1:-/data/eco_xlsx}"
APP_DIR="${2:-/opt/eco}"

cd "$APP_DIR"

if [ ! -d ".venv" ]; then
  python3 -m venv .venv
fi

source .venv/bin/activate
pip install -r requirements.txt

: "${ECO_DB_URL:?ECO_DB_URL must be set}"

python3 db_eco.py init
python3 db_eco.py import --root "$ROOT_DIR"
python3 db_eco.py stats
