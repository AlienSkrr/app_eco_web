#!/usr/bin/env bash
set -euo pipefail

ECO_DB_NAME="${ECO_DB_NAME:-eco}"
ECO_DB_USER="${ECO_DB_USER:-eco_user}"
ECO_DB_PASS="${ECO_DB_PASS:-}"
ECO_DB_HOST="${ECO_DB_HOST:-localhost}"
ECO_DB_PORT="${ECO_DB_PORT:-5432}"
ECO_IMPORT_DATA_DIR="${ECO_IMPORT_DATA_DIR:-/data/eco_xlsx}"
ECO_IMPORT_VENV="${ECO_IMPORT_VENV:-.venv}"

if [[ -z "$ECO_DB_PASS" ]]; then
  echo "ECO_DB_PASS is required"
  exit 1
fi

if command -v apt-get >/dev/null 2>&1; then
  sudo apt-get update
  sudo apt-get install -y postgresql postgresql-contrib python3 python3-venv
elif command -v yum >/dev/null 2>&1; then
  sudo yum install -y postgresql-server postgresql-contrib python3 python3-venv
  sudo postgresql-setup initdb || true
else
  echo "No apt-get or yum found. Install PostgreSQL and Python manually."
fi

sudo systemctl enable --now postgresql

if ! sudo -u postgres psql -tAc "SELECT 1 FROM pg_roles WHERE rolname='$ECO_DB_USER'" | grep -q 1; then
  sudo -u postgres psql -c "CREATE USER $ECO_DB_USER WITH PASSWORD '$ECO_DB_PASS'"
fi

if ! sudo -u postgres psql -tAc "SELECT 1 FROM pg_database WHERE datname='$ECO_DB_NAME'" | grep -q 1; then
  sudo -u postgres createdb -O "$ECO_DB_USER" "$ECO_DB_NAME"
fi

sudo -u postgres psql -c "GRANT ALL PRIVILEGES ON DATABASE $ECO_DB_NAME TO $ECO_DB_USER" >/dev/null

python3 -m venv "$ECO_IMPORT_VENV"
source "$ECO_IMPORT_VENV/bin/activate"
pip install -r requirements.txt

export ECO_DB_URL="postgresql+psycopg2://$ECO_DB_USER:$ECO_DB_PASS@$ECO_DB_HOST:$ECO_DB_PORT/$ECO_DB_NAME"

python3 db_eco.py init

if [[ -d "$ECO_IMPORT_DATA_DIR" ]]; then
  python3 db_eco.py import --root "$ECO_IMPORT_DATA_DIR"
else
  echo "Data dir not found: $ECO_IMPORT_DATA_DIR"
fi

python3 db_eco.py stats
