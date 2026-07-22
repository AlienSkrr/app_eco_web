# Развертывание Eco (Shiny + PostgreSQL)

Ниже пошаговая инструкция. В комплекте две части:

- `app_eco/` — отдельное Shiny‑приложение для `/srv/shiny-server/app_eco`.
- `db_import/` — импорт Excel в PostgreSQL (Python).

## 0) Что внутри

```
delivery_eco/
  app_eco/
    app.R
    ui.R
    server.R
    eco_tab.R
  db_import/
    db_eco.py
    requirements.txt
    one_server_setup.sh
    deploy/
      postgres_setup.sql
      env.sh.example
      import.sh
```

## 1) Вариант: БД и Shiny на одном сервере (рекомендуется для теста и боевого)

### Шаг 1. Скопировать папки

Через WinSCP:

- Скопируйте `db_import/` в `/opt/eco_import`
- Скопируйте Excel‑файлы в `/data/eco_xlsx`
- Скопируйте `app_eco/` в `/srv/shiny-server/app_eco`

Итог должен быть:

```
/opt/eco_import/db_eco.py
/opt/eco_import/one_server_setup.sh
/data/eco_xlsx/...(xlsx)
/srv/shiny-server/app_eco/app.R
```

### Шаг 2. Установить БД и импортировать Excel

В терминале сервера:

```
cd /opt/eco_import
chmod +x one_server_setup.sh

ECO_DB_PASS="STRONG_PASSWORD" \
ECO_IMPORT_DATA_DIR="/data/eco_xlsx" \
./one_server_setup.sh
```

Скрипт:
- устанавливает PostgreSQL и Python (если можно),
- создает БД и пользователя,
- ставит Python‑зависимости,
- импортирует Excel‑файлы.

### Шаг 3. Установить R‑пакеты

```
sudo apt install -y r-base
sudo R -e "install.packages(c('shiny','shinydashboard','DBI','RPostgres','DT'), repos='https://cloud.r-project.org')"
```

### Шаг 4. Задать переменные окружения Shiny

Так как БД и Shiny на одном сервере, используйте `localhost`.

Временно (для проверки):

```
export ECO_DB_HOST="localhost"
export ECO_DB_PORT="5432"
export ECO_DB_NAME="eco"
export ECO_DB_USER="eco_user"
export ECO_DB_PASS="STRONG_PASSWORD"
export ECO_DB_SSLMODE="prefer"

export ECO_ADMIN_USER="admin"
export ECO_ADMIN_PASS="CHANGE_ME"

export ECO_IMPORT_SCRIPT="/opt/eco_import/db_eco.py"
export ECO_IMPORT_DIR="/srv/shiny-server/app_eco/imports"
export ECO_IMPORT_PYTHON="python3"
```

Постоянно (через `shiny-server.conf`):

Откройте файл `/etc/shiny-server/shiny-server.conf` и добавьте `env`:

```
server {
  listen 3838;
  location / {
    site_dir /srv/shiny-server;
  }
  env ECO_DB_HOST localhost;
  env ECO_DB_PORT 5432;
  env ECO_DB_NAME eco;
  env ECO_DB_USER eco_user;
  env ECO_DB_PASS STRONG_PASSWORD;
  env ECO_DB_SSLMODE prefer;

  env ECO_ADMIN_USER admin;
  env ECO_ADMIN_PASS CHANGE_ME;

  env ECO_IMPORT_SCRIPT /opt/eco_import/db_eco.py;
  env ECO_IMPORT_DIR /srv/shiny-server/app_eco/imports;
  env ECO_IMPORT_PYTHON python3;
}
```

После этого перезапустите Shiny:

```
sudo systemctl restart shiny-server
```

### Шаг 5. Проверка

Откройте в браузере:

```
http://<IP_СЕРВЕРА>/app_eco
```

Должны быть вкладки:
- **Eco data** — фильтры и выгрузка
- **Admin** — логин и загрузка Excel

## 2) Вариант: БД и Shiny на разных серверах

1. На сервере БД откройте доступ на 5432:

- `postgresql.conf`: `listen_addresses = '*'`
- `pg_hba.conf`:
```
host  eco  eco_user  <IP_SHINY>/32  md5
```

2. На Shiny задайте `ECO_DB_HOST=<IP_БД>`.

Если порт открывать нельзя — используйте SSH‑туннель.

## 3) Что делает приложение

- Фильтры по дате, станции, городу, параметру.
- Агрегация по часу/дню/месяцу.
- Выгрузка в CSV.
- Админ может загружать Excel прямо из UI.

## 4) Важные заметки

- Для продакшн‑сервера повторяете эти же шаги один в один.
- Логин в `Admin` — простой пароль. Если нужен строгий доступ, добавьте VPN или reverse‑proxy с авторизацией.
