-- Run as a superuser (postgres) in psql
CREATE DATABASE eco;
CREATE USER eco_user WITH PASSWORD 'STRONG_PASSWORD';
GRANT ALL PRIVILEGES ON DATABASE eco TO eco_user;
