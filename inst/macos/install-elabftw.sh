#!/bin/bash
# Install eLabFTW in Docker on this Mac, reachable only from this Mac at
# https://localhost (self-signed certificate). Safe to run again: secrets
# and data are kept, containers are updated and restarted.
#
#   bash install-elabftw.sh
#
# Settings (environment variables, all optional):
#   ELABFTW_DIR      where config and data live   (default ~/elabftw)
#   ELABFTW_PORT     port on this Mac              (default 443)
#   ELABFTW_TZ       time zone                     (default this Mac's zone)
#   ELABFTW_IMAGE    image tag                     (default elabftw/elabimg:stable;
#                                                   the bridge was tested with 6.1.1)
# Needs Docker Desktop. In Docker Desktop > Settings > General, turn on
# "Start Docker Desktop when you sign in" so eLabFTW comes back after a restart.
set -euo pipefail

DIR="${ELABFTW_DIR:-$HOME/elabftw}"
PORT="${ELABFTW_PORT:-443}"
IMAGE="${ELABFTW_IMAGE:-elabftw/elabimg:stable}"
if [ -z "${ELABFTW_TZ:-}" ]; then
  ELABFTW_TZ="$(readlink /etc/localtime 2>/dev/null | sed 's#.*/zoneinfo/##')"
fi
TZ_NAME="${ELABFTW_TZ:-UTC}"
SITE_URL="https://localhost"
[ "$PORT" != "443" ] && SITE_URL="https://localhost:$PORT"

say() { printf '\n==> %s\n' "$*"; }
die() { printf '\nERROR: %s\n' "$*" >&2; exit 1; }

command -v docker >/dev/null || die "Docker is not installed. Install Docker Desktop for Mac first: https://www.docker.com/products/docker-desktop/"
docker info >/dev/null 2>&1 || die "Docker is not running. Open Docker Desktop, wait until it says it is running, then run this again."

mkdir -p "$DIR/data/cache" "$DIR/data/uploads" "$DIR/data/exports"
chmod 700 "$DIR"
cd "$DIR"

say "Pulling $IMAGE and mysql:8.4 (first time takes a few minutes)"
docker pull -q "$IMAGE" >/dev/null
docker pull -q mysql:8.4 >/dev/null

# Secrets live in .env (readable only by you) and are generated once.
if [ ! -f .env ]; then
  say "Generating database passwords and the eLabFTW secret key"
  umask 077
  SECRET_KEY="$(docker run --rm --entrypoint /bin/sh "$IMAGE" -c "php -d memory_limit=10M -d open_basedir='' bin/init tools:genkey" | tr -d '\r\n')"
  [ -n "$SECRET_KEY" ] || die "Could not generate the eLabFTW secret key."
  {
    echo "DB_PASSWORD=$(openssl rand -hex 24)"
    echo "MYSQL_ROOT_PASSWORD=$(openssl rand -hex 24)"
    echo "SECRET_KEY=$SECRET_KEY"
  } > .env
  umask 022
fi
chmod 600 .env

# Non-secret settings are rewritten each time, so a re-run picks up changes.
grep -v -E '^(ELABFTW_IMAGE|ELABFTW_PORT|ELABFTW_TZ|SITE_URL|RUN_AS|RUN_UID|RUN_GID)=' .env > .env.tmp || true
{
  cat .env.tmp
  echo "ELABFTW_IMAGE=$IMAGE"
  echo "ELABFTW_PORT=$PORT"
  echo "ELABFTW_TZ=$TZ_NAME"
  echo "SITE_URL=$SITE_URL"
  echo "RUN_AS=$(id -u):$(id -g)"
  echo "RUN_UID=$(id -u)"
  echo "RUN_GID=$(id -g)"
} > .env
rm -f .env.tmp
chmod 600 .env

# Same choices as the tested local install: runs as you (not root), makes
# its own TLS certificate, listens on 127.0.0.1 only, data in ./data.
cat > docker-compose.yml <<'YAML'
# Written by elmflex install-elabftw.sh. Values come from .env next to it.
name: elmflex-elabftw

volumes:
  mysql-data:

networks:
  elabftw-net:

services:
  web:
    image: ${ELABFTW_IMAGE}
    container_name: elmflex-elabftw
    user: ${RUN_AS}
    read_only: true
    restart: always
    depends_on:
      mysql:
        condition: service_healthy
    security_opt:
      - no-new-privileges:true
    tmpfs:
      - /run:mode=755,uid=${RUN_UID},gid=${RUN_GID},exec,nosuid,nodev,size=64m
    cap_drop:
      - ALL
    environment:
      - DB_HOST=mysql
      - DB_PORT=3306
      - DB_NAME=elabftw
      - DB_USER=elabftw
      - DB_PASSWORD=${DB_PASSWORD}
      - PHP_TIMEZONE=${ELABFTW_TZ}
      - TZ=${ELABFTW_TZ}
      - SECRET_KEY=${SECRET_KEY}
      - SITE_URL=${SITE_URL}
      - DISABLE_HTTPS=false
      - GENERATE_TLS_CERT=true
    ports:
      # 127.0.0.1: only this Mac can reach eLabFTW.
      - '127.0.0.1:${ELABFTW_PORT}:8080'
    volumes:
      - ./data/cache:/var/cache/elabftw
      - ./data/uploads:/var/lib/elabftw/uploads
      - ./data/exports:/var/lib/elabftw/exports
    networks:
      - elabftw-net

  mysql:
    image: mysql:8.4
    container_name: elmflex-mysql
    restart: always
    healthcheck:
      test: "/usr/bin/mysql --user=$$MYSQL_USER --password=$$MYSQL_PASSWORD --execute 'SHOW DATABASES;'"
      interval: 5s
      timeout: 5s
      retries: 42
    cap_drop:
      - AUDIT_WRITE
      - MKNOD
      - SYS_CHROOT
      - SETFCAP
      - NET_RAW
    cap_add:
      - SYS_NICE
    environment:
      - MYSQL_ROOT_PASSWORD=${MYSQL_ROOT_PASSWORD}
      - MYSQL_DATABASE=elabftw
      - MYSQL_USER=elabftw
      - MYSQL_PASSWORD=${DB_PASSWORD}
      - TZ=${ELABFTW_TZ}
    volumes:
      - mysql-data:/var/lib/mysql
    expose:
      - '3306'
    networks:
      - elabftw-net
YAML

say "Starting eLabFTW"
docker compose up -d

if [ ! -f .db-installed ]; then
  say "Creating the eLabFTW database (first run only)"
  ok=""
  for i in $(seq 1 40); do
    if docker exec elmflex-elabftw bin/init db:install >/tmp/elmflex-dbinstall.log 2>&1; then ok=1; break; fi
    sleep 5
  done
  [ -n "$ok" ] || die "Database setup did not finish. Details: /tmp/elmflex-dbinstall.log"
  touch .db-installed
fi

say "Waiting for $SITE_URL"
for i in $(seq 1 30); do
  curl -sk -o /dev/null "$SITE_URL/login.php" && break
  sleep 3
done
curl -sk -o /dev/null "$SITE_URL/login.php" || die "eLabFTW is not answering at $SITE_URL. Check: docker compose -f $DIR/docker-compose.yml logs web"

cat <<MSG

eLabFTW is running at $SITE_URL (only from this Mac).
Config and data: $DIR  (back up $DIR/data and the database volume)

Next, in the browser (accept the certificate warning: the certificate is self-signed):
  1. Open $SITE_URL and register. The first account becomes the Sysadmin.
  2. User panel > API keys: create a key with Read/Write access. Copy it.
  3. Run install-bridge.sh and paste the key when asked.
MSG
