#!/bin/bash
# Restore eLabFTW from a backup made by backup-elabftw.sh, or test that a
# backup restores.
#
#   restore-elabftw.sh --list              list the backups
#   restore-elabftw.sh --test [BACKUP]     restore test: loads the backup into a
#                                          throwaway database and checks it;
#                                          eLabFTW itself is not touched
#   restore-elabftw.sh [BACKUP]            restore: REPLACES eLabFTW's data with
#                                          the backup (asks first)
#   restore-elabftw.sh --yes [BACKUP]      restore without asking
# BACKUP is a backup folder; default: the newest one.
#
# A restore first makes a fresh backup of the current state (so it can be
# undone), checks the backup's checksums, stops eLabFTW, loads the
# database, puts the uploaded files back (the current ones are moved
# aside, not deleted), and starts eLabFTW again. On a new Mac, run
# install-elabftw.sh first: the restore then also puts back the old .env
# (with the SECRET_KEY the data needs).
#
# The restore test checks the checksums, loads the database into a
# temporary MySQL container, compares the number of experiments, items,
# users and uploads with what the backup recorded, and checks that every
# uploaded file the database mentions is in the backup.
set -uo pipefail

WORK_DIR="${ELMFLEX_DIR:-$HOME/Library/Application Support/elmflex}"
CONF="$WORK_DIR/backup.conf"
_env_dest="${BACKUP_DEST:-}"; _env_dir="${ELABFTW_DIR:-}"
# shellcheck disable=SC1090
[ -f "$CONF" ] && . "$CONF"
BACKUP_DEST="${_env_dest:-${BACKUP_DEST:-$HOME/elmflex-backups}}"
ELABFTW_DIR="${_env_dir:-${ELABFTW_DIR:-$HOME/elabftw}}"
MYSQL_CONTAINER="${ELMFLEX_MYSQL_CONTAINER:-${MYSQL_CONTAINER:-elmflex-mysql}}"
WEB_CONTAINER="${ELMFLEX_WEB_CONTAINER:-${WEB_CONTAINER:-elmflex-elabftw}}"
UPLOADS_DIR="${ELMFLEX_UPLOADS_DIR:-${UPLOADS_DIR:-}}"
MYSQL_IMAGE="${ELMFLEX_MYSQL_IMAGE:-mysql:8.4}"
HERE="$(cd "$(dirname "$0")" && pwd)"
export PATH="/opt/homebrew/bin:/usr/local/bin:$PATH"

# Find eLabFTW's containers and uploads folder. The defaults match
# install-elabftw.sh; another install (such as eLabFTW's own example
# docker-compose.yml, with containers "mysql" and "elabftw") is found
# through the compose file in ELABFTW_DIR. MYSQL_CONTAINER, WEB_CONTAINER
# and UPLOADS_DIR in backup.conf override this.
compose_container() { # service
  [ -f "$ELABFTW_DIR/docker-compose.yml" ] || return 0
  local id
  id="$(cd "$ELABFTW_DIR" && docker compose ps -a -q "$1" 2>/dev/null | head -1)"
  [ -n "$id" ] && docker inspect -f '{{.Name}}' "$id" 2>/dev/null | sed 's#^/##'
}
find_elabftw() {
  local c d
  if ! docker inspect "$MYSQL_CONTAINER" >/dev/null 2>&1; then
    c="$(compose_container mysql)"; [ -n "$c" ] && MYSQL_CONTAINER="$c"
  fi
  if ! docker inspect "$WEB_CONTAINER" >/dev/null 2>&1; then
    c="$(compose_container web)"; [ -n "$c" ] && WEB_CONTAINER="$c"
  fi
  if [ -z "$UPLOADS_DIR" ]; then
    d="$(docker inspect -f '{{range .Mounts}}{{if eq .Destination "/var/lib/elabftw/uploads"}}{{.Source}}{{end}}{{end}}' "$WEB_CONTAINER" 2>/dev/null)"
    for c in "$d" "$ELABFTW_DIR/data/uploads" "$ELABFTW_DIR/elabftw-data/uploads"; do
      if [ -n "$c" ] && [ -d "$c" ]; then UPLOADS_DIR="$c"; break; fi
    done
    UPLOADS_DIR="${UPLOADS_DIR:-$ELABFTW_DIR/data/uploads}"
  fi
}

say() { printf '[%s] %s\n' "$(date '+%Y-%m-%d %H:%M:%S')" "$*"; }
die() { printf '\nERROR: %s\n' "$*" >&2; exit 1; }
if command -v shasum >/dev/null; then SHA=(shasum -a 256); else SHA=(sha256sum); fi

MODE=restore; YES=""
while [ $# -gt 0 ]; do
  case "$1" in
    --test) MODE=test ;;
    --list) MODE=list ;;
    --yes) YES=1 ;;
    -h|--help) sed -n 2,26p "$0"; exit 0 ;;
    -*) die "Unknown option $1" ;;
    *) BACKUP="$1" ;;
  esac
  shift
done

if [ "$MODE" = list ]; then
  ls -1d "$BACKUP_DEST"/elabftw-* 2>/dev/null | sort | while read -r d; do
    printf '%s  %s  %s\n' "$(basename "$d")" "$(du -sh "$d" | cut -f1)" "$(tr '\n' ' ' < "$d/counts.txt" 2>/dev/null)"
  done
  exit 0
fi

BACKUP="${BACKUP:-$(ls -1d "$BACKUP_DEST"/elabftw-* 2>/dev/null | sort | tail -1)}"
[ -n "$BACKUP" ] && [ -d "$BACKUP" ] || die "No backup found (looked in $BACKUP_DEST)."
BACKUP="$(cd "$BACKUP" && pwd)"
[ -f "$BACKUP/db.sql.gz" ] || die "$BACKUP has no db.sql.gz: not an eLabFTW backup."
command -v docker >/dev/null && docker info >/dev/null 2>&1 || die "Docker is not running. Open Docker Desktop."
find_elabftw

say "Checking $(basename "$BACKUP")"
(cd "$BACKUP" && "${SHA[@]}" -c SHA256SUMS --quiet) || die "Checksums do not match: the backup is damaged. Try an older one (--list)."
gzip -t "$BACKUP/db.sql.gz" || die "The database dump is damaged."
say "Checksums OK"

expected() { grep -E "^$1=" "$BACKUP/counts.txt" 2>/dev/null | cut -d= -f2; }

# Load the dump into a container ($1) whose root password is in its env.
load_dump() {
  gzip -dc "$BACKUP/db.sql.gz" | docker exec -i "$1" sh -c 'MYSQL_PWD="$MYSQL_ROOT_PASSWORD" exec mysql -uroot'
}
q() { # container, sql
  docker exec "$1" sh -c "MYSQL_PWD=\"\$MYSQL_ROOT_PASSWORD\" mysql -uroot -N -B elabftw -e \"$2\""
}

check_db() { # container; compares counts and upload files
  local c="$1" bad=0 t want got missing
  for t in experiments items users uploads; do
    want="$(expected "$t")"; got="$(q "$c" "SELECT COUNT(*) FROM $t")"
    if [ -n "$want" ] && [ "$want" != "$got" ]; then
      say "MISMATCH $t: backup recorded $want, restored $got"; bad=1
    else
      say "$t: $got"
    fi
  done
  missing=0
  while IFS= read -r f; do
    [ -z "$f" ] && continue
    [ -f "$2/$f" ] || { missing=$((missing + 1)); [ "$missing" -le 5 ] && say "Missing upload: $f"; }
  done < <(q "$c" "SELECT long_name FROM uploads")
  if [ "$missing" -gt 0 ]; then say "$missing uploaded file(s) missing from the backup"; bad=1; else say "Every uploaded file is present"; fi
  return $bad
}

if [ "$MODE" = test ]; then
  NAME="elmflex-restore-test-$$"
  cleanup() { docker rm -f "$NAME" >/dev/null 2>&1 || true; }
  trap cleanup EXIT
  say "Starting a throwaway database ($MYSQL_IMAGE)"
  docker run -d --name "$NAME" --network none -e MYSQL_ROOT_PASSWORD="$(openssl rand -hex 16)" "$MYSQL_IMAGE" >/dev/null \
    || die "Could not start a test database."
  ok=""
  for i in $(seq 1 60); do
    # The entrypoint restarts mysqld once after initialising; wait for the final one.
    if docker logs "$NAME" 2>&1 | grep -q "ready for connections.*port: 3306" &&
       docker exec "$NAME" sh -c 'MYSQL_PWD="$MYSQL_ROOT_PASSWORD" mysql -uroot -e "SELECT 1"' >/dev/null 2>&1; then ok=1; break; fi
    sleep 2
  done
  [ -n "$ok" ] || die "The test database did not start."
  say "Loading the database"
  load_dump "$NAME" || die "Loading the dump failed."
  if check_db "$NAME" "$BACKUP/uploads"; then
    say "RESTORE TEST PASSED: $(basename "$BACKUP") restores."
    exit 0
  fi
  say "RESTORE TEST FAILED for $BACKUP"
  exit 1
fi

# ---- real restore ----------------------------------------------------------
docker inspect "$MYSQL_CONTAINER" >/dev/null 2>&1 || die "eLabFTW's database container ($MYSQL_CONTAINER) does not exist. Run install-elabftw.sh first."
cat <<MSG

This REPLACES eLabFTW's current data with the backup
  $(basename "$BACKUP")   ($(tr '\n' ' ' < "$BACKUP/counts.txt"))
Anything entered in eLabFTW after that backup is lost from eLabFTW (a
backup of the current state is made first, so this can be undone).
MSG
if [ -z "$YES" ]; then
  read -r -p "Type RESTORE to continue: " ans
  [ "$ans" = "RESTORE" ] || die "Cancelled."
fi

if [ -z "${ELMFLEX_NO_SAFETY_BACKUP:-}" ]; then
  say "Backing up the current state first"
  TEST_WEEKDAY=0 bash "$HERE/backup-elabftw.sh" || die "The safety backup failed; nothing was changed."
fi

STAMP="$(date '+%Y%m%d_%H%M%S')"
if [ -f "$BACKUP/config/.env" ]; then
  if [ ! -f "$ELABFTW_DIR/.env" ]; then
    say "Putting back eLabFTW's settings (.env)"
    cp -p "$BACKUP/config/.env" "$ELABFTW_DIR/.env"
  elif ! cmp -s <(grep '^SECRET_KEY=' "$BACKUP/config/.env") <(grep '^SECRET_KEY=' "$ELABFTW_DIR/.env"); then
    say "The backup's SECRET_KEY differs from this install's; using the backup's (old .env kept as .env.before-restore-$STAMP)"
    cp -p "$ELABFTW_DIR/.env" "$ELABFTW_DIR/.env.before-restore-$STAMP"
    grep -v '^SECRET_KEY=' "$ELABFTW_DIR/.env" > "$ELABFTW_DIR/.env.tmp"
    grep '^SECRET_KEY=' "$BACKUP/config/.env" >> "$ELABFTW_DIR/.env.tmp"
    mv "$ELABFTW_DIR/.env.tmp" "$ELABFTW_DIR/.env"; chmod 600 "$ELABFTW_DIR/.env"
  fi
fi

say "Stopping eLabFTW"
docker stop "$WEB_CONTAINER" >/dev/null 2>&1 || true
restart_web() {
  if [ -f "$ELABFTW_DIR/docker-compose.yml" ]; then
    (cd "$ELABFTW_DIR" && docker compose up -d >/dev/null 2>&1) || docker start "$WEB_CONTAINER" >/dev/null
  else
    docker start "$WEB_CONTAINER" >/dev/null
  fi
}
trap 'say "Starting eLabFTW again"; restart_web' EXIT

say "Loading the database"
docker exec "$MYSQL_CONTAINER" sh -c 'MYSQL_PWD="$MYSQL_ROOT_PASSWORD" mysql -uroot -e "DROP DATABASE IF EXISTS elabftw"' \
  || die "Could not clear the database."
load_dump "$MYSQL_CONTAINER" || die "Loading the dump failed. Restore the safety backup made just now (--list)."

say "Putting back uploaded files"
mkdir -p "$(dirname "$UPLOADS_DIR")"
if [ -d "$UPLOADS_DIR" ]; then
  mv "$UPLOADS_DIR" "$UPLOADS_DIR.before-restore-$STAMP"
  say "(current uploads moved to $UPLOADS_DIR.before-restore-$STAMP; delete it once all is well)"
fi
if command -v rsync >/dev/null; then
  rsync -a "$BACKUP/uploads/" "$UPLOADS_DIR/"
else
  cp -Rp "$BACKUP/uploads" "$UPLOADS_DIR"
fi
# Uploads must belong to the user eLabFTW runs as (this Mac's user).
RUN_AS="$(grep -E '^RUN_AS=' "$ELABFTW_DIR/.env" 2>/dev/null | cut -d= -f2)"
[ -n "$RUN_AS" ] && [ "$(id -u)" = 0 ] && chown -R "$RUN_AS" "$UPLOADS_DIR"

check_db "$MYSQL_CONTAINER" "$UPLOADS_DIR" || say "WARNING: the restored data does not match what the backup recorded (see above)."

trap - EXIT
say "Starting eLabFTW"
restart_web
URL="$(grep -E '^SITE_URL=' "$ELABFTW_DIR/.env" 2>/dev/null | cut -d= -f2)"; URL="${URL:-https://localhost}"
for i in $(seq 1 30); do curl -sk -o /dev/null "$URL/login.php" && break; sleep 3; done
if curl -sk -o /dev/null "$URL/login.php"; then
  say "RESTORED from $(basename "$BACKUP"). eLabFTW is back at $URL."
  echo "Restart the bridge so it rereads its state: \"$WORK_DIR/elmflex-service.sh\" restart"
else
  die "Restored, but eLabFTW is not answering at $URL yet. Check: docker logs $WEB_CONTAINER"
fi
