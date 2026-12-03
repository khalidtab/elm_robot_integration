#!/bin/bash
# Back up eLabFTW (database, uploaded files, settings) and the bridge's
# files to a folder, an external drive or a network share.
#
#   backup-elabftw.sh            make a backup now
#   backup-elabftw.sh --test     make a backup, then test that it restores
#
# The LaunchAgent org.elmflex.backup runs this every night (install it with
# install-backup.sh). Each backup is a dated folder:
#   <BACKUP_DEST>/elabftw-YYYY-MM-DD_HHMMSS/
#     db.sql.gz      the whole eLabFTW database (mysqldump)
#     counts.txt     how many experiments, items, users, uploads it holds
#     uploads/       every file attached in eLabFTW (unchanged files are
#                    hard links to the previous backup, so they take no space)
#     config/        eLabFTW's .env (with its SECRET_KEY, needed to restore)
#                    and docker-compose.yml
#     elmflex/       the bridge's state and run log (and ~/.Renviron, with
#                    the bridge's API key, only with BACKUP_RENVIRON=yes)
#     SHA256SUMS     checksums, verified by every restore and restore test
# Backups older than KEEP_DAYS are deleted, but the newest KEEP_MIN are
# always kept. Backups hold secrets (the whole database, eLabFTW's
# SECRET_KEY): the backup folder is made readable only by this user; keep
# the drive or share private too.
#
# Settings: ~/Library/Application Support/elmflex/backup.conf (written by
# install-backup.sh), overridable with environment variables:
#   BACKUP_DEST    where backups go             (default ~/elmflex-backups)
#   KEEP_DAYS      delete backups older than     (default 30)
#   KEEP_MIN       always keep at least          (default 7)
#   TEST_WEEKDAY   also run a restore test on this weekday, 1 = Monday ...
#                  7 = Sunday, 0 = never        (default 7)
#   ELABFTW_DIR    eLabFTW's folder              (default ~/elabftw)
set -uo pipefail
umask 077  # everything written here is readable only by this user

WORK_DIR="${ELMFLEX_DIR:-$HOME/Library/Application Support/elmflex}"
CONF="$WORK_DIR/backup.conf"
# Environment variables win over the settings file.
_env_dest="${BACKUP_DEST:-}"; _env_keep="${KEEP_DAYS:-}"; _env_min="${KEEP_MIN:-}"
_env_wd="${TEST_WEEKDAY:-}"; _env_dir="${ELABFTW_DIR:-}"
# shellcheck disable=SC1090
[ -f "$CONF" ] && . "$CONF"
BACKUP_DEST="${_env_dest:-${BACKUP_DEST:-$HOME/elmflex-backups}}"
KEEP_DAYS="${_env_keep:-${KEEP_DAYS:-30}}"
KEEP_MIN="${_env_min:-${KEEP_MIN:-7}}"
TEST_WEEKDAY="${_env_wd:-${TEST_WEEKDAY:-7}}"
BACKUP_RENVIRON="${ELMFLEX_BACKUP_RENVIRON:-${BACKUP_RENVIRON:-no}}"
ELABFTW_DIR="${_env_dir:-${ELABFTW_DIR:-$HOME/elabftw}}"
MYSQL_CONTAINER="${ELMFLEX_MYSQL_CONTAINER:-${MYSQL_CONTAINER:-elmflex-mysql}}"
WEB_CONTAINER="${ELMFLEX_WEB_CONTAINER:-${WEB_CONTAINER:-elmflex-elabftw}}"
UPLOADS_DIR="${ELMFLEX_UPLOADS_DIR:-${UPLOADS_DIR:-}}"
STATUS="$WORK_DIR/backup-status"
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
set_status() { # key value
  mkdir -p "$WORK_DIR"
  touch "$STATUS"
  grep -v -E "^$1=" "$STATUS" > "$STATUS.tmp" || true
  printf '%s=%s\n' "$1" "$2" >> "$STATUS.tmp"
  mv "$STATUS.tmp" "$STATUS"
}
notify() {
  command -v osascript >/dev/null && osascript -e "display notification \"$2\" with title \"$1\" sound name \"Basso\"" >/dev/null 2>&1 || true
}
fail() {
  say "BACKUP FAILED: $*"
  set_status last_result fail
  set_status last_message "$* ($(date '+%Y-%m-%d %H:%M'))"
  notify "eLabFTW backup failed" "$*"
  [ -n "${PART:-}" ] && rm -rf "$PART"
  exit 1
}
if command -v shasum >/dev/null; then SHA=(shasum -a 256); else SHA=(sha256sum); fi

TEST=""
[ "${1:-}" = "--test" ] && TEST=1
[ "$TEST_WEEKDAY" != "0" ] && [ "$(date +%u)" = "$TEST_WEEKDAY" ] && TEST=1

say "Backing up eLabFTW to $BACKUP_DEST"
case "$BACKUP_DEST" in
  /Volumes/*)
    vol="$(printf '%s' "$BACKUP_DEST" | cut -d/ -f1-3)"
    [ -d "$vol" ] || fail "The backup drive $vol is not connected."
    ;;
esac
mkdir -p "$BACKUP_DEST" 2>/dev/null || fail "Cannot create $BACKUP_DEST."
chmod 700 "$BACKUP_DEST" 2>/dev/null || true  # backups hold secrets: only this user can open them
[ -w "$BACKUP_DEST" ] || fail "Cannot write to $BACKUP_DEST (if it is an external drive or share, give /bin/bash Full Disk Access in System Settings > Privacy & Security)."
command -v docker >/dev/null || fail "Docker is not installed."
docker info >/dev/null 2>&1 || fail "Docker is not running, so the database cannot be read. Open Docker Desktop."
find_elabftw
docker inspect -f '{{.State.Running}}' "$MYSQL_CONTAINER" 2>/dev/null | grep -q true || fail "The eLabFTW database container ($MYSQL_CONTAINER) is not running."

NAME="elabftw-$(date '+%Y-%m-%d_%H%M%S')"
PART="$BACKUP_DEST/.$NAME.partial"
FINAL="$BACKUP_DEST/$NAME"
PREV="$(ls -1d "$BACKUP_DEST"/elabftw-* 2>/dev/null | sort | tail -1)"
mkdir -p "$PART/config" "$PART/elmflex"
chmod 700 "$PART"

say "Dumping the database"
# The root password never leaves the container: mysqldump reads it there.
docker exec "$MYSQL_CONTAINER" sh -c 'MYSQL_PWD="$MYSQL_ROOT_PASSWORD" exec mysqldump -uroot --single-transaction --quick --routines --triggers --events --no-tablespaces --databases elabftw' \
  | gzip -6 > "$PART/db.sql.gz"
st=("${PIPESTATUS[@]}")
[ "${st[0]}" = 0 ] && [ "${st[1]}" = 0 ] || fail "mysqldump failed (exit ${st[0]})."
gzip -t "$PART/db.sql.gz" || fail "The database dump is damaged."
zcat_tail="$(gzip -dc "$PART/db.sql.gz" | tail -c 200)"
printf '%s' "$zcat_tail" | grep -q "Dump completed" || fail "The database dump is incomplete."

count() { docker exec "$MYSQL_CONTAINER" sh -c "MYSQL_PWD=\"\$MYSQL_ROOT_PASSWORD\" mysql -uroot -N -B elabftw -e 'SELECT COUNT(*) FROM $1'" 2>/dev/null; }
{
  for t in experiments items users uploads; do echo "$t=$(count "$t")"; done
} > "$PART/counts.txt"
say "Database: $(tr '\n' ' ' < "$PART/counts.txt")"

say "Copying uploaded files"
if [ -d "$UPLOADS_DIR" ]; then
  if command -v rsync >/dev/null; then
    LINK=()
    [ -n "$PREV" ] && [ -d "$PREV/uploads" ] && LINK=(--link-dest="$PREV/uploads")
    rsync -a ${LINK[@]+"${LINK[@]}"} "$UPLOADS_DIR/" "$PART/uploads/" || fail "Copying uploads failed."
  else
    cp -Rp "$UPLOADS_DIR" "$PART/uploads" || fail "Copying uploads failed."
  fi
else
  say "No uploads folder at $UPLOADS_DIR (nothing uploaded yet?)"
  mkdir -p "$PART/uploads"
fi

for f in .env docker-compose.yml; do
  [ -f "$ELABFTW_DIR/$f" ] && cp -p "$ELABFTW_DIR/$f" "$PART/config/$f"
done
[ -f "$PART/config/.env" ] || [ -f "$PART/config/docker-compose.yml" ] || say "WARNING: neither .env nor docker-compose.yml found in $ELABFTW_DIR; a restore on a new Mac will need eLabFTW's settings and SECRET_KEY."
if [ -d "$WORK_DIR" ]; then
  (cd "$WORK_DIR" && find . -maxdepth 1 -type f \( -name '*.rds' -o -name '*.csv' -o -name '*.conf' -o -name '*.json' \) \
     -exec cp -p {} "$PART/elmflex/" \;)
fi
# The bridge's ~/.Renviron holds its API key: only with BACKUP_RENVIRON=yes.
# (A new key can be made in eLabFTW instead.)
if [ "$BACKUP_RENVIRON" = yes ] && [ -f "$HOME/.Renviron" ]; then cp -p "$HOME/.Renviron" "$PART/elmflex/Renviron"; fi

say "Writing checksums"
(cd "$PART" && find . -type f ! -name SHA256SUMS -print0 | sort -z | xargs -0 "${SHA[@]}" > SHA256SUMS) || fail "Checksums failed."
chmod 700 "$PART"  # the folder is private; files keep their modes so unchanged uploads can be hard-linked
mv "$PART" "$FINAL" || fail "Could not finish $FINAL."
PART=""
SIZE="$(du -sh "$FINAL" | cut -f1)"
say "Backup written: $FINAL ($SIZE on disk)"
set_status last_success "$(date +%s)"
set_status last_result ok
set_status last_message "$FINAL"
set_status last_backup "$FINAL"

# Retention: delete old backups, but keep the newest KEEP_MIN.
n=0
ls -1d "$BACKUP_DEST"/elabftw-* 2>/dev/null | sort -r | while read -r d; do
  n=$((n + 1))
  [ "$n" -le "$KEEP_MIN" ] && continue
  if [ -n "$(find "$d" -maxdepth 0 -mtime +"$KEEP_DAYS" 2>/dev/null)" ]; then
    say "Deleting old backup $d"
    rm -rf "$d"
  fi
done
find "$BACKUP_DEST" -maxdepth 1 -name '.elabftw-*.partial' -mtime +1 -exec rm -rf {} + 2>/dev/null || true

if [ -n "$TEST" ]; then
  RESTORE="$HERE/restore-elabftw.sh"
  if bash "$RESTORE" --test "$FINAL"; then
    set_status last_restore_test "passed $(date '+%Y-%m-%d')"
  else
    set_status last_restore_test "FAILED $(date '+%Y-%m-%d')"
    set_status last_result fail
    set_status last_message "The backup was written but the restore test failed: $FINAL"
    notify "eLabFTW restore test failed" "See ~/Library/Logs/elmflex/backup.log"
    exit 1
  fi
fi
say "Done."
