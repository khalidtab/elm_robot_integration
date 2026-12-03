#!/bin/bash
# Nightly backups of eLabFTW on the robot Mac.
#
#   bash install-backup.sh
#
# Asks where backups go (a folder, an external drive under /Volumes/..., or
# a mounted network share), how long to keep them and when to run, then
# installs a LaunchAgent (org.elmflex.backup) that backs up every night,
# makes a first backup and tests that it restores. Safe to run again;
# press Enter to keep a value already set.
#
# A backup on the robot Mac's own disk protects against mistakes (a deleted
# experiment, a bad update) but not against losing the Mac: use an external
# drive or a share when you can. Backups hold eLabFTW's secret key and the
# bridge's API key: keep that drive or share private.
set -euo pipefail

HERE="$(cd "$(dirname "$0")" && pwd)"
LABEL="org.elmflex.backup"
PLIST="$HOME/Library/LaunchAgents/$LABEL.plist"
WORK_DIR="$HOME/Library/Application Support/elmflex"
LOG_DIR="$HOME/Library/Logs/elmflex"
CONF="$WORK_DIR/backup.conf"

say() { printf '\n==> %s\n' "$*"; }
die() { printf '\nERROR: %s\n' "$*" >&2; exit 1; }
mkdir -p "$WORK_DIR" "$LOG_DIR" "$HOME/Library/LaunchAgents"

BACKUP_DEST="$HOME/elmflex-backups"; KEEP_DAYS=30; KEEP_MIN=7; TEST_WEEKDAY=7
ELABFTW_DIR="$HOME/elabftw"; BACKUP_TIME="02:30"
# shellcheck disable=SC1090
[ -f "$CONF" ] && . "$CONF"
ask() { # var, prompt
  local ans; read -r -p "$2 [${!1}]: " ans
  [ -n "$ans" ] && printf -v "$1" '%s' "$ans"
  return 0
}

say "Backup settings (saved in $CONF)"
echo "Where should backups go? A folder on this Mac, an external drive (/Volumes/<name>/...)"
echo "or a mounted network share. Drag a folder from Finder into this window to type its path."
ask BACKUP_DEST "Backup folder"
BACKUP_DEST="${BACKUP_DEST/#\~/$HOME}"
ask KEEP_DAYS "Delete backups older than this many days"
ask KEEP_MIN "But always keep at least this many"
ask BACKUP_TIME "Time to back up each night (HH:MM)"
ask ELABFTW_DIR "eLabFTW folder (from install-elabftw.sh)"
[[ "$BACKUP_TIME" =~ ^([01]?[0-9]|2[0-3]):([0-5][0-9])$ ]] || die "Time must look like 02:30."
HOUR=$((10#${BACKUP_TIME%%:*})); MINUTE=$((10#${BACKUP_TIME##*:}))
[ -f "$ELABFTW_DIR/docker-compose.yml" ] || die "No eLabFTW install found in $ELABFTW_DIR (no docker-compose.yml)."
case "$BACKUP_DEST" in
  "$ELABFTW_DIR"/*) die "Put backups outside the eLabFTW folder." ;;
esac
mkdir -p "$BACKUP_DEST" || die "Cannot create $BACKUP_DEST."

umask 077
cat > "$CONF" <<CONF
# elmflex backup settings (install-backup.sh). Read by backup-elabftw.sh.
BACKUP_DEST="$BACKUP_DEST"
KEEP_DAYS=$KEEP_DAYS
KEEP_MIN=$KEEP_MIN
TEST_WEEKDAY=$TEST_WEEKDAY
ELABFTW_DIR="$ELABFTW_DIR"
BACKUP_TIME="$BACKUP_TIME"
CONF
umask 022

say "Installing the nightly backup ($LABEL, every day at $BACKUP_TIME)"
cp "$HERE/backup-elabftw.sh" "$HERE/restore-elabftw.sh" "$WORK_DIR/"
chmod +x "$WORK_DIR/backup-elabftw.sh" "$WORK_DIR/restore-elabftw.sh"
esc() { printf '%s' "$1" | sed -e 's/[&|]/\\&/g'; }
sed -e "s|@WORK_DIR@|$(esc "$WORK_DIR")|g" \
    -e "s|@LOG_DIR@|$(esc "$LOG_DIR")|g" \
    -e "s|@HOUR@|$HOUR|g" -e "s|@MINUTE@|$MINUTE|g" \
    "$HERE/$LABEL.plist" > "$PLIST"
plutil -lint "$PLIST" >/dev/null || die "The service file $PLIST is not valid."
launchctl bootout "gui/$(id -u)/$LABEL" 2>/dev/null || true
launchctl bootstrap "gui/$(id -u)" "$PLIST"
launchctl enable "gui/$(id -u)/$LABEL"

say "Making the first backup and testing that it restores (a few minutes)"
if bash "$WORK_DIR/backup-elabftw.sh" --test 2>&1 | tee -a "$LOG_DIR/backup.log"; then
  RESULT="The first backup worked and passed the restore test."
else
  RESULT="The first backup or its restore test FAILED: see above and $LOG_DIR/backup.log."
fi

cat <<MSG

$RESULT

Backups:   $BACKUP_DEST  (every night at $BACKUP_TIME; kept $KEEP_DAYS days, at least $KEEP_MIN)
Log:       $LOG_DIR/backup.log
Restore test: every Sunday after the backup.

  Back up now:         "$WORK_DIR/backup-elabftw.sh"
  List backups:        "$WORK_DIR/restore-elabftw.sh" --list
  Test a backup:       "$WORK_DIR/restore-elabftw.sh" --test [backup folder]
  Restore (replaces):  "$WORK_DIR/restore-elabftw.sh" [backup folder]

The menu-bar icon (install-health.sh) turns yellow if a backup fails or the
last one is more than 36 hours old.
MSG
