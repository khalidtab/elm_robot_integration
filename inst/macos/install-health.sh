#!/bin/bash
# Health indicator for the robot Mac.
#
#   bash install-health.sh
#
# Installs:
#   1. a LaunchAgent (org.elmflex.health) that every minute checks the
#      bridge, the picker, eLabFTW, the robot, the last backup and free disk
#      space. While the bridge is down it shows a banner on every eLabFTW
#      page of the team and a macOS notification, so nobody starts a run
#      that will not be logged;
#   2. a menu-bar icon (green / yellow / red) using SwiftBar, a small free
#      open-source menu-bar app (https://swiftbar.app). Installed with
#      Homebrew when available; otherwise you are shown where to get it.
# Run install-bridge.sh first. Safe to run again.
set -euo pipefail

HERE="$(cd "$(dirname "$0")" && pwd)"
LABEL="org.elmflex.health"
PLIST="$HOME/Library/LaunchAgents/$LABEL.plist"
WORK_DIR="$HOME/Library/Application Support/elmflex"
LOG_DIR="$HOME/Library/Logs/elmflex"
PLUGIN_DIR="$WORK_DIR/menubar"

say() { printf '\n==> %s\n' "$*"; }
die() { printf '\nERROR: %s\n' "$*" >&2; exit 1; }

RSCRIPT="$(command -v Rscript || true)"
for c in /usr/local/bin/Rscript /opt/homebrew/bin/Rscript /Library/Frameworks/R.framework/Resources/bin/Rscript; do
  [ -z "$RSCRIPT" ] && [ -x "$c" ] && RSCRIPT="$c"
done
[ -n "$RSCRIPT" ] || die "R is not installed."
RUN_SCRIPT="$("$RSCRIPT" -e 'cat(system.file("scripts", "run_health.R", package = "elmflex"))')"
[ -f "$RUN_SCRIPT" ] || die "run_health.R not found: update elmflex first (install-bridge.sh)."
mkdir -p "$WORK_DIR" "$LOG_DIR" "$PLUGIN_DIR" "$HOME/Library/LaunchAgents"

say "Installing the health check ($LABEL, every minute)"
esc() { printf '%s' "$1" | sed -e 's/[&|]/\\&/g'; }
sed -e "s|@RSCRIPT@|$(esc "$RSCRIPT")|" \
    -e "s|@RUN_SCRIPT@|$(esc "$RUN_SCRIPT")|" \
    -e "s|@WORK_DIR@|$(esc "$WORK_DIR")|" \
    -e "s|@LOG_DIR@|$(esc "$LOG_DIR")|g" \
    "$HERE/$LABEL.plist" > "$PLIST"
plutil -lint "$PLIST" >/dev/null || die "The service file $PLIST is not valid."
launchctl bootout "gui/$(id -u)/$LABEL" 2>/dev/null || true
launchctl bootstrap "gui/$(id -u)" "$PLIST"
launchctl enable "gui/$(id -u)/$LABEL"
[ -f "$HERE/elmflex-service.sh" ] && cp "$HERE/elmflex-service.sh" "$WORK_DIR/" && chmod +x "$WORK_DIR/elmflex-service.sh"

say "Installing the menu-bar icon"
cp "$HERE/elmflex.30s.sh" "$PLUGIN_DIR/"
chmod +x "$PLUGIN_DIR/elmflex.30s.sh"
APP=""
for a in /Applications/SwiftBar.app "$HOME/Applications/SwiftBar.app"; do [ -d "$a" ] && APP="$a"; done
if [ -z "$APP" ] && command -v brew >/dev/null; then
  brew install --cask swiftbar && APP=/Applications/SwiftBar.app
fi
if [ -n "$APP" ]; then
  defaults write com.ameba.SwiftBar PluginDirectory -string "$PLUGIN_DIR"
  defaults write com.ameba.SwiftBar SUHasLaunchedBefore -bool true
  osascript -e "tell application \"System Events\" to if not (exists login item \"SwiftBar\") then make login item at end with properties {path:\"$APP\", hidden:true}" >/dev/null 2>&1 \
    || echo "(Could not add SwiftBar to the login items; add it in System Settings > General > Login Items.)"
  pkill -x SwiftBar 2>/dev/null || true
  sleep 1
  open -a "$APP"
  ICON="The icon (green, yellow or red dot and \"Flex\") is in the menu bar."
else
  ICON="To get the menu-bar icon: install SwiftBar from https://swiftbar.app (or: brew install --cask swiftbar),
then run this script again."
fi

sleep 8
cat <<MSG

Health check installed. Every minute it writes:
  $WORK_DIR/health.json
and logs to $LOG_DIR/health.log.
$ICON

While the bridge is down, every eLabFTW page of the team shows a warning
banner (the team announcement) and macOS shows a notification. The banner
goes away by itself when the bridge is back.

Current state:
MSG
cat "$WORK_DIR/menubar.txt" 2>/dev/null | grep -v -E '^(---|Open|Checked)' | sed 's/ | .*//' || echo "(first check still running)"
