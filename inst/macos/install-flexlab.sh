#!/bin/bash
# Make the Flex lab pages open by themselves.
#
#   bash install-flexlab.sh            (install-bridge.sh runs this at its end)
#   bash install-flexlab.sh --no-open  install without opening the pages now
#
# Installs:
#   1. open-flex-lab.sh, which opens eLabFTW and the sample picker in the
#      browser once they answer, skipping pages Safari or Chrome already show;
#   2. a LaunchAgent (org.elmflex.open) that runs it at each login. On by
#      default; turn it off or on with: elmflex-service.sh open-at-login off|on
#   3. a "Flex Lab" app (in ~/Applications, with a shortcut on the Desktop and
#      in the Dock) that opens the pages when clicked.
# Then it opens the pages. Safe to run again.
set -euo pipefail

HERE="$(cd "$(dirname "$0")" && pwd)"
LABEL="org.elmflex.open"
PLIST="$HOME/Library/LaunchAgents/$LABEL.plist"
WORK_DIR="$HOME/Library/Application Support/elmflex"
LOG_DIR="$HOME/Library/Logs/elmflex"
APP="$HOME/Applications/Flex Lab.app"
OPENER="$WORK_DIR/open-flex-lab.sh"

say() { printf '\n==> %s\n' "$*"; }
die() { printf '\nERROR: %s\n' "$*" >&2; exit 1; }
mkdir -p "$WORK_DIR" "$LOG_DIR" "$HOME/Library/LaunchAgents" "$HOME/Applications"

cp "$HERE/open-flex-lab.sh" "$OPENER"
chmod +x "$OPENER"
[ -f "$WORK_DIR/flexlab.conf" ] || cat > "$WORK_DIR/flexlab.conf" <<'CONF'
# Flex Lab pages (open-flex-lab.sh).
# Open eLabFTW and the picker in the browser at login: yes or no.
OPEN_AT_LOGIN=yes
# More pages to open, separated by spaces, e.g. "https://localhost/team.php?tab=1"
EXTRA_URLS=""
CONF

say "Opening the Flex lab pages at each login ($LABEL)"
esc() { printf '%s' "$1" | sed -e 's/[&|]/\\&/g'; }
sed -e "s|@WORK_DIR@|$(esc "$WORK_DIR")|g" -e "s|@LOG_DIR@|$(esc "$LOG_DIR")|g" \
    "$HERE/$LABEL.plist" > "$PLIST"
plutil -lint "$PLIST" >/dev/null || die "The service file $PLIST is not valid."
# launchd loads it at the next login. It is not loaded now: that would open
# the pages a second time while this script opens them below.
launchctl bootout "gui/$(id -u)/$LABEL" 2>/dev/null || true
launchctl enable "gui/$(id -u)/$LABEL" 2>/dev/null || true

say "Making the Flex Lab app and its Desktop and Dock shortcuts"
rm -rf "$APP"
osacompile -o "$APP" -e "do shell script quoted form of \"$OPENER\" & \" >> \" & quoted form of \"$LOG_DIR/open.log\" & \" 2>&1 &\"" \
  || die "Could not make $APP."
# The app's icon: the Safari compass if there is one, else the default.
ICON="/Applications/Safari.app/Contents/Resources/AppIcon.icns"
[ -f "$ICON" ] && cp "$ICON" "$APP/Contents/Resources/applet.icns" && touch "$APP"
osascript >/dev/null 2>&1 <<OSA || echo "(Could not put a shortcut on the Desktop; drag $APP there yourself.)"
tell application "Finder"
  if exists alias file "Flex Lab" of desktop then delete alias file "Flex Lab" of desktop
  make alias file to POSIX file "$APP" at desktop
  set name of result to "Flex Lab"
end tell
OSA
if ! defaults read com.apple.dock persistent-apps 2>/dev/null | grep -q "Flex%20Lab.app"; then
  defaults write com.apple.dock persistent-apps -array-add \
    "<dict><key>tile-data</key><dict><key>file-data</key><dict><key>_CFURLString</key><string>file://${APP// /%20}/</string><key>_CFURLStringType</key><integer>15</integer></dict></dict></dict>"
  killall Dock 2>/dev/null || true
fi

if [ "${1:-}" != "--no-open" ]; then
  say "Opening eLabFTW and the picker"
  bash "$OPENER" || true
fi

cat <<MSG

Done. eLabFTW and the sample picker now open by themselves after each
login (once they answer), and the "Flex Lab" icon on the Desktop and in the
Dock opens them any time.
  Turn the login opening off:  "$WORK_DIR/elmflex-service.sh" open-at-login off
  Settings:                    $WORK_DIR/flexlab.conf
MSG
