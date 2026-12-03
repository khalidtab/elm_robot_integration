#!/bin/bash
# <xbar.title>elmflex: Flex ready?</xbar.title>
# <xbar.desc>Shows whether the elmflex bridge, picker, eLabFTW and backups are fine.</xbar.desc>
# <swiftbar.hideRunInTerminal>true</swiftbar.hideRunInTerminal>
# <swiftbar.hideLastUpdated>true</swiftbar.hideLastUpdated>
# <swiftbar.hideDisablePlugin>true</swiftbar.hideDisablePlugin>
# <swiftbar.hideSwiftBar>false</swiftbar.hideSwiftBar>
#
# SwiftBar (or xbar) menu-bar plugin, refreshed every 30 s. It only shows
# what the health check (LaunchAgent org.elmflex.health) last wrote, and
# warns when that check itself has stopped.
DIR="${ELMFLEX_DIR:-$HOME/Library/Application Support/elmflex}"
TXT="$DIR/menubar.txt"
SVC="$DIR/elmflex-service.sh"
LOGS="$HOME/Library/Logs/elmflex"

now=$(date +%s)
mtime=$(stat -f %m "$TXT" 2>/dev/null || echo 0)
if [ ! -f "$TXT" ] || [ $((now - mtime)) -gt 300 ]; then
  echo "⚪ Flex ? | size=13"
  echo "---"
  echo "The health check has not run for 5 minutes."
  echo "Restart it | bash=/bin/launchctl param1=kickstart param2=-k param3=gui/$(id -u)/org.elmflex.health terminal=false refresh=true"
else
  cat "$TXT"
fi
echo "---"
[ -x "$SVC" ] && echo "Restart bridge | bash='$SVC' param1=restart terminal=false refresh=true"
[ -x "$DIR/backup-elabftw.sh" ] && echo "Back up now | bash='$DIR/backup-elabftw.sh' terminal=true"
echo "Bridge log | bash=/usr/bin/open param1=-a param2=Console param3='$LOGS/bridge.log' terminal=false"
echo "Health log | bash=/usr/bin/open param1=-a param2=Console param3='$LOGS/health.log' terminal=false"
echo "Refresh | refresh=true"
