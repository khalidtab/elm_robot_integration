#!/bin/bash
# Control the elmflex background services: the bridge and the sample
# picker (http://localhost:3838). restart, stop, start and uninstall act on
# both.
#   elmflex-service.sh status            is it running? last log lines
#   elmflex-service.sh log               follow the log (Ctrl+C to stop watching)
#   elmflex-service.sh restart           restart (after changing ~/.Renviron)
#   elmflex-service.sh stop | start      stop until next login / start again
#   elmflex-service.sh practice          switch to the simulated robot
#   elmflex-service.sh robot <address>   switch to the real Flex at <address>
#   elmflex-service.sh open              open eLabFTW and the picker in the browser
#   elmflex-service.sh open-at-login on|off   open them by themselves at login (default on)
#   elmflex-service.sh uninstall         remove the service (keeps settings)
set -euo pipefail
LABEL="org.elmflex.bridge"
PLIST="$HOME/Library/LaunchAgents/$LABEL.plist"
LOG="$HOME/Library/Logs/elmflex/bridge.log"
PLABEL="org.elmflex.picker"
PPLIST="$HOME/Library/LaunchAgents/$PLABEL.plist"
PLOG="$HOME/Library/Logs/elmflex/picker.log"
RENV="$HOME/.Renviron"
WORK="$HOME/Library/Application Support/elmflex"
DOMAIN="gui/$(id -u)"

set_host() {
  grep -v -E '^FLEX_HOST=' "$RENV" > "$RENV.tmp" || true
  echo "FLEX_HOST=$1" >> "$RENV.tmp"
  mv "$RENV.tmp" "$RENV"; chmod 600 "$RENV"
}
restart() {
  launchctl kickstart -k "$DOMAIN/$LABEL"
  [ -f "$PPLIST" ] && launchctl kickstart -k "$DOMAIN/$PLABEL" 2>/dev/null || true
  echo "Restarted."
}

case "${1:-status}" in
  status)
    if launchctl print "$DOMAIN/$LABEL" >/dev/null 2>&1; then
      launchctl print "$DOMAIN/$LABEL" | grep -E '^\s*(state|pid|last exit code) =' || true
    else
      echo "Not loaded. Run: launchctl bootstrap $DOMAIN \"$PLIST\""
    fi
    echo "Robot: $(grep -E '^FLEX_HOST=' "$RENV" | tail -1 | cut -d= -f2-)"
    echo "--- last log lines ($LOG)"; tail -15 "$LOG" 2>/dev/null || echo "(no log yet)"
    HEALTH="$HOME/Library/Application Support/elmflex/menubar.txt"
    if [ -f "$HEALTH" ]; then
      echo "--- health check (every minute; install-health.sh)"
      grep -v -E '^(---|Open eLabFTW)' "$HEALTH" | sed 's/ | .*//' || true
    fi
    if [ -f "$PPLIST" ]; then
      if curl -s -m 3 -o /dev/null "http://localhost:${ELMFLEX_PICKER_PORT:-3838}"; then
        echo "Sample picker: running at http://localhost:${ELMFLEX_PICKER_PORT:-3838}"
      else
        echo "Sample picker: not answering. Last lines of $PLOG:"; tail -5 "$PLOG" 2>/dev/null || true
      fi
    fi ;;
  log) tail -n 50 -f "$LOG" ;;
  restart) restart ;;
  stop)
    launchctl bootout "$DOMAIN/$PLABEL" 2>/dev/null || true
    launchctl bootout "$DOMAIN/$LABEL" && echo "Stopped (starts again at next login, or run: $0 start)." ;;
  start)
    [ -f "$PPLIST" ] && launchctl bootstrap "$DOMAIN" "$PPLIST" 2>/dev/null || true
    launchctl bootstrap "$DOMAIN" "$PLIST" && echo "Started." ;;
  practice) set_host simulator; restart; echo "Now in practice mode (simulated robot)." ;;
  robot)
    [ -n "${2:-}" ] || { echo "Usage: $0 robot <address shown in the Opentrons App>"; exit 1; }
    if ! curl -s -m 5 -H 'Opentrons-Version: *' "http://$2:31950/health" >/dev/null; then
      echo "Warning: no answer from the Flex at $2:31950. Switching anyway; check the USB cable and address."
    fi
    set_host "$2"; restart; echo "Now using the Flex at $2." ;;
  open) bash "$WORK/open-flex-lab.sh" ;;
  open-at-login)
    case "${2:-}" in
      on|off) ;;
      *) echo "Usage: $0 open-at-login on|off"; exit 1 ;;
    esac
    v=yes; [ "$2" = off ] && v=no
    touch "$WORK/flexlab.conf"
    grep -v -E '^OPEN_AT_LOGIN=' "$WORK/flexlab.conf" > "$WORK/flexlab.conf.tmp" || true
    echo "OPEN_AT_LOGIN=$v" >> "$WORK/flexlab.conf.tmp"
    mv "$WORK/flexlab.conf.tmp" "$WORK/flexlab.conf"
    echo "eLabFTW and the picker will $([ "$v" = no ] && echo "no longer ")open by themselves at login." ;;
  uninstall)
    launchctl bootout "$DOMAIN/$LABEL" 2>/dev/null || true
    launchctl bootout "$DOMAIN/$PLABEL" 2>/dev/null || true
    rm -f "$PLIST" "$PPLIST" "$HOME/Library/LaunchAgents/org.elmflex.open.plist"
    echo "Services removed. Settings in $RENV and logs in $LOG are kept." ;;
  *) sed -n 2,14p "$0"; exit 1 ;;
esac
