#!/bin/bash
# Open the Flex lab pages in the browser: eLabFTW and the sample picker.
#
#   open-flex-lab.sh           wait (up to 30 s) until they answer, then open
#   open-flex-lab.sh --login   the same at login, unless turned off; waits up
#                              to 10 min, since Docker and eLabFTW start slowly
#
# The "Flex Lab" shortcut (Desktop and Dock) runs it, and so does the
# LaunchAgent org.elmflex.open at each login. A page the browser already
# shows (Safari, Orion, Chrome, Edge, Brave, Arc, Vivaldi) is not opened again. Turn the login opening off or on with
#   elmflex-service.sh open-at-login off|on
#
# Settings: ~/Library/Application Support/elmflex/flexlab.conf
#   OPEN_AT_LOGIN=yes          open at login (default yes)
#   EXTRA_URLS="url1 url2"     more pages to open, e.g. the scheduler
# eLabFTW's address comes from ELABFTW_URL in ~/.Renviron (default
# https://localhost), the picker's port from ELMFLEX_PICKER_PORT (3838).
set -u

WORK_DIR="${ELMFLEX_DIR:-$HOME/Library/Application Support/elmflex}"
CONF="$WORK_DIR/flexlab.conf"
RENV="${ELMFLEX_RENVIRON:-$HOME/.Renviron}"
OPEN_AT_LOGIN=yes; EXTRA_URLS=""
# shellcheck disable=SC1090
[ -f "$CONF" ] && . "$CONF"
renv() { grep -E "^$1=" "$RENV" 2>/dev/null | tail -1 | cut -d= -f2- | sed -e 's/^"//' -e 's/"$//'; }

ELAB="$(renv ELABFTW_URL)"; ELAB="${ELAB:-https://localhost}"; ELAB="${ELAB%/}"
PORT="$(renv ELMFLEX_PICKER_PORT)"; PORT="${PORT:-3838}"
PICKER="http://localhost:$PORT"
WAIT=30
POLL="${ELMFLEX_OPEN_POLL:-5}"

if [ "${1:-}" = "--login" ]; then
  case "$OPEN_AT_LOGIN" in
    yes|true|on|1) ;;
    *) echo "Opening at login is turned off ($CONF)."; exit 0 ;;
  esac
  WAIT="${ELMFLEX_OPEN_WAIT:-600}"
else
  WAIT="${ELMFLEX_OPEN_WAIT:-$WAIT}"
fi

say() { printf '[%s] %s\n' "$(date '+%Y-%m-%d %H:%M:%S')" "$*"; }
answers() { curl -sk -o /dev/null -m 5 "$1"; }

# Picker only when its service is installed (or it already answers).
URLS=("$ELAB")
if [ -f "$HOME/Library/LaunchAgents/org.elmflex.picker.plist" ] || answers "$PICKER"; then URLS+=("$PICKER"); fi

waited=0
for u in "${URLS[@]}"; do
  until answers "$u"; do
    if [ "$waited" -ge "$WAIT" ]; then
      say "$u is not answering after ${WAIT}s; opening it anyway."
      break
    fi
    sleep "$POLL"; waited=$((waited + POLL))
  done
done
# Extra pages are opened as they are, without waiting.
for u in $EXTRA_URLS; do URLS+=("$u"); done

# Addresses the running browsers already show. Browsers that answer
# AppleScript are asked (Safari, Orion, Chrome, Edge, Brave, Arc, Vivaldi,
# Chromium); Firefox cannot be, so its tabs may open twice. macOS asks once
# whether this may control each browser. Every question gives up after 10 s,
# so an unanswered prompt (at login, say) never holds things up.
BROWSERS=("Safari" "Safari Technology Preview" "Orion" "Orion RC" "Google Chrome" "Microsoft Edge"
          "Brave Browser" "Arc" "Vivaldi" "Chromium")
with_timeout() { # seconds, command...
  local secs="$1"; shift
  "$@" & local pid=$!
  ( sleep "$secs"; kill "$pid" 2>/dev/null ) & local guard=$!
  wait "$pid" 2>/dev/null; local st=$?
  kill "$guard" 2>/dev/null; wait "$guard" 2>/dev/null
  return $st
}
open_tabs() {
  local app
  for app in "${BROWSERS[@]}"; do
    pgrep -x "$app" >/dev/null 2>&1 || continue
    with_timeout 10 osascript -e "with timeout of 8 seconds" \
      -e "tell application \"$app\" to get URL of every tab of every window" -e "end timeout" 2>/dev/null
    echo
  done | tr ',' '\n' | sed -e 's/^ *//'
}
TABS="$(open_tabs)"
# eLabFTW pages (login.php, experiments.php ...) count as eLabFTW being open.
showing() {
  local base="${1%/}"
  printf '%s\n' "$TABS" | grep -q -F "$base"
}

for u in "${URLS[@]}"; do
  if showing "$u"; then
    say "Already open: $u"
  else
    say "Opening $u"
    open "$u"
  fi
done
