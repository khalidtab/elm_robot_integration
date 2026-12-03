#!/bin/bash
# Set up the elmflex bridge on the robot Mac and run it in the background.
#
#   bash install-bridge.sh                 # install elmflex from GitHub
#   bash install-bridge.sh elmflex_X.tar.gz  # or from a package file
#
# It:
#   1. installs the R packages the bridge needs, and elmflex;
#   2. asks for the eLabFTW address, API key and robot address and writes
#      them to ~/.Renviron (the key is typed hidden and never printed);
#   3. prepares eLabFTW: statuses, categories, the Opentrons Flex equipment
#      item, a practice protocol and practice samples (elmflex::elab_setup);
#   4. installs a LaunchAgent that starts the bridge at login, restarts it
#      if it stops, and logs to ~/Library/Logs/elmflex/bridge.log;
#   5. installs a second LaunchAgent for the sample picker, a web page at
#      http://localhost:3838 (this computer only) that the eLabFTW Flex
#      templates link to; it logs to ~/Library/Logs/elmflex/picker.log.
# Safe to run again; press Enter to keep a value already set.
# Until the Flex is here, leave the robot address as "simulator": the
# bridge then runs in practice mode with a simulated robot.
set -euo pipefail

HERE="$(cd "$(dirname "$0")" && pwd)"
PKG_FILE="${1:-}"
LABEL="org.elmflex.bridge"
PLIST="$HOME/Library/LaunchAgents/$LABEL.plist"
WORK_DIR="$HOME/Library/Application Support/elmflex"
LOG_DIR="$HOME/Library/Logs/elmflex"
RENV="$HOME/.Renviron"

say() { printf '\n==> %s\n' "$*"; }
die() { printf '\nERROR: %s\n' "$*" >&2; exit 1; }

# ---- R ------------------------------------------------------------------
RSCRIPT="$(command -v Rscript || true)"
for c in /usr/local/bin/Rscript /opt/homebrew/bin/Rscript /Library/Frameworks/R.framework/Resources/bin/Rscript; do
  [ -z "$RSCRIPT" ] && [ -x "$c" ] && RSCRIPT="$c"
done
[ -n "$RSCRIPT" ] || die "R is not installed. Install R for macOS from https://cran.r-project.org/bin/macosx/ and run this again."
echo "Using $RSCRIPT ($("$RSCRIPT" -e 'cat(R.version.string)'))"

say "Installing R packages"
"$RSCRIPT" -e '
  repos <- "https://cloud.r-project.org"
  need <- c("curl", "httr2", "jsonlite", "shiny", "DT", "readxl", "remotes")
  miss <- setdiff(need, rownames(installed.packages()))
  if (length(miss)) install.packages(miss, repos = repos)
  if (packageVersion("httr2") < "1.0.0") install.packages("httr2", repos = repos)
'
if [ -n "$PKG_FILE" ]; then
  "$RSCRIPT" -e "install.packages('$PKG_FILE', repos = NULL, type = 'source')"
else
  "$RSCRIPT" -e 'remotes::install_github("khalidtab/elm_robot_integration", upgrade = "never")'
fi
"$RSCRIPT" -e 'cat("elmflex", as.character(packageVersion("elmflex")), "installed\n")'
# Running services still hold the old package's files open (the picker
# then answers HTTP 500): restart any that are loaded.
for l in org.elmflex.bridge org.elmflex.picker; do
  launchctl print "gui/$(id -u)/$l" >/dev/null 2>&1 && launchctl kickstart -k "gui/$(id -u)/$l" && echo "Restarted $l" || true
done

# ---- settings in ~/.Renviron ---------------------------------------------
touch "$RENV"
chmod 600 "$RENV"
get() { grep -E "^$1=" "$RENV" | tail -1 | cut -d= -f2- || true; }
put() {
  grep -v -E "^$1=" "$RENV" > "$RENV.tmp" || true
  printf '%s=%s\n' "$1" "$2" >> "$RENV.tmp"
  mv "$RENV.tmp" "$RENV"
  chmod 600 "$RENV"
}
ask() { # name, prompt, default
  local cur def ans
  cur="$(get "$1")"; def="${cur:-$3}"
  read -r -p "$2 [$def]: " ans
  put "$1" "${ans:-$def}"
}

say "Settings (saved in $RENV)"
ask ELABFTW_URL "eLabFTW address" "https://localhost"
URL="$(get ELABFTW_URL)"
if [ -n "$(get ELABFTW_API_KEY)" ]; then
  read -r -s -p "eLabFTW API key (Read/Write) [keep the saved key]: " KEY; echo
else
  read -r -s -p "eLabFTW API key (Read/Write; typing is hidden): " KEY; echo
  [ -n "$KEY" ] || die "An API key is needed. Create one in eLabFTW under User panel > API keys."
fi
[ -n "$KEY" ] && put ELABFTW_API_KEY "$KEY"
unset KEY
case "$URL" in
  https://localhost*|https://127.0.0.1*) put ELABFTW_VERIFY_SSL false ;;  # self-signed certificate
  *) ask ELABFTW_VERIFY_SSL "Check the eLabFTW certificate (true, or false for self-signed)" "true" ;;
esac
DEF_TZ="$(readlink /etc/localtime 2>/dev/null | sed 's#.*/zoneinfo/##')"
ask ELABFTW_TZ "eLabFTW server time zone" "${DEF_TZ:-UTC}"
echo "Robot address: type 'simulator' for practice mode (no robot), or the Flex's address"
echo "on the USB link as shown in the Opentrons App (Devices > robot > Networking)."
ask FLEX_HOST "Robot address" "simulator"

# ---- check eLabFTW and prepare it ----------------------------------------
say "Checking eLabFTW and creating statuses, categories, equipment and practice items"
mkdir -p "$WORK_DIR" "$LOG_DIR"
(cd "$WORK_DIR" && "$RSCRIPT" -e '
  library(elmflex)
  cfg <- bridge_config(flex_host = "simulator")
  ok <- tryCatch({ elab_items(cfg, limit = 1); TRUE }, error = function(e) {
    message("Cannot reach eLabFTW at ", cfg$elab_url, ": ", conditionMessage(e)); FALSE })
  if (!ok) quit(status = 1)
  elab_setup(cfg)
') || die "eLabFTW setup failed (see above). Check the address and API key, then run this again."

# ---- background service ----------------------------------------------------
say "Installing the background service ($LABEL)"
RUN_SCRIPT="$("$RSCRIPT" -e 'cat(system.file("scripts", "run_bridge.R", package = "elmflex"))')"
[ -f "$RUN_SCRIPT" ] || die "run_bridge.R not found in the installed elmflex."
mkdir -p "$HOME/Library/LaunchAgents"
esc() { printf '%s' "$1" | sed -e 's/[&|]/\\&/g'; }
sed -e "s|@RSCRIPT@|$(esc "$RSCRIPT")|" \
    -e "s|@RUN_SCRIPT@|$(esc "$RUN_SCRIPT")|" \
    -e "s|@WORK_DIR@|$(esc "$WORK_DIR")|" \
    -e "s|@LOG_DIR@|$(esc "$LOG_DIR")|g" \
    "$HERE/org.elmflex.bridge.plist" > "$PLIST"
plutil -lint "$PLIST" >/dev/null || die "The service file $PLIST is not valid."
launchctl bootout "gui/$(id -u)/$LABEL" 2>/dev/null || true
launchctl bootstrap "gui/$(id -u)" "$PLIST"
launchctl enable "gui/$(id -u)/$LABEL"

say "Installing the sample picker service (org.elmflex.picker, http://localhost:3838)"
PLABEL="org.elmflex.picker"
PPLIST="$HOME/Library/LaunchAgents/$PLABEL.plist"
PICKER_SCRIPT="$("$RSCRIPT" -e 'cat(system.file("scripts", "run_picker.R", package = "elmflex"))')"
[ -f "$PICKER_SCRIPT" ] || die "run_picker.R not found in the installed elmflex."
sed -e "s|@RSCRIPT@|$(esc "$RSCRIPT")|" \
    -e "s|@RUN_SCRIPT@|$(esc "$PICKER_SCRIPT")|" \
    -e "s|@WORK_DIR@|$(esc "$WORK_DIR")|" \
    -e "s|@LOG_DIR@|$(esc "$LOG_DIR")|g" \
    "$HERE/org.elmflex.picker.plist" > "$PPLIST"
plutil -lint "$PPLIST" >/dev/null || die "The service file $PPLIST is not valid."
launchctl bootout "gui/$(id -u)/$PLABEL" 2>/dev/null || true
launchctl bootstrap "gui/$(id -u)" "$PPLIST"
launchctl enable "gui/$(id -u)/$PLABEL"
cp "$HERE/elmflex-service.sh" "$WORK_DIR/elmflex-service.sh"
chmod +x "$WORK_DIR/elmflex-service.sh"

sleep 5
# eLabFTW and the picker open by themselves at login, plus a "Flex Lab"
# shortcut on the Desktop and in the Dock; opens them now.
bash "$HERE/install-flexlab.sh" || echo "(Could not set up the Flex Lab shortcut; run install-flexlab.sh later.)"

MODE="robot at $(get FLEX_HOST)"
[ "$(get FLEX_HOST)" = "simulator" ] && MODE="PRACTICE MODE (simulated robot)"
cat <<MSG

The bridge is running in the background: $MODE.
  Log:      $LOG_DIR/bridge.log
  Picker:   http://localhost:3838 (log: $LOG_DIR/picker.log)
  Control:  "$WORK_DIR/elmflex-service.sh" status|log|restart|stop|start|practice|robot <address>|open|open-at-login on/off|uninstall

Next, on this Mac:
  bash "$HERE/install-health.sh"   menu-bar icon and an eLabFTW banner if the bridge stops
  bash "$HERE/install-backup.sh"   nightly backups of eLabFTW with a weekly restore test

So it survives a restart: turn on automatic login for this user
(System Settings > Users & Groups) and keep Docker Desktop set to start at sign-in.

Last log lines:
MSG
tail -5 "$LOG_DIR/bridge.log" 2>/dev/null || true
