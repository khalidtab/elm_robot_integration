# elmflex: eLabFTW ⇄ Opentrons Flex bridge

Pick samples in eLabFTW, run them on an Opentrons Flex, and get the robot's
progress and full run log written back into the eLabFTW experiment
automatically.

```
eLabFTW experiment                 bridge (R, on the Flex's computer)          Flex
 status "Ready for Flex"   ──────▶  sample sheet CSV + protocol .py  ──────▶  run created
 linked: 1 protocol item                                                       (you press Play)
         N sample items
 body: progress lines      ◀──────  polls every 15 s                 ◀──────  status, steps, errors
 attachments: CSV, run log
 status "Success" / "Fail"
```

**Also included:**

- **Protocol import:** protocols imported into the Opentrons App appear in
  eLabFTW as versioned Resources (file attached, pipettes, labware and
  parameters summarised). Each runtime parameter becomes an extra field.
- **Templates:** each protocol gets an experiment template. Parameter
  values set in the experiment are sent to the robot.
- **Run record:** the run time, tips and volumes, instrument serial
  numbers and calibration dates, labware offsets, recovered errors,
  eLabFTW steps, and robot output files such as plate reader results.
- **Flex equipment Resource:** bookable in the scheduler and booked by
  each run. It shows instruments, calibration dates, deck fixtures, run
  history and error lines from the robot log.
- **Inventory** (optional): sample container volumes are lowered by what
  the robot aspirated.
- **Easier sample input:** attach a plate layout spreadsheet (CSV or
  Excel: sample, well, volume) or paste it into the experiment; missing
  samples are created and linked and the layout's wells and volumes are
  used. Or scan barcodes into the experiment's *Sample barcodes* field.
- **Barcodes and the picker:** scan tubes in the picker to tick samples.
  On the robot Mac the picker runs all the time at
  `http://localhost:3838`, linked from every Flex template.
- **Runs started on the robot** (touchscreen or Opentrons App) get their
  own eLabFTW experiment, tagged `robot-started`, and are followed like
  any other run.
- **How-to steps** at the top of every Flex template.
- **Run time and progress:** the expected run time before Play, and a
  live *Progress* field ("45% done, about 8 min left") during the run.
- **Reagent prep sheet:** protocols list their reagents in
  `# REAGENT:` lines; each run gets the volumes to prepare for its
  samples (with 10% extra) and a printable checklist.
- **Class report:** `class_report()` writes a printable per-class or
  per-week report (per student, per protocol, consumables, every run);
  the bridge writes last week's every Monday, and the dashboard has a
  button for it.
- **Pre-run checks:** duplicate or impossible wells, bad volumes, and the
  robot's own analysis (pipette and tip ranges, well capacity, enough
  tips). A problem stops the run, is explained in the experiment and the
  student gets a comment.
- **Deck setup sheet:** a deck grid, labware list and plate map in the
  experiment and as a printable page, before Play.
- **Custom labware library:** labware definitions kept as eLabFTW
  Resources and sent to the Flex with the protocols that use them.
- **Run control from eLabFTW:** statuses *Pause Flex*, *Resume Flex* and
  *Stop Flex*; every action and milestone is logged as an eLabFTW step
  while the run goes.
- **Alerts:** comments (which notify the student) when a run pauses, the
  door opens, the robot needs help, or the run ends.
- **After the run:** RFC 3161 timestamp and lock, tips and plates
  counted down in a *Consumables* category, plate reader values written
  back to each sample, and a Shiny dashboard (`run_dashboard()`) of runs
  per student and protocol, failure rates, robot time and tips.

**Tutorial:** `vignette("elmflex-tutorial", package = "elmflex")`, or
[vignettes/elmflex-tutorial.Rmd](vignettes/elmflex-tutorial.Rmd).

## Robot Mac setup kit (no robot needed)

Everything for the Mac the Flex will plug into, in `inst/macos/`. It can
all be set up and rehearsed before the robot arrives.

1. **eLabFTW in Docker**, reachable only from this Mac at
   `https://localhost`: install Docker Desktop, then
   `bash inst/macos/install-elabftw.sh`. Register the first account
   (it becomes Sysadmin) and create a Read/Write API key.
2. **Bridge service**: install R, then `bash inst/macos/install-bridge.sh`.
   It installs elmflex, asks for the eLabFTW address, API key (typed
   hidden) and robot address, saves them in `~/.Renviron`, prepares
   eLabFTW (`elab_setup()`), and installs a LaunchAgent that starts the
   bridge at login, restarts it if it stops, and logs to
   `~/Library/Logs/elmflex/bridge.log`. A second LaunchAgent keeps the
   sample picker running at `http://localhost:3838` (log:
   `picker.log`). Turn on automatic login for the robot user so both
   come back after a restart.
3. **Practice mode**: leave the robot address as `simulator`. The bridge
   then drives a simulated Flex, so the whole eLabFTW flow can be
   rehearsed: start from the practice template, scan `PRACTICE-001`...,
   set *Ready for Flex*, watch the run being written back. Linking
   *Practice sample FAIL* rehearses a failed run. The practice protocol
   Resource has `practice_plate_layout.csv` attached: attach it to a
   practice experiment to rehearse the plate layout input (it creates
   *Practice sample NEW*). `elmflex::practice_robot_run()` rehearses a
   run started on the robot's touchscreen.
4. **When the Flex arrives**: run
   `~/Library/Application\ Support/elmflex/elmflex-service.sh robot <address>`
   (the address is in the Opentrons App). `elmflex-service.sh practice`
   switches back.
   `install-bridge.sh` also sets up a **Flex Lab** icon (Desktop and Dock)
   and opens eLabFTW and the picker in the browser after each login
   (`elmflex-service.sh open-at-login off` turns that off).
5. **Health indicator**: `bash inst/macos/install-health.sh`. A menu-bar
   dot (green / yellow / red, via SwiftBar) shows whether the bridge,
   picker, eLabFTW and backups are fine; while the bridge is down every
   eLabFTW page of the team shows a warning banner.
6. **Nightly backups**: `bash inst/macos/install-backup.sh`. Dumps the
   database and copies uploads and settings to a folder, drive or share,
   keeps 30 days, tests a restore every Sunday;
   `restore-elabftw.sh` restores.

Student accounts from a class list CSV: `class_accounts("class.csv")`
(dry run), then `class_accounts("class.csv", dry_run = FALSE)`.

`elab_setup()` can also be run on its own: it creates the statuses,
categories, the bookable *Opentrons Flex* equipment item and the practice
protocol, template and samples, and leaves anything that exists alone.
In R, `practice_mode()` runs the bridge with the simulator in the console.

## One-time setup

**eLabFTW** (Admin panel):

1. Experiment statuses: add **Ready for Flex** and **Running on Flex**
   (Success and Fail exist by default).
2. Resources: add a category **Flex protocol**. Create one item per protocol
   and attach its `.py` file. An example lives in
   `inst/protocols/sample_transfer.py`.
3. Sample items can carry extra fields. `Well` places a sample; any other
   field (e.g. `Volume (uL)`) becomes a CSV column the protocol can read.
   Samples without a `Well` fill A1, B1, … H12 in order.
4. Create an API key with read/write access (User panel > API keys).

**Protocols** must declare a CSV runtime parameter called `samples`
(robot software 8.0+):

```python
def add_parameters(parameters):
    parameters.add_csv_file(variable_name="samples", display_name="Sample sheet")
```

**Bridge computer** (the one the Flex is plugged into by USB):

```r
# install.packages(c("httr2", "jsonlite", "shiny", "DT"))
remotes::install_github("khalidtab/elm_robot_integration")
```

`~/.Renviron`:

```
ELABFTW_URL=https://your-elabftw
ELABFTW_API_KEY=xxxx
FLEX_HOST=169.254.x.x        # robot address on the USB link, shown in the Opentrons App
# ELABFTW_VERIFY_SSL=false   # only for a local eLabFTW with a self-signed certificate
```

Check both ends: `cfg <- elmflex::bridge_config(); elmflex::flex_health(cfg)`.

## Daily use

Start the bridge and leave it running:

```r
elmflex::bridge_run()
```

Then either:

- **In eLabFTW:** create an experiment from the protocol's *Flex:*
  template, add the samples (attach or paste a plate layout, scan
  barcodes into *Sample barcodes*, or link them), save, switch to view
  mode and set status to *Ready for Flex*; or
- **In the picker:** `elmflex::run_picker()`, tick samples, choose the
  protocol, press *Send to robot*.

Within 15 s the bridge checks the experiment and the run appears on the
robot. Check the deck against the attached setup sheet and press **Play**
on the touchscreen (set `bridge_config(auto_play = TRUE)` to skip this).
The experiment then gets:

- the sample sheet attached and a sample table in the body,
- a timestamped line for each robot status change, each failed step, and
  every 25 steps,
- at the end, the full command log as `flex_run_<id>.json`, a summary line,
  and status *Success* or *Fail*.

If the pre-run checks find a problem (two samples in one well, too much
liquid for a well, too few tips, ...), the reason is written into the
experiment and it is set to *Need to be redone*. If it can't be sent for
another reason (no protocol linked, robot unreachable), it is set to
*Fail*. Either way, fix it and set *Ready for Flex* again. When the run
ends, the experiment is timestamped and locked.

## Not yet checked against real systems

The eLabFTW side has been run end to end against eLabFTW 6.1.1 with a mock
robot. The Flex side follows the robot-server 8.x docs and is
tested against in-memory fakes (`tests/testthat/helper-fake.R`). Spots
marked `GUESS` in the code still need confirming against real systems.
They are listed at the end of the tutorial. Each one fails safely: the
bridge logs the problem and carries on.

## Development

```r
devtools::test()
```
