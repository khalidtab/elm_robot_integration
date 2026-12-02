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
- **Barcodes:** scan tubes in the picker to tick samples.

**Tutorial:** `vignette("elmflex-tutorial", package = "elmflex")`, or
[vignettes/elmflex-tutorial.Rmd](vignettes/elmflex-tutorial.Rmd).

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

- **In eLabFTW:** create an experiment, link the protocol item and the sample
  items, set status to *Ready for Flex*; or
- **In the picker:** `elmflex::run_picker()`, tick samples, choose the
  protocol, press *Send to robot*.

Within 15 s the run appears on the robot. Check the deck and press **Play**
on the touchscreen (set `bridge_config(auto_play = TRUE)` to skip this).
The experiment then gets:

- the sample sheet attached and a sample table in the body,
- a timestamped line for each robot status change, each failed step, and
  every 25 steps,
- at the end, the full command log as `flex_run_<id>.json`, a summary line,
  and status *Success* or *Fail*.

If an experiment can't be sent (no protocol linked, two samples in one
well, robot unreachable), the reason is written into it and it is set to
*Fail*; fix it and set *Ready for Flex* again.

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
