#' Bridge configuration
#'
#' Reads settings from arguments, falling back to environment variables (put
#' them in `.Renviron` on the computer the Flex is plugged into).
#'
#' @param elab_url Base URL of eLabFTW, e.g. `https://localhost:443`.
#'   Env: `ELABFTW_URL`.
#' @param elab_key eLabFTW API key (read/write). Env: `ELABFTW_API_KEY`.
#' @param flex_host Address of the Flex. Over USB the robot appears as a wired
#'   network link with its own address; copy it from the Opentrons App.
#'   Env: `FLEX_HOST`.
#' @param flex_port Robot HTTP API port. Env: `FLEX_PORT`, default 31950.
#' @param status_ready,status_running,status_done,status_failed Experiment
#'   status names in eLabFTW that drive the bridge. They must exist in your
#'   team's status list.
#' @param protocol_category eLabFTW Resource category that holds Flex protocol
#'   files. A linked item in this category is the protocol; every other linked
#'   item is a sample.
#' @param csv_param Name of the CSV runtime parameter in the protocol
#'   (`parameters.add_csv_file(variable_name = ...)`).
#' @param auto_play If `FALSE` (default) the run is created and waits for the
#'   operator to press Play on the robot touchscreen.
#' @param state_file Where the bridge remembers what it already logged.
#' @param protocols_dir Folder scanned for protocols to import into eLabFTW
#'   (see [protocol_sync()]). Default: the Opentrons App's protocol folder.
#'   Env: `OPENTRONS_PROTOCOLS_DIR`.
#' @param sync_protocols Import new and changed protocols every
#'   `sync_every` seconds.
#' @param sync_every Seconds between protocol imports.
#' @param make_templates Keep an experiment template per protocol.
#' @param run_record Write a run summary and steps into the experiment.
#' @param output_files Attach files the run wrote on the robot.
#' @param equipment Keep a Flex equipment Resource up to date and link it to
#'   each experiment.
#' @param equipment_category,equipment_title Category and title of that
#'   Resource.
#' @param snapshot_every Hours between robot status snapshots.
#' @param book_robot Book the equipment Resource in the eLabFTW scheduler for
#'   each run.
#' @param booking_minutes Length of a new booking; it is shortened to the
#'   real end time when the run finishes.
#' @param update_inventory Subtract aspirated volumes from the samples'
#'   eLabFTW containers after a run (off by default).
#' @param sample_labware Label, load name or slot of the sample labware in
#'   the protocol, used by the inventory update.
#' @param elab_tz Time zone of the eLabFTW server. eLabFTW ignores UTC
#'   offsets in booking times, so they are sent as wall time in this zone.
#'   Env: `ELABFTW_TZ`, default this computer's zone.
#' @param barcode_field Extra field holding a sample's barcode.
#' @param plate_barcode_field Experiment extra field for a plate barcode.
#' @param barcodes_field Experiment extra field where students scan or paste
#'   sample barcodes (separated by commas, spaces or new lines); the bridge
#'   links the matching samples before the run (see [sample_input()]).
#' @param sample_category Item category for samples the bridge creates from
#'   a plate layout.
#' @param progress Estimate the run time before sending (see
#'   [estimate_run()]) and keep a "Progress" field ("45\% done, about 8 min
#'   left") up to date while the run goes.
#' @param reagent_overage Extra fraction of each reagent on the reagent prep
#'   sheet (see [reagent_plan()]); 0.1 makes 10\% more.
#' @param report_dir Folder for the weekly class report (see
#'   [class_report()]); `""` turns the weekly report off. Default from
#'   `ELMFLEX_REPORT_DIR`, else `~/elmflex-reports` (a `reports` folder
#'   next to `state_file` when that is an absolute path elsewhere).
#' @param capture_robot_runs Give runs started on the robot (touchscreen or
#'   Opentrons App) an eLabFTW experiment and follow them (see
#'   [bridge_capture()]).
#' @param picker_url Address of the always-on sample picker (see
#'   [run_picker()]), linked from Flex templates and the team announcement
#'   by [elab_setup()]. `""` leaves the link out. Default from
#'   `ELMFLEX_PICKER_URL`, else `http://localhost:3838`.
#' @param verify_ssl Set `FALSE` for a local eLabFTW with a self-signed
#'   certificate. Env: `ELABFTW_VERIFY_SSL`.
#' @param status_fix Status an experiment gets when the pre-run checks stop
#'   it (eLabFTW's own "Need to be redone" by default).
#' @param status_pause,status_resume,status_stop Statuses a student sets to
#'   pause, resume or stop a running Flex run from eLabFTW. The bridge acts,
#'   logs it and sets the status back to `status_running`.
#' @param pre_run_checks Check the sample sheet and the robot's analysis
#'   (wells, volumes, tips) before a run is created; see [prerun_checks()].
#' @param analysis_wait Seconds to wait for the robot to analyse the
#'   protocol with the real sample sheet before checking it.
#' @param deck_sheet Attach a printable deck setup sheet and plate map.
#' @param labware_category Resource category of the custom labware library.
#' @param labware_dir Folder of custom labware definitions to import, see
#'   [labware_sync()]. Env: `OPENTRONS_LABWARE_DIR`.
#' @param sync_labware Import new and changed labware definitions with the
#'   protocols.
#' @param live_steps Add eLabFTW steps while the run goes (start, deck
#'   loaded, protocol comments, pauses, failures, control actions) rather
#'   than only at the end.
#' @param max_comment_steps At most this many protocol comments become steps.
#' @param alerts Leave an eLabFTW comment (which notifies the experiment's
#'   owner) when a run pauses, needs help, fails, stops or finishes.
#' @param timestamp_after,lock_after RFC 3161 timestamp and lock the
#'   experiment when its run ends. Timestamping needs a timestamp authority
#'   set up by the eLabFTW sysadmin.
#' @param track_consumables Count down tips and labware in the
#'   `consumables_category` Resources after each run; see
#'   [consumables_update()].
#' @param consumables_category Resource category of consumables.
#' @param results_dir Folder the bridge watches for plate reader exports;
#'   see [results_watch()]. Empty turns it off. Env: `ELMFLEX_RESULTS_DIR`.
#' @param run_log CSV file with one row per finished run, read by the
#'   dashboard ([run_dashboard()]). Default: next to `state_file`.
#' @return A list of class `elmflex_config`.
#' @export
bridge_config <- function(elab_url = Sys.getenv("ELABFTW_URL"),
                          elab_key = Sys.getenv("ELABFTW_API_KEY"),
                          flex_host = Sys.getenv("FLEX_HOST"),
                          flex_port = as.integer(Sys.getenv("FLEX_PORT", "31950")),
                          status_ready = "Ready for Flex",
                          status_running = "Running on Flex",
                          status_done = "Success",
                          status_failed = "Fail",
                          protocol_category = "Flex protocol",
                          csv_param = "samples",
                          auto_play = FALSE,
                          state_file = "bridge_state.rds",
                          protocols_dir = default_protocols_dir(),
                          sync_protocols = TRUE,
                          sync_every = 300,
                          make_templates = TRUE,
                          run_record = TRUE,
                          output_files = TRUE,
                          equipment = TRUE,
                          equipment_category = "Equipment",
                          equipment_title = "Opentrons Flex",
                          snapshot_every = 24,
                          book_robot = TRUE,
                          booking_minutes = 60,
                          update_inventory = FALSE,
                          sample_labware = "Samples",
                          elab_tz = Sys.getenv("ELABFTW_TZ", Sys.timezone()),
                          barcode_field = "Barcode",
                          plate_barcode_field = "Plate barcode",
                          barcodes_field = "Sample barcodes",
                          sample_category = "Sample",
                          capture_robot_runs = TRUE,
                          progress = TRUE,
                          reagent_overage = 0.1,
                          report_dir = Sys.getenv("ELMFLEX_REPORT_DIR", default_report_dir(state_file)),
                          picker_url = Sys.getenv("ELMFLEX_PICKER_URL", "http://localhost:3838"),
                          verify_ssl = Sys.getenv("ELABFTW_VERIFY_SSL", "true") != "false",
                          status_fix = "Need to be redone",
                          status_pause = "Pause Flex",
                          status_resume = "Resume Flex",
                          status_stop = "Stop Flex",
                          pre_run_checks = TRUE,
                          analysis_wait = 60,
                          deck_sheet = TRUE,
                          labware_category = "Flex labware",
                          labware_dir = default_labware_dir(),
                          sync_labware = TRUE,
                          live_steps = TRUE,
                          max_comment_steps = 20,
                          alerts = TRUE,
                          timestamp_after = TRUE,
                          lock_after = TRUE,
                          track_consumables = TRUE,
                          consumables_category = "Consumables",
                          results_dir = Sys.getenv("ELMFLEX_RESULTS_DIR"),
                          run_log = sub("[^/\\\\]*$", "runs_log.csv", state_file)) {
  if (!nzchar(elab_url)) stop("Set ELABFTW_URL or pass `elab_url`.", call. = FALSE)
  if (!nzchar(elab_key)) stop("Set ELABFTW_API_KEY or pass `elab_key`.", call. = FALSE)
  if (!nzchar(flex_host)) stop("Set FLEX_HOST or pass `flex_host`.", call. = FALSE)
  structure(
    list(
      elab_url = sub("/+$", "", elab_url),
      elab_key = elab_key,
      flex_url = sprintf("http://%s:%d", flex_host, flex_port),
      status_ready = status_ready,
      status_running = status_running,
      status_done = status_done,
      status_failed = status_failed,
      protocol_category = protocol_category,
      csv_param = csv_param,
      auto_play = auto_play,
      state_file = state_file,
      protocols_dir = protocols_dir,
      sync_protocols = sync_protocols,
      sync_every = sync_every,
      make_templates = make_templates,
      run_record = run_record,
      output_files = output_files,
      equipment = equipment,
      equipment_category = equipment_category,
      equipment_title = equipment_title,
      snapshot_every = snapshot_every,
      book_robot = book_robot,
      booking_minutes = booking_minutes,
      update_inventory = update_inventory,
      sample_labware = sample_labware,
      elab_tz = elab_tz,
      barcode_field = barcode_field,
      plate_barcode_field = plate_barcode_field,
      barcodes_field = barcodes_field,
      sample_category = sample_category,
      picker_url = picker_url,
      capture_robot_runs = capture_robot_runs,
      progress = progress,
      reagent_overage = reagent_overage,
      verify_ssl = verify_ssl,
      status_fix = status_fix,
      status_pause = status_pause,
      status_resume = status_resume,
      status_stop = status_stop,
      pre_run_checks = pre_run_checks,
      analysis_wait = analysis_wait,
      deck_sheet = deck_sheet,
      labware_category = labware_category,
      labware_dir = labware_dir,
      sync_labware = sync_labware,
      live_steps = live_steps,
      max_comment_steps = max_comment_steps,
      alerts = alerts,
      timestamp_after = timestamp_after,
      lock_after = lock_after,
      track_consumables = track_consumables,
      consumables_category = consumables_category,
      results_dir = results_dir,
      run_log = run_log,
      report_dir = report_dir
    ),
    class = "elmflex_config"
  )
}

#' @export
print.elmflex_config <- function(x, ...) {
  x$elab_key <- "<hidden>"
  cat("<elmflex_config>\n")
  utils::str(unclass(x), give.head = FALSE)
  invisible(x)
}

# Reports go in ~/elmflex-reports, not wherever R happened to start. A
# state file given with a full path (tests, a second bridge) keeps its
# reports next to it.
default_report_dir <- function(state_file) {
  if (grepl("^(/|~|[A-Za-z]:)", state_file) && !startsWith(path.expand(state_file), path.expand("~/"))) {
    return(sub("[^/\\\\]*$", "reports", state_file))
  }
  path.expand("~/elmflex-reports")
}
