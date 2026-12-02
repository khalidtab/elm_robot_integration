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
#' @param verify_ssl Set `FALSE` for a local eLabFTW with a self-signed
#'   certificate. Env: `ELABFTW_VERIFY_SSL`.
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
                          verify_ssl = Sys.getenv("ELABFTW_VERIFY_SSL", "true") != "false") {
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
      verify_ssl = verify_ssl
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
