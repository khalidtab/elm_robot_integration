# More Opentrons Flex robot HTTP API calls (robot software 8.x). Endpoint
# groups are listed in the robot's HTTP API reference. Lines marked GUESS
# need checking on a real robot.

#' Protocols stored on the robot
#' @param cfg A [bridge_config()].
#' @return List of protocol records (`id`, `files`, `metadata`,
#'   `analysisSummaries`, ...).
#' @export
flex_protocols <- function(cfg) flex_data(flex_req(cfg, "protocols"))

#' Latest completed analysis of a protocol on the robot
#'
#' The analysis lists pipettes, labware, modules, liquids and runtime
#' parameters.
#' @param cfg A [bridge_config()].
#' @param protocol_id Robot protocol id.
#' @export
flex_protocol_analysis <- function(cfg, protocol_id) {
  an <- flex_data(flex_req(cfg, "protocols", protocol_id, "analyses"))
  done <- Filter(function(a) is.list(a) && identical(a$status, "completed"), an)
  if (length(done)) done[[length(done)]] else NULL
}

#' Attached pipettes and gripper
#' @param cfg A [bridge_config()].
#' @return List of instrument records (mount, model, serial number,
#'   calibration data).
#' @export
flex_instruments <- function(cfg) flex_data(flex_req(cfg, "instruments"))

#' Attached modules
#' @param cfg A [bridge_config()].
#' @export
flex_modules <- function(cfg) flex_data(flex_req(cfg, "modules"))

#' Deck configuration (fixtures in each cutout)
#' @param cfg A [bridge_config()].
#' @export
flex_deck_configuration <- function(cfg) flex_data(flex_req(cfg, "deck_configuration"))

#' Robot log lines
#' @param cfg A [bridge_config()].
#' @param log One of the robot's logs, e.g. `"api.log"`, `"server.log"`.
#' @param records How many recent lines.
#' @return Character vector of lines.
#' @export
flex_logs <- function(cfg, log = "api.log", records = 5000) {
  resp <- flex_req(cfg, "logs", log) |>
    httr2::req_url_query(format = "text", records = records) |>
    httr2::req_perform()
  strsplit(httr2::resp_body_string(resp), "\n", fixed = TRUE)[[1]]
}

#' Errors recorded during a run, including ones that were recovered from
#' @param cfg A [bridge_config()].
#' @param run_id Run id.
#' @export
flex_run_errors <- function(cfg, run_id) {
  tryCatch(flex_data(flex_req(cfg, "runs", run_id, "commandErrors")),
           # Older robot software has no such endpoint.
           httr2_http_404 = function(e) list())
}

#' Download a data file from the robot (e.g. plate reader output)
#' @param cfg A [bridge_config()].
#' @param file_id Data file id.
#' @param dest Directory to save into.
#' @return Path of the saved file.
#' @export
flex_download_file <- function(cfg, file_id, dest = tempdir()) {
  info <- flex_data(flex_req(cfg, "dataFiles", file_id))
  # GUESS: download path.
  resp <- httr2::req_perform(flex_req(cfg, "dataFiles", file_id, "download"))
  path <- file.path(dest, basename(info$name %||% paste0(file_id, ".csv")))
  writeBin(httr2::resp_body_raw(resp), path)
  path
}
