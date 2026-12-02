# Thin client for the Opentrons Flex robot HTTP API (robot software 8.x).
# Over USB the Flex is reachable on the same port as over Ethernet/Wi-Fi.
# Lines marked GUESS still need checking against a real robot.

flex_req <- function(cfg, ...) {
  httr2::request(cfg$flex_url) |>
    httr2::req_url_path_append(...) |>
    httr2::req_headers(`Opentrons-Version` = "*") |>
    httr2::req_user_agent("elmflex") |>
    httr2::req_timeout(60)
}

flex_data <- function(req) {
  httr2::resp_body_json(httr2::req_perform(req), simplifyVector = FALSE)$data
}

#' Check the robot is reachable
#' @param cfg A [bridge_config()].
#' @return The `/health` record (robot name, software version, ...).
#' @export
flex_health <- function(cfg) {
  httr2::resp_body_json(httr2::req_perform(flex_req(cfg, "health")), simplifyVector = FALSE)
}

#' Upload a CSV data file for a runtime parameter
#' @param cfg A [bridge_config()].
#' @param path Local CSV.
#' @return The data file id on the robot.
#' @export
flex_upload_csv <- function(cfg, path) {
  flex_req(cfg, "dataFiles") |>
    httr2::req_body_multipart(file = curl::form_file(path, type = "text/csv")) |>
    flex_data() |>
    (\(d) d$id)()
}

#' Upload a Python protocol
#' @param cfg A [bridge_config()].
#' @param path Local `.py` file.
#' @param csv_file_id Optional data file id so the robot analyses the protocol
#'   with the real sample sheet.
#' @param param_values Named list of runtime parameter values
#'   (`variableName = value`), e.g. from [fields_to_params()].
#' @param labware Paths of custom labware definitions (`.json`) the protocol
#'   uses. They are sent with it, as the Opentrons App does.
#' @return The protocol id on the robot.
#' @export
flex_upload_protocol <- function(cfg, path, csv_file_id = NULL, param_values = list(), labware = character()) {
  # A Python protocol plus 0 or more labware JSON files, all as "files"
  # (robot-server protocols router).
  parts <- c(list(files = curl::form_file(path, type = "text/x-python")),
             stats::setNames(lapply(labware, curl::form_file, type = "application/json"),
                             rep("files", length(labware))))
  if (length(param_values)) {
    parts$runTimeParameterValues <- as.character(jsonlite::toJSON(param_values, auto_unbox = TRUE))
  }
  if (!is.null(csv_file_id)) {
    # Field name checked in the robot-server source (protocols router).
    parts$runTimeParameterFiles <- as.character(jsonlite::toJSON(
      stats::setNames(list(csv_file_id), cfg$csv_param), auto_unbox = TRUE
    ))
  }
  req <- do.call(httr2::req_body_multipart, c(list(flex_req(cfg, "protocols")), parts))
  flex_data(req)$id
}

#' Wait for the robot's analysis of an uploaded protocol
#'
#' The robot analyses a protocol in the background after upload, with the
#' sample sheet and parameter values it was given.
#' @param cfg A [bridge_config()].
#' @param protocol_id From [flex_upload_protocol()].
#' @param wait Seconds to wait at most.
#' @param every Seconds between checks.
#' @return The completed analysis, or `NULL` when it is not ready in time.
#' @export
flex_wait_analysis <- function(cfg, protocol_id, wait = cfg$analysis_wait %||% 60, every = 2) {
  until <- Sys.time() + wait
  repeat {
    an <- tryCatch(flex_protocol_analysis(cfg, protocol_id), error = function(e) NULL)
    if (!is.null(an) || Sys.time() >= until) return(an)
    Sys.sleep(every)
  }
}

#' Create a run (it waits for Play unless `cfg$auto_play`)
#' @param cfg A [bridge_config()].
#' @param protocol_id From [flex_upload_protocol()].
#' @param csv_file_id From [flex_upload_csv()].
#' @param param_values Named list of runtime parameter values.
#' @return The run id.
#' @export
flex_create_run <- function(cfg, protocol_id, csv_file_id, param_values = list()) {
  body <- list(data = list(
    protocolId = protocol_id,
    runTimeParameterFiles = stats::setNames(list(csv_file_id), cfg$csv_param)
  ))
  if (length(param_values)) body$data$runTimeParameterValues <- param_values
  run_id <- flex_req(cfg, "runs") |>
    httr2::req_body_json(body, auto_unbox = TRUE) |>
    flex_data() |>
    (\(d) d$id)()
  if (isTRUE(cfg$auto_play)) flex_run_action(cfg, run_id, "play")
  run_id
}

#' Send a run action (play, pause, stop)
#' @param cfg A [bridge_config()].
#' @param run_id Run id.
#' @param action One of `"play"`, `"pause"`, `"stop"`.
#' @export
flex_run_action <- function(cfg, run_id, action = c("play", "pause", "stop")) {
  action <- match.arg(action)
  flex_req(cfg, "runs", run_id, "actions") |>
    httr2::req_body_json(list(data = list(actionType = action)), auto_unbox = TRUE) |>
    httr2::req_perform()
  invisible(TRUE)
}

#' Get a run's current state
#' @param cfg A [bridge_config()].
#' @param run_id Run id.
#' @export
flex_run <- function(cfg, run_id) flex_data(flex_req(cfg, "runs", run_id))

#' Get a run's commands
#' @param cfg A [bridge_config()].
#' @param run_id Run id.
#' @param from Index (0-based) of the first command to fetch, so a poller
#'   only downloads what it has not seen.
#' @param page Page size.
#' @return List of command records, oldest first.
#' @export
flex_run_commands <- function(cfg, run_id, from = 0, page = 200) {
  out <- list()
  cursor <- from
  repeat {
    resp <- flex_req(cfg, "runs", run_id, "commands") |>
      httr2::req_url_query(cursor = cursor, pageLength = page) |>
      httr2::req_perform() |>
      httr2::resp_body_json(simplifyVector = FALSE)
    out <- c(out, resp$data)
    total <- resp$meta$totalLength %||% (from + length(out))
    if (!length(resp$data) || from + length(out) >= total) break
    cursor <- from + length(out)
  }
  out
}

# Run states the robot will not leave on its own.
flex_terminal_states <- c("succeeded", "failed", "stopped")
