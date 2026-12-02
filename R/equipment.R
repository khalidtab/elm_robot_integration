# The Flex as an eLabFTW equipment Resource: bookable in the scheduler,
# with its instruments, calibration dates, modules, deck setup and recent
# errors kept up to date, and a line for every run.

#' Find or create the Flex equipment Resource
#' @param cfg A [bridge_config()].
#' @return Item id.
#' @export
flex_equipment_item <- function(cfg) {
  hit <- Filter(function(i) identical(i$category_title, cfg$equipment_category) &&
                  identical(i$title, cfg$equipment_title), elab_items(cfg))
  if (length(hit)) return(as.integer(hit[[1]]$id))
  # GUESS: is_bookable is the field behind "Make bookable" in the item editor.
  elab_create_item(cfg, cfg$equipment_category, cfg$equipment_title, list(
    is_bookable = 1L,
    body = paste0("<h2>Opentrons Flex</h2>", equipment_marker, "<h3>Run history</h3>", history_marker)
  ))
}

equipment_marker <- "<!-- elmflex-status -->"

#' Refresh the Flex equipment Resource from the robot
#'
#' Writes the robot's name, serial number and software version, attached
#' pipettes and gripper (with serial numbers and when each was last
#' calibrated), modules and deck fixtures into the item, and attaches
#' error and warning lines from the robot's log since the last snapshot.
#'
#' @param cfg A [bridge_config()].
#' @param item_id From [flex_equipment_item()].
#' @param since Only log lines after this time are attached.
#' @return Invisibly, the number of log lines attached.
#' @export
equipment_snapshot <- function(cfg, item_id, since = Sys.time() - 86400) {
  health <- flex_health(cfg)
  inst <- tryCatch(flex_instruments(cfg), error = function(e) list())
  mods <- tryCatch(flex_modules(cfg), error = function(e) list())
  deck <- tryCatch(flex_deck_configuration(cfg), error = function(e) NULL)

  inst_df <- rows_df(lapply(inst, function(i) c(
    mount = i$mount %||% "", type = i$instrumentType %||% "", model = i$instrumentModel %||% "",
    serial = i$serialNumber %||% "",
    calibrated = i$data$calibratedOffset$last_modified %||% "NOT CALIBRATED"
  )), c("mount", "type", "model", "serial", "calibrated"))
  mod_df <- rows_df(lapply(mods, function(m) c(
    module = m$moduleModel %||% m$moduleType %||% "", serial = m$serialNumber %||% "",
    slot = m$moduleOffset$location$slotName %||% "", firmware = m$firmwareVersion %||% ""
  )), c("module", "serial", "slot", "firmware"))
  fix_df <- rows_df(lapply(deck$cutoutFixtures %||% list(), function(f) c(
    cutout = f$cutoutId %||% "", fixture = f$cutoutFixtureId %||% ""
  )), c("cutout", "fixture"))

  sec <- function(t, df) if (nrow(df)) { names(df) <- tools::toTitleCase(names(df)); paste0("<h3>", t, "</h3>", html_table(df)) } else ""
  status_html <- paste0(
    equipment_marker,
    sprintf("<p>Checked %s. Robot <strong>%s</strong>, serial %s, software %s.</p>",
            format(Sys.time(), "%Y-%m-%d %H:%M"), html_escape(health$name %||% ""),
            html_escape(health$robot_serial %||% ""), html_escape(health$api_version %||% "")),
    sec("Instruments", inst_df), sec("Modules", mod_df), sec("Deck fixtures", fix_df),
    equipment_marker
  )
  it <- elab_item(cfg, item_id)
  body <- it$body %||% ""
  parts <- strsplit(body, equipment_marker, fixed = TRUE)[[1]]
  body <- if (length(parts) >= 3) {
    paste0(parts[1], status_html, paste(parts[-(1:3)], collapse = equipment_marker))
  } else {
    paste0(body, status_html)
  }
  pip <- function(m) {
    i <- Filter(function(x) identical(x$mount, m), inst)
    if (length(i)) paste(i[[1]]$instrumentModel %||% "", i[[1]]$serialNumber %||% "") else "empty"
  }
  fields <- list(
    "Robot name" = list(type = "text", value = health$name %||% ""),
    "Serial number" = list(type = "text", value = health$robot_serial %||% ""),
    "Software version" = list(type = "text", value = health$api_version %||% ""),
    "Left pipette" = list(type = "text", value = pip("left")),
    "Right pipette" = list(type = "text", value = pip("right")),
    "Gripper" = list(type = "text", value = pip("extension")),
    "Modules" = list(type = "text", value = paste(mod_df$module, collapse = ", ")),
    "Uncalibrated instruments" = list(type = "text",
      value = paste(inst_df$model[inst_df$calibrated == "NOT CALIBRATED"], collapse = ", ")),
    "Last check" = list(type = "text", value = format(Sys.time(), "%Y-%m-%d %H:%M"))
  )
  elab_patch_item(cfg, item_id, list(
    body = body, metadata = set_extra_fields(it$metadata, fields, group = "Robot status")
  ))

  lines <- tryCatch(flex_logs(cfg, "api.log"), error = function(e) character())
  lines <- log_lines_since(grep("ERROR|CRITICAL|WARNING|Traceback", lines, value = TRUE), since)
  if (length(lines)) {
    path <- file.path(tempdir(), sprintf("flex_errors_%s.log", format(Sys.time(), "%Y%m%d_%H%M")))
    writeLines(lines, path)
    elab_upload_to(cfg, "items", item_id, path, sprintf("%d warning/error lines from the robot log", length(lines)))
  }
  invisible(length(lines))
}

# Robot log lines start with a timestamp such as "2026-12-02 14:03:11,123".
log_lines_since <- function(lines, since) {
  t <- as.POSIXct(substr(lines, 1, 19), format = "%Y-%m-%d %H:%M:%S")
  lines[is.na(t) | t > since]
}

#' Add a run to the Flex equipment Resource's history
#' @param cfg A [bridge_config()].
#' @param item_id Equipment item id.
#' @param text Line to add.
#' @export
equipment_log <- function(cfg, item_id, text) {
  it <- elab_item(cfg, item_id)
  body <- it$body %||% ""
  if (!grepl(history_marker, body, fixed = TRUE)) body <- paste0(body, "<h3>Run history</h3>", history_marker)
  elab_patch_item(cfg, item_id, list(body = paste0(body, log_line(text))))
}
