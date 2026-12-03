# Pre-run checks: before a run is created, the bridge checks the sample
# sheet, and then the robot's own analysis of the protocol run with that
# sheet, for problems a student can fix in eLabFTW: two samples in one well,
# wells that are not on the plate, volumes a pipette, tip or well can't
# take, and too few tips. Problems stop the run; warnings are only noted.

check_row <- function(check, result, detail) {
  data.frame(Check = check, Result = result, Detail = detail, stringsAsFactors = FALSE)
}

no_checks <- function() check_row(character(), character(), character())

few <- function(x, n = 6) {
  x <- unique(x)
  if (length(x) > n) paste0(paste(x[seq_len(n)], collapse = ", "), " and ", length(x) - n, " more") else paste(x, collapse = ", ")
}

#' Check a sample sheet before it is sent
#'
#' @param samples Sample sheet from [experiment_samples()].
#' @return Data frame `Check`, `Result` ("ok", "warning" or "problem"),
#'   `Detail`.
#' @export
check_sample_sheet <- function(samples) {
  out <- list()
  n <- nrow(samples)
  out[[1]] <- if (n > 96) {
    check_row("Samples", "problem", sprintf("%d samples, but a plate has 96 wells. Split them over two experiments.", n))
  } else {
    check_row("Samples", "ok", sprintf("%d samples.", n))
  }
  wells <- samples$Well
  bad <- wells[!is.na(wells) & !grepl("^[A-P]([1-9]|1[0-9]|2[0-4])$", wells)]
  if (length(bad)) {
    out[[length(out) + 1]] <- check_row("Well names", "problem", sprintf(
      "Not a well name: %s. Use a letter and a number, like A1.", few(bad)))
  }
  dup <- unique(wells[duplicated(wells) & !is.na(wells)])
  if (length(dup)) {
    who <- vapply(dup, function(w) few(samples$name[wells %in% w]), "")
    out[[length(out) + 1]] <- check_row("Duplicate wells", "problem", paste0(
      "Two samples share a well: ", paste(sprintf("%s (%s)", dup, who), collapse = "; "), "."))
  }
  auto <- attr(samples, "auto_wells")
  if (length(auto)) {
    out[[length(out) + 1]] <- check_row("Missing wells", "warning", sprintf(
      "%d samples had no Well and were placed in the next free wells (%s).", length(auto), few(auto)))
  }
  vcols <- grep("volume", names(samples), ignore.case = TRUE, value = TRUE)
  for (vc in vcols) {
    v <- samples[[vc]]
    blank <- is.na(v) | !nzchar(trimws(v))
    num <- suppressWarnings(as.numeric(v))
    bad <- !blank & (is.na(num) | num <= 0)
    if (any(bad)) {
      out[[length(out) + 1]] <- check_row(vc, "problem", sprintf(
        "Not a positive number for %s.", few(samples$name[bad])))
    }
    if (any(blank)) {
      out[[length(out) + 1]] <- check_row(vc, "warning", sprintf(
        "No value for %s; the protocol's default is used.", few(samples$name[blank])))
    }
  }
  do.call(rbind, out)
}

# Volume limits of a pipette, from its name (Flex: flex_1channel_50,
# flex_8channel_1000, flex_96channel_200; OT-2: p20/p300/p1000_...).
pipette_limits <- function(name) {
  name <- name %||% ""
  max <- suppressWarnings(as.numeric(sub("^.*?(?:channel_|^p)(\\d+).*$", "\\1", name, perl = TRUE)))
  if (is.na(max)) return(c(min = NA_real_, max = NA_real_))
  min <- if (startsWith(name, "flex")) (if (max <= 50) 1 else 5) else c(`20` = 1, `300` = 20, `1000` = 100)[as.character(max)]
  c(min = unname(min %|NA|% NA_real_), max = max)
}

# Capacity in uL read from a load name such as nest_96_wellplate_200ul_flat,
# nest_12_reservoir_15ml or opentrons_flex_96_tiprack_50ul.
volume_from_name <- function(load_name) {
  m <- regmatches(load_name %||% "", regexec("_(\\d+(?:\\.\\d+)?)(ul|ml)(_|$)", tolower(load_name %||% "")))[[1]]
  if (length(m) < 3) return(NA_real_)
  as.numeric(m[2]) * if (m[3] == "ml") 1000 else 1
}

is_tiprack <- function(load_name, definition = NULL) {
  isTRUE(definition$parameters$isTiprack) || grepl("tiprack", load_name %||% "")
}

# Labware of an analysis or run, with its definition when a loadLabware
# command carries one.
deck_labware <- function(analysis) {
  defs <- list()
  for (c in analysis$commands %||% list()) {
    if (identical(c$commandType, "loadLabware") && !is.null(c$result$labwareId)) {
      defs[[c$result$labwareId]] <- c$result$definition
    }
  }
  lw <- analysis[["labware"]] %||% list()
  lw <- lw[!duplicated(vapply(lw, function(l) l$id %||% "", ""))]
  lapply(lw, function(l) {
    l$definition <- defs[[l$id %||% ""]]
    l
  })
}

well_capacity <- function(lw, well) {
  v <- lw$definition$wells[[well]]$totalLiquidVolume
  if (!is.null(v)) return(as.numeric(v))
  if (is_tiprack(lw$loadName, lw$definition)) return(NA_real_)
  volume_from_name(lw$loadName)
}

labware_wells <- function(lw) {
  if (!is.null(lw$definition$wells)) return(names(lw$definition$wells))
  n <- suppressWarnings(as.integer(sub("^[^_]*_(\\d+)_.*$", "\\1", lw$loadName %||% "")))
  if (identical(n, 96L)) plate_wells(96) else NULL
}

#' Check the robot's analysis of a protocol run with the sample sheet
#'
#' @param analysis Completed analysis from [flex_wait_analysis()], or `NULL`.
#' @param samples Sample sheet.
#' @param sample_labware Label, load name or slot of the sample labware.
#' @return Data frame like [check_sample_sheet()].
#' @export
check_analysis <- function(analysis, samples, sample_labware = "Samples") {
  if (is.null(analysis)) {
    return(check_row("Robot analysis", "warning",
                     "The robot had not analysed the protocol in time, so only the sample sheet was checked."))
  }
  out <- list()
  errs <- analysis$errors %||% list()
  if (length(errs)) {
    for (e in errs) {
      out[[length(out) + 1]] <- check_row("Robot analysis", "problem", paste0(
        e$errorType %||% "Error", ": ", e$detail %||% ""))
    }
  } else {
    out[[1]] <- check_row("Robot analysis", "ok", "The protocol runs with this sample sheet.")
  }

  lw <- deck_labware(analysis)
  by_id <- stats::setNames(lw, vapply(lw, function(l) l$id %||% "", ""))
  pip <- list()
  for (p in analysis$pipettes %||% list()) pip[[p$id %||% ""]] <- p

  src <- Filter(function(l) sample_labware %in% c(l$displayName, l$loadName, location_slot(l$location, lw)), lw)
  if (length(src)) {
    have <- labware_wells(src[[1]])
    miss <- setdiff(samples$Well, have)
    if (length(have) && length(miss)) {
      out[[length(out) + 1]] <- check_row("Wells on the plate", "problem", sprintf(
        "%s %s not on the sample labware (%s).", few(miss), if (length(miss) == 1) "is" else "are", src[[1]]$loadName))
    }
  }

  tip_of <- list()
  level <- list()
  vol_problems <- character()
  vol_warnings <- character()
  overflow <- character()
  n_tips <- 0
  for (c in analysis$commands %||% list()) {
    p <- c$params %||% list()
    type <- c$commandType %||% ""
    if (identical(type, "pickUpTip")) {
      n_tips <- n_tips + 1
      tip_of[[p$pipetteId %||% ""]] <- by_id[[p$labwareId %||% ""]]$loadName
      next
    }
    if (!type %in% c("aspirate", "dispense")) next
    v <- as.numeric(p$volume %||% 0)
    pi <- pip[[p$pipetteId %||% ""]]
    lim <- pipette_limits(pi$pipetteName)
    tip_max <- volume_from_name(tip_of[[p$pipetteId %||% ""]])
    where <- sprintf("%s uL %s %s", format(v), if (type == "aspirate") "from" else "into", p$wellName %||% "?")
    if (!is.na(lim["max"]) && v > lim["max"]) {
      vol_problems <- c(vol_problems, sprintf("%s: more than the %s's %s uL", where, pi$pipetteName, format(lim["max"])))
    } else if (!is.na(tip_max) && v > tip_max) {
      vol_problems <- c(vol_problems, sprintf("%s: more than a %s uL tip holds", where, format(tip_max)))
    } else if (!is.na(lim["min"]) && v > 0 && v < lim["min"]) {
      vol_warnings <- c(vol_warnings, sprintf("%s: below the %s's %s uL minimum", where, pi$pipetteName, format(lim["min"])))
    }
    l <- by_id[[p$labwareId %||% ""]]
    if (is.null(l) || is.null(p$wellName)) next
    cap <- well_capacity(l, p$wellName)
    key <- paste(l$id, p$wellName)
    now <- max(0, (level[[key]] %||% 0) + if (type == "dispense") v else -v)
    level[[key]] <- now
    if (!is.na(cap) && (now > cap || v > cap)) {
      overflow <- c(overflow, sprintf("%s of %s (holds %s uL)", p$wellName, l$displayName %||% l$loadName, format(cap)))
    }
  }
  if (length(vol_problems)) out[[length(out) + 1]] <- check_row("Volumes", "problem", paste0(few(vol_problems, 4), "."))
  if (length(vol_warnings)) out[[length(out) + 1]] <- check_row("Volumes", "warning", paste0(few(vol_warnings, 4), "; less accurate."))
  if (!length(vol_problems) && !length(vol_warnings)) out[[length(out) + 1]] <- check_row("Volumes", "ok", "Every volume suits its pipette and tip.")
  if (length(overflow)) {
    out[[length(out) + 1]] <- check_row("Well volumes", "problem", paste0("Too much liquid for well ", few(overflow, 4), "."))
  } else {
    out[[length(out) + 1]] <- check_row("Well volumes", "ok", "No well is filled beyond its capacity.")
  }

  racks <- Filter(function(l) is_tiprack(l$loadName, l$definition), lw)
  have <- sum(vapply(racks, function(l) length(labware_wells(l)) %|0|% 96L, integer(1)))
  if (length(racks)) {
    out[[length(out) + 1]] <- if (n_tips > have) {
      check_row("Tips", "problem", sprintf("%d tips needed, but the deck holds %d (%d racks). Add a tip rack or split the samples.",
                                           n_tips, have, length(racks)))
    } else {
      check_row("Tips", "ok", sprintf("%d tips needed; %d in %d rack%s. Make sure the racks are full.",
                                      n_tips, have, length(racks), if (length(racks) == 1) "" else "s"))
    }
  }
  do.call(rbind, out)
}

`%|0|%` <- function(x, y) if (length(x) != 1 || is.na(x) || x == 0) y else x

#' Pre-run checks for an experiment
#'
#' Combines [check_sample_sheet()] and [check_analysis()].
#' @param samples Sample sheet.
#' @param analysis Robot analysis or `NULL`; leave missing to check the
#'   sample sheet only.
#' @param sample_labware See [bridge_config()].
#' @return Data frame of checks; `attr(, "ok")` is `FALSE` when any check
#'   found a problem.
#' @export
prerun_checks <- function(samples, analysis, sample_labware = "Samples") {
  out <- check_sample_sheet(samples)
  if (!missing(analysis)) out <- rbind(out, check_analysis(analysis, samples, sample_labware))
  rownames(out) <- NULL
  attr(out, "ok") <- !any(out$Result == "problem")
  out
}

# Put rows from earlier checks (sample input) in front of a checks table.
with_checks <- function(before, checks) {
  if (is.null(before) || !nrow(before)) return(checks)
  out <- rbind(before, checks)
  rownames(out) <- NULL
  attr(out, "ok") <- !any(out$Result == "problem")
  out
}

checks_html <- function(checks, title = "Pre-run checks") {
  shown <- checks
  shown$Result <- c(ok = "OK", warning = "Warning", problem = "PROBLEM")[shown$Result]
  paste0("<h3>", title, "</h3>", html_table(shown))
}

# Stop an experiment that failed its checks: write what is wrong, tell the
# owner, and hand the experiment back.
reject_experiment <- function(cfg, exp_id, checks, note = "") {
  bad <- checks[checks$Result == "problem", ]
  elab_append_body(cfg, exp_id, paste0(
    note,
    checks_html(checks, "Pre-run checks: not sent to the Flex"),
    log_line(sprintf("Not sent to the Flex: %d problem%s to fix (above). Fix them, then set the status to %s again.",
                     nrow(bad), if (nrow(bad) == 1) "" else "s", cfg$status_ready))
  ))
  alert(cfg, exp_id, paste0(
    "Your experiment was not sent to the Flex because the pre-run checks found ",
    if (nrow(bad) == 1) "a problem" else paste(nrow(bad), "problems"), ": ",
    paste(sprintf("%s: %s", bad$Check, bad$Detail), collapse = " "),
    " Fix it, then set the status to ", cfg$status_ready, " again."
  ))
  elab_set_status(cfg, exp_id, cfg$status_fix)
  message(sprintf("[%s] experiment %s: pre-run checks failed (%s)", format(Sys.time()), exp_id, paste(bad$Check, collapse = ", ")))
  invisible(FALSE)
}
