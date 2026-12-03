#' Send one eLabFTW experiment to the Flex
#'
#' Builds the sample sheet from the experiment's linked items and checks it
#' (see [prerun_checks()]), uploads it with the linked protocol (and any
#' custom labware it uses, see [labware_for_protocol()]) to the robot,
#' checks the robot's analysis of the protocol with that sheet, creates the
#' run, and records it in the experiment: tag `flex-run:<id>`, sample sheet
#' and deck setup sheet attached, checks, deck and plate map in the body,
#' status set to `cfg$status_running`. If a check finds a problem, nothing
#' is run: the problems go into the experiment, its owner gets a comment
#' and the status becomes `cfg$status_fix`.
#'
#' @param cfg A [bridge_config()].
#' @param exp_id Experiment id.
#' @param state Bridge state list (see [bridge_tick()]).
#' @return Updated state.
#' @export
bridge_submit <- function(cfg, exp_id, state = list()) {
  exp <- elab_experiment(cfg, exp_id)
  if (elab_is_locked(exp)) {
    message(sprintf("[%s] experiment %s is locked; not sent. Duplicate it to run again.", format(Sys.time()), exp_id))
    return(state)
  }
  # Nothing reaches the robot or the experiment while someone has it open
  # in edit mode; it is retried on the next pass.
  who <- elab_edit_lock(cfg, exp_id, exp)
  if (!is.na(who)) {
    note_lock(exp_id, who)
    return(state)
  }
  clear_lock_note(exp_id)
  checking <- isTRUE(cfg$pre_run_checks)
  # A plate layout or scanned barcodes link (and create) samples first, so
  # the checks below see the result.
  inp <- tryCatch(sample_input(cfg, exp), error = function(e) {
    if (is_lock_error(e)) stop(e)
    list(layout = NULL, checks = check_row("Sample input", "problem", conditionMessage(e)),
         linked = integer(), created = integer(), changed = FALSE)
  })
  input_checks <- inp$checks
  if (any(input_checks$Result == "problem")) {
    attr(input_checks, "ok") <- FALSE
    reject_experiment(cfg, exp_id, input_checks, sample_input_html(inp))
    return(state)
  }
  if (isTRUE(inp$changed)) exp <- elab_experiment(cfg, exp_id)
  has_layout <- !is.null(inp$layout)
  sel <- experiment_samples(cfg, exp, check = !checking && !has_layout)
  sel$samples <- apply_layout(sel$samples, inp$layout)
  left_out <- attr(sel$samples, "not_in_layout")
  if (length(left_out)) {
    input_checks <- rbind(input_checks, check_row("Plate layout", "warning", sprintf(
      "Linked but not in the plate layout, so placed in free wells: %s.", few(left_out))))
  }
  if (!checking && has_layout && anyDuplicated(sel$samples$Well)) {
    stop("Two samples share a well: ", paste(unique(sel$samples$Well[duplicated(sel$samples$Well)]), collapse = ", "),
         call. = FALSE)
  }
  checks <- if (checking) with_checks(input_checks, prerun_checks(sel$samples)) else NULL
  if (checking && !attr(checks, "ok")) {
    reject_experiment(cfg, exp_id, checks, sample_input_html(inp))
    return(state)
  }

  dir <- tempfile("elmflex-")
  dir.create(dir)
  csv <- file.path(dir, sprintf("experiment_%s_samples.csv", exp_id))
  utils::write.csv(sel$samples, csv, row.names = FALSE, na = "")
  protocol <- elab_download_item_file(cfg, sel$protocol_item, "\\.py$", dir)
  labware <- tryCatch(labware_for_protocol(cfg, protocol, dir), error = function(e) {
    message(sprintf("[%s] experiment %s: labware library not read: %s", format(Sys.time()), exp_id, conditionMessage(e)))
    character()
  })

  params <- fields_to_params(exp$metadata)
  csv_id <- flex_upload_csv(cfg, csv)
  protocol_id <- flex_upload_protocol(cfg, protocol, csv_id, params, labware = labware)
  analysis <- if (checking || isTRUE(cfg$deck_sheet) || isTRUE(cfg$progress)) flex_wait_analysis(cfg, protocol_id) else NULL
  plan <- tryCatch({
    reagents <- read_reagents(protocol)
    if (nrow(reagents)) reagent_plan(reagents, nrow(sel$samples), params, cfg$reagent_overage %||% 0.1)
  }, error = function(e) {
    message(sprintf("[%s] experiment %s: reagent list not read: %s", format(Sys.time()), exp_id, conditionMessage(e)))
    NULL
  })
  if (length(attr(plan, "problems"))) {
    input_checks <- rbind(input_checks, check_row("Reagents", "warning", paste(
      "Some reagent volumes could not be worked out:", paste(attr(plan, "problems"), collapse = "; "))))
  }
  if (checking) {
    checks <- with_checks(input_checks, prerun_checks(sel$samples, analysis, cfg$sample_labware))
    if (!attr(checks, "ok")) {
      reject_experiment(cfg, exp_id, checks, sample_input_html(inp))
      return(state)
    }
  }
  run_id <- flex_create_run(cfg, protocol_id, csv_id, params)

  elab_add_tag(cfg, exp_id, paste0("flex-run:", run_id))
  elab_upload(cfg, exp_id, csv, "Sample sheet sent to the Flex")
  if (!is.null(plan) && nrow(plan)) {
    tryCatch(elab_upload(cfg, exp_id, reagent_sheet_file(plan, exp, sel$protocol_title,
                                                         file.path(dir, sprintf("experiment_%s_reagent_prep.html", exp_id))),
                         "Reagent prep sheet: what to prepare before loading the deck"),
             error = function(e) message(sprintf("[%s] experiment %s: reagent sheet not attached: %s",
                                                 format(Sys.time()), exp_id, conditionMessage(e))))
  }
  est <- if (isTRUE(cfg$progress) && length(analysis$commands)) {
    tryCatch(estimate_run(analysis$commands, sel$protocol_title, runs_log(cfg)), error = function(e) NULL)
  }
  deck_html <- ""
  if (isTRUE(cfg$deck_sheet)) {
    deck_html <- tryCatch({
      layout <- deck_layout(analysis, readLines(protocol, warn = FALSE))
      sheet <- deck_sheet_file(layout, sel$samples, exp, sel$protocol_title,
                               file.path(dir, sprintf("experiment_%s_deck_setup.html", exp_id)))
      elab_upload(cfg, exp_id, sheet, "Deck setup sheet: open and print, or check it on screen before pressing Play")
      deck_sheet_html(layout, sel$samples)
    }, error = function(e) {
      message(sprintf("[%s] experiment %s: deck sheet skipped: %s", format(Sys.time()), exp_id, conditionMessage(e)))
      ""
    })
  }
  next_step <- if (isTRUE(cfg$auto_play)) "Run started." else "Check the deck against the setup sheet and press Play on the robot."
  if (is_simulated(cfg)) {
    next_step <- paste("PRACTICE MODE: no robot is used. On the real Flex you would now check the deck and press Play;",
                       "here the simulated robot starts by itself in a few seconds.")
  }
  elab_append_body(cfg, exp_id, paste0(
    "<h2>Opentrons Flex run</h2>",
    log_line(sprintf("Run %s created with protocol %s and %d samples. %s",
                     run_id, basename(protocol), nrow(sel$samples), next_step)),
    if (length(labware)) log_line(sprintf("Custom labware sent with the protocol: %s.",
                                          paste(basename(labware), collapse = ", "))),
    estimate_html(est),
    sample_input_html(inp),
    if (!is.null(checks)) checks_html(checks),
    if (length(params)) {
      paste0("<h3>Parameters</h3>", html_table(data.frame(
        Parameter = names(params), Value = vapply(params, format_param, ""), stringsAsFactors = FALSE
      )))
    },
    plate_barcode_html(cfg, exp),
    reagent_html(plan),
    deck_html,
    "<h3>Samples</h3>",
    html_table(sel$samples)
  ))
  if (isTRUE(cfg$live_steps) && !is.null(plan) && nrow(plan)) {
    tryCatch(elab_add_step(cfg, exp_id, "Reagents prepared (see the reagent prep sheet).", finished = FALSE),
             error = function(e) NULL)
  }
  if (isTRUE(cfg$live_steps) && !isTRUE(cfg$auto_play)) {
    tryCatch(elab_add_step(cfg, exp_id, "Deck checked against the setup sheet, then Play pressed on the robot.", finished = FALSE),
             error = function(e) NULL)
  }

  st <- list(run_id = run_id, status = "idle", seen = 0L, done = 0L, protocol_item = sel$protocol_item,
             protocol_title = sel$protocol_title,
             samples = sel$samples[, intersect(c("elab_id", "name", "Well", "Destination well"), names(sel$samples))])
  if (!is.null(est)) {
    st$expected_steps <- est$steps
    st$expected_seconds <- est$seconds
    tryCatch(elab_set_experiment_fields(cfg, exp_id, list(
      "Expected run time (min)" = list(type = "number", value = format(round(est$seconds / 60, 1)), readonly = TRUE)
    ), group = "Flex run"), error = function(e) NULL)
    st <- tryCatch(update_progress(cfg, exp_id, st, list(status = "idle")), error = function(e) st)
  }
  if (isTRUE(cfg$equipment)) {
    eq <- tryCatch({
      state <- ensure_equipment(cfg, state)
      eq_id <- state$.meta$equipment_id
      if (!eq_id %in% elab_linked_item_ids(exp)) elab_link_item(cfg, "experiments", exp_id, eq_id)
      if (isTRUE(cfg$book_robot)) {
        st$event_start <- Sys.time()
        st$event_id <- elab_book(cfg, eq_id, st$event_start, st$event_start + cfg$booking_minutes * 60,
                                 sprintf("Experiment %s: %s", exp_id, exp$title %||% ""))
      }
      eq_id
    }, error = function(e) {
      message(sprintf("[%s] experiment %s: equipment/booking skipped: %s", format(Sys.time()), exp_id, conditionMessage(e)))
      NULL
    })
    st$equipment_id <- eq
  }
  elab_set_status(cfg, exp_id, cfg$status_running)

  state[[as.character(exp_id)]] <- st
  state
}

plate_barcode_html <- function(cfg, exp) {
  code <- extra_fields(exp$metadata)[[cfg$plate_barcode_field]]
  if (is.null(code) || is.na(code) || !nzchar(code)) return("")
  sprintf("<p>Destination plate barcode: <strong>%s</strong></p>", html_escape(code))
}

ensure_equipment <- function(cfg, state) {
  if (is.null(state$.meta$equipment_id)) state$.meta$equipment_id <- flex_equipment_item(cfg)
  state
}

#' Check one run and write anything new back to its experiment
#'
#' Adds a line to the experiment body when the run status changes, when a
#' step fails, and every `progress_every` finished steps. When the run ends it
#' attaches the full command log as JSON and sets the final status.
#'
#' @inheritParams bridge_submit
#' @param progress_every Log a progress line after this many new steps.
#' @return Updated state.
#' @export
bridge_poll <- function(cfg, exp_id, state = list(), progress_every = 25L) {
  key <- as.character(exp_id)
  st <- state[[key]]
  if (is.null(st)) {
    # Bridge restarted without its state file: recover the run id from the tag.
    run_id <- run_id_from_tags(elab_experiment(cfg, exp_id)$tags)
    if (is.na(run_id)) stop("Experiment ", exp_id, " has no flex-run tag.", call. = FALSE)
    st <- list(run_id = run_id, status = "idle", seen = 0L, done = 0L)
  }

  run <- flex_run(cfg, st$run_id)
  if (run$status %in% flex_terminal_states) {
    # The end of a run writes several things; make sure all of them can be
    # written before starting, so none is repeated on a retry.
    who <- elab_edit_lock(cfg, exp_id)
    if (!is.na(who)) {
      note_lock(exp_id, who)
      return(state)
    }
    clear_lock_note(exp_id)
  }
  cmds <- flex_run_commands(cfg, st$run_id, from = st$seen)
  finished <- vapply(cmds, function(c) c$status %in% c("succeeded", "failed"), logical(1))
  # Only move past commands that have finished, so a step that is still
  # running is looked at again next time.
  n_new <- if (all(finished)) length(cmds) else which(!finished)[1] - 1L
  new <- cmds[seq_len(n_new)]

  lines <- character()
  for (c in Filter(function(c) identical(c$status, "failed"), new)) {
    lines <- c(lines, sprintf("Step failed: %s. %s", describe_command(c),
                              c$error$detail %||% c$error$errorType %||% ""))
  }
  done <- st$done + length(new)
  if (length(new) && (done %/% progress_every > st$done %/% progress_every)) {
    lines <- c(lines, sprintf("%d steps done. Latest: %s.", done, describe_command(new[[length(new)]])))
  }
  if (!identical(run$status, st$status)) {
    lines <- c(lines, sprintf("Robot status: %s.", run$status))
  }
  live <- live_updates(cfg, new, run, st)
  st <- live$st
  if (length(lines)) elab_append_body(cfg, exp_id, paste(vapply(lines, log_line, ""), collapse = ""))
  if (isTRUE(cfg$live_steps)) add_steps(cfg, exp_id, live$steps)
  for (a in live$alerts) alert(cfg, exp_id, a)

  st$status <- run$status
  st$seen <- st$seen + n_new
  st$done <- done
  st <- update_progress(cfg, exp_id, st, run)

  if (run$status %in% flex_terminal_states) {
    bridge_finish(cfg, exp_id, st, run)
    state[[key]] <- NULL
    # Not to be taken for a run started on the robot later.
    if (!is.null(state$.meta$known_runs)) state$.meta$known_runs <- unique(c(state$.meta$known_runs, st$run_id))
  } else {
    state[[key]] <- st
  }
  state
}

bridge_finish <- function(cfg, exp_id, st, run) {
  log_path <- file.path(tempdir(), sprintf("flex_run_%s.json", st$run_id))
  commands <- flex_run_commands(cfg, st$run_id)
  jsonlite::write_json(
    list(run = run, commands = commands),
    log_path, auto_unbox = TRUE, pretty = TRUE, null = "null"
  )
  elab_upload(cfg, exp_id, log_path, "Full Opentrons Flex run log")
  rec <- write_run_record(cfg, exp_id, st$run_id, run, commands, st)
  if (!is.null(st$protocol_item)) {
    tryCatch(protocol_backfill_deck(cfg, st$protocol_item, run),
             error = function(e) message("Protocol deck not filled in: ", conditionMessage(e)))
  }

  errs <- vapply(run$errors %||% list(), function(e) e$detail %||% e$errorType %||% "", "")
  ok <- identical(run$status, "succeeded")
  elab_append_body(cfg, exp_id, log_line(sprintf(
    "Run %s %s after %d steps.%s", st$run_id, run$status, st$done,
    if (length(errs)) paste0(" Errors: ", paste(errs, collapse = "; ")) else ""
  )))
  exp <- tryCatch(elab_experiment(cfg, exp_id), error = function(e) list(id = exp_id))
  record_run(cfg, exp_id, run_record_row(cfg, exp, st, run, rec$summary, rec$consumables))
  if (!is.null(st$event_id)) {
    tryCatch(elab_end_booking(cfg, st$event_id, st$event_start %||% (Sys.time() - 3600)),
             error = function(e) message("Booking not shortened: ", conditionMessage(e)))
  }
  if (!is.null(st$equipment_id)) {
    tryCatch(equipment_log(cfg, st$equipment_id, sprintf(
      "Experiment %s, run %s: %s after %d steps.%s", exp_id, st$run_id, run$status, st$done,
      if (length(errs)) paste0(" Errors: ", paste(errs, collapse = "; ")) else ""
    )), error = function(e) message("Equipment history not updated: ", conditionMessage(e)))
  }
  alert(cfg, exp_id, paste0(outcome_alert(cfg, run, st, errs),
                            if (length(rec$low)) paste0(" Running low: ", paste(rec$low, collapse = ", "), "."),
                            if (!is.null(rec$results)) " Plate reader results were added." else ""))
  elab_set_status(cfg, exp_id, if (ok) cfg$status_done else cfg$status_failed)
  # Last: after this the experiment can no longer be changed.
  finalize_experiment(cfg, exp_id)
}

#' One pass of the bridge
#'
#' Imports new or changed protocols and labware and refreshes the Flex
#' equipment item when due, picks up plate reader files, sends every
#' experiment in `cfg$status_ready` to the robot, gives runs started on the
#' robot an experiment (see [bridge_capture()]), acts on pause, resume and
#' stop requests, then updates every experiment in `cfg$status_running`. Errors on one experiment are
#' written to that experiment and do not stop the others.
#'
#' @param cfg A [bridge_config()].
#' @return Updated state, invisibly (also saved to `cfg$state_file`).
#' @export
bridge_tick <- function(cfg) {
  state <- if (file.exists(cfg$state_file)) readRDS(cfg$state_file) else list()
  state <- bridge_housekeeping(cfg, state)

  for (exp in elab_experiments_with_status(cfg, cfg$status_ready)) {
    state <- tryCatch(
      bridge_submit(cfg, exp$id, state),
      error = function(e) {
        # Locked between the check and a later write: try again next pass.
        if (is_lock_error(e)) note_lock(exp$id, lock_holder(elab_error_text(e$resp)) %|NA|% "someone")
        else report_error(cfg, exp$id, "Could not send to the Flex", e)
        state
      }
    )
  }
  if (isTRUE(cfg$capture_robot_runs)) {
    state <- tryCatch(bridge_capture(cfg, state), error = function(e) {
      message(sprintf("[%s] robot run list not read: %s", format(Sys.time()), conditionMessage(e)))
      state
    })
  }
  for (action in names(control_statuses(cfg))) {
    for (exp in elab_experiments_with_status(cfg, control_statuses(cfg)[[action]])) {
      state <- tryCatch(
        bridge_control(cfg, exp$id, action, state),
        error = function(e) {
          if (is_lock_error(e)) note_lock(exp$id, lock_holder(elab_error_text(e$resp)) %|NA|% "someone")
          else message(sprintf("[%s] experiment %s: %s failed: %s", format(Sys.time()), exp$id, action, conditionMessage(e)))
          state
        }
      )
    }
  }
  for (exp in elab_experiments_with_status(cfg, cfg$status_running)) {
    state <- tryCatch(
      bridge_poll(cfg, exp$id, state),
      error = function(e) {
        # Polling errors are usually the robot being unreachable for a moment;
        # log locally and try again next tick rather than failing the experiment.
        if (is_lock_error(e)) note_lock(exp$id, lock_holder(elab_error_text(e$resp)) %|NA|% "someone")
        else message(sprintf("[%s] experiment %s: %s", format(Sys.time()), exp$id, conditionMessage(e)))
        state
      }
    )
  }
  saveRDS(state, cfg$state_file)
  invisible(state)
}

# Periodic jobs that are not tied to one experiment: protocol import and
# the robot status snapshot. Failures are logged and retried next time.
bridge_housekeeping <- function(cfg, state, now = Sys.time()) {
  meta <- state$.meta %||% list()
  due <- function(last, secs) is.null(last) || as.numeric(difftime(now, last, units = "secs")) >= secs
  if (isTRUE(cfg$equipment)) {
    state <- tryCatch(ensure_equipment(cfg, state), error = function(e) {
      message("Flex equipment item not ready: ", conditionMessage(e))
      state
    })
    meta <- state$.meta %||% list()
    if (!is.null(meta$equipment_id) && due(meta$last_snapshot, cfg$snapshot_every * 3600)) {
      ok <- tryCatch({
        equipment_snapshot(cfg, meta$equipment_id, since = meta$last_snapshot %||% (now - 86400))
        TRUE
      }, error = function(e) {
        message("Robot snapshot failed: ", conditionMessage(e))
        FALSE
      })
      if (ok) meta$last_snapshot <- now
    }
  }
  if (isTRUE(cfg$sync_protocols) && due(meta$last_sync, cfg$sync_every)) {
    ok <- tryCatch({
      protocol_sync(cfg, equipment_id = meta$equipment_id)
      TRUE
    }, error = function(e) {
      message("Protocol import failed: ", conditionMessage(e))
      FALSE
    })
    if (ok) meta$last_sync <- now
  }
  if (isTRUE(cfg$sync_labware) && due(meta$last_labware_sync, cfg$sync_every)) {
    ok <- tryCatch({
      labware_sync(cfg)
      TRUE
    }, error = function(e) {
      message("Labware import failed: ", conditionMessage(e))
      FALSE
    })
    if (ok) meta$last_labware_sync <- now
  }
  state$.meta <- meta
  state <- tryCatch(weekly_report(cfg, state, now), error = function(e) {
    message("Weekly report not written: ", conditionMessage(e))
    state
  })
  state <- tryCatch(results_watch(cfg, state), error = function(e) {
    message("Results folder not read: ", conditionMessage(e))
    state
  })
  state
}

#' Run the bridge until interrupted
#'
#' With `FLEX_HOST=simulator` the robot is simulated (see [practice_mode()]).
#'
#' @param cfg A [bridge_config()].
#' @param every Seconds between passes.
#' @param simulator A [flex_simulator()] to use when `cfg` points at the
#'   simulator. Default: one that remembers its runs next to
#'   `cfg$state_file`.
#' @param ticks Stop after this many passes (default: never).
#' @export
bridge_run <- function(cfg = bridge_config(), every = 15, simulator = NULL, ticks = Inf) {
  loop <- function() {
    i <- 0
    repeat {
      err <- tryCatch({ bridge_tick(cfg); "" }, error = function(e) {
        message("Pass failed: ", conditionMessage(e))
        conditionMessage(e)
      })
      # Read by the health check (elmflex_health()).
      write_heartbeat(cfg, ok = !nzchar(err), error = err)
      i <- i + 1
      if (i >= ticks) break
      Sys.sleep(every)
    }
    invisible()
  }
  if (is_simulated(cfg)) {
    sim <- simulator %||% flex_simulator(state_file = simulator_state_file(cfg))
    message("elmflex bridge in PRACTICE MODE: eLabFTW ", cfg$elab_url, " <-> simulated Flex (no robot). ",
            "Runs start ", if (is.na(sim$play_after)) "when Play is sent" else paste(sim$play_after, "s after they are created"),
            ". Ctrl+C to stop.")
    return(with_flex_simulator(loop(), sim))
  }
  message("elmflex bridge: eLabFTW ", cfg$elab_url, " <-> Flex ", cfg$flex_url, ". Ctrl+C to stop.")
  loop()
}

`%|NA|%` <- function(x, y) if (length(x) != 1 || is.na(x)) y else x

report_error <- function(cfg, exp_id, what, e) {
  message(sprintf("[%s] experiment %s: %s", format(Sys.time()), exp_id, conditionMessage(e)))
  try({
    elab_append_body(cfg, exp_id, log_line(paste0(what, ": ", conditionMessage(e))))
    elab_set_status(cfg, exp_id, cfg$status_failed)
  }, silent = TRUE)
}

run_id_from_tags <- function(tags) {
  tags <- unlist(strsplit(paste(unlist(tags), collapse = "|"), "|", fixed = TRUE))
  hit <- grep("^flex-run:", tags, value = TRUE)
  if (length(hit)) sub("^flex-run:", "", hit[length(hit)]) else NA_character_
}

describe_command <- function(cmd) {
  p <- cmd$params %||% list()
  bits <- c(cmd$commandType,
            if (!is.null(p$wellName)) paste("well", p$wellName),
            if (!is.null(p$volume)) paste(p$volume, "uL"))
  paste(bits, collapse = " ")
}

html_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}

log_line <- function(text, time = Sys.time()) {
  sprintf("<p><strong>%s</strong> %s</p>", format(time, "%Y-%m-%d %H:%M:%S"), html_escape(text))
}

html_table <- function(df) {
  head <- paste0("<tr>", paste0("<th>", html_escape(names(df)), "</th>", collapse = ""), "</tr>")
  rows <- apply(df, 1, function(r) paste0("<tr>", paste0("<td>", html_escape(ifelse(is.na(r), "", r)), "</td>", collapse = ""), "</tr>"))
  paste0("<table>", head, paste(rows, collapse = ""), "</table>")
}
