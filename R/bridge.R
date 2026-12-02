#' Send one eLabFTW experiment to the Flex
#'
#' Builds the sample sheet from the experiment's linked items, uploads it with
#' the linked protocol to the robot, creates the run, and records it in the
#' experiment (tag `flex-run:<id>`, sample sheet attached, note in the body,
#' status set to `cfg$status_running`).
#'
#' @param cfg A [bridge_config()].
#' @param exp_id Experiment id.
#' @param state Bridge state list (see [bridge_tick()]).
#' @return Updated state.
#' @export
bridge_submit <- function(cfg, exp_id, state = list()) {
  exp <- elab_experiment(cfg, exp_id)
  sel <- experiment_samples(cfg, exp)

  dir <- tempfile("elmflex-")
  dir.create(dir)
  csv <- file.path(dir, sprintf("experiment_%s_samples.csv", exp_id))
  utils::write.csv(sel$samples, csv, row.names = FALSE, na = "")
  protocol <- elab_download_item_file(cfg, sel$protocol_item, "\\.py$", dir)

  csv_id <- flex_upload_csv(cfg, csv)
  protocol_id <- flex_upload_protocol(cfg, protocol, csv_id)
  run_id <- flex_create_run(cfg, protocol_id, csv_id)

  elab_add_tag(cfg, exp_id, paste0("flex-run:", run_id))
  elab_upload(cfg, exp_id, csv, "Sample sheet sent to the Flex")
  next_step <- if (isTRUE(cfg$auto_play)) "Run started." else "Check the deck and press Play on the robot."
  elab_append_body(cfg, exp_id, paste0(
    "<h2>Opentrons Flex run</h2>",
    log_line(sprintf("Run %s created with protocol %s and %d samples. %s",
                     run_id, basename(protocol), nrow(sel$samples), next_step)),
    html_table(sel$samples)
  ))
  elab_set_status(cfg, exp_id, cfg$status_running)

  state[[as.character(exp_id)]] <- list(run_id = run_id, status = "idle", seen = 0L, done = 0L)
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
  if (length(lines)) elab_append_body(cfg, exp_id, paste(vapply(lines, log_line, ""), collapse = ""))

  st$status <- run$status
  st$seen <- st$seen + n_new
  st$done <- done

  if (run$status %in% flex_terminal_states) {
    bridge_finish(cfg, exp_id, st, run)
    state[[key]] <- NULL
  } else {
    state[[key]] <- st
  }
  state
}

bridge_finish <- function(cfg, exp_id, st, run) {
  log_path <- file.path(tempdir(), sprintf("flex_run_%s.json", st$run_id))
  jsonlite::write_json(
    list(run = run, commands = flex_run_commands(cfg, st$run_id)),
    log_path, auto_unbox = TRUE, pretty = TRUE, null = "null"
  )
  elab_upload(cfg, exp_id, log_path, "Full Opentrons Flex run log")

  errs <- vapply(run$errors %||% list(), function(e) e$detail %||% e$errorType %||% "", "")
  ok <- identical(run$status, "succeeded")
  elab_append_body(cfg, exp_id, log_line(sprintf(
    "Run %s %s after %d steps.%s", st$run_id, run$status, st$done,
    if (length(errs)) paste0(" Errors: ", paste(errs, collapse = "; ")) else ""
  )))
  elab_set_status(cfg, exp_id, if (ok) cfg$status_done else cfg$status_failed)
}

#' One pass of the bridge
#'
#' Sends every experiment in `cfg$status_ready` to the robot, then updates
#' every experiment in `cfg$status_running`. Errors on one experiment are
#' written to that experiment and do not stop the others.
#'
#' @param cfg A [bridge_config()].
#' @return Updated state, invisibly (also saved to `cfg$state_file`).
#' @export
bridge_tick <- function(cfg) {
  state <- if (file.exists(cfg$state_file)) readRDS(cfg$state_file) else list()

  for (exp in elab_experiments_with_status(cfg, cfg$status_ready)) {
    state <- tryCatch(
      bridge_submit(cfg, exp$id, state),
      error = function(e) {
        report_error(cfg, exp$id, "Could not send to the Flex", e)
        state
      }
    )
  }
  for (exp in elab_experiments_with_status(cfg, cfg$status_running)) {
    state <- tryCatch(
      bridge_poll(cfg, exp$id, state),
      error = function(e) {
        # Polling errors are usually the robot being unreachable for a moment;
        # log locally and try again next tick rather than failing the experiment.
        message(sprintf("[%s] experiment %s: %s", format(Sys.time()), exp$id, conditionMessage(e)))
        state
      }
    )
  }
  saveRDS(state, cfg$state_file)
  invisible(state)
}

#' Run the bridge until interrupted
#' @param cfg A [bridge_config()].
#' @param every Seconds between passes.
#' @export
bridge_run <- function(cfg = bridge_config(), every = 15) {
  message("elmflex bridge: eLabFTW ", cfg$elab_url, " <-> Flex ", cfg$flex_url, ". Ctrl+C to stop.")
  repeat {
    tryCatch(bridge_tick(cfg), error = function(e) message("Pass failed: ", conditionMessage(e)))
    Sys.sleep(every)
  }
}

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
