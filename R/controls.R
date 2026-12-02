# During a run: pause, resume and stop from eLabFTW, steps written as the
# run goes, and alerts (eLabFTW comments) when the robot needs someone.

# Leave a comment on the experiment, which notifies its owner. Never fails
# the caller.
alert <- function(cfg, exp_id, text) {
  if (!isTRUE(cfg$alerts)) return(invisible(FALSE))
  tryCatch({
    elab_comment(cfg, exp_id, paste("Flex:", text))
    TRUE
  }, error = function(e) {
    message(sprintf("[%s] experiment %s: alert not sent: %s", format(Sys.time()), exp_id, conditionMessage(e)))
    FALSE
  })
}

# Add finished eLabFTW steps; eLabFTW records when each was ticked off.
add_steps <- function(cfg, exp_id, texts) {
  for (t in texts) {
    tryCatch(elab_add_step(cfg, exp_id, t), error = function(e) {
      if (is_lock_error(e)) stop(e)
      message(sprintf("[%s] experiment %s: step not added: %s", format(Sys.time()), exp_id, conditionMessage(e)))
    })
  }
  invisible()
}

control_statuses <- function(cfg) {
  c(pause = cfg$status_pause, resume = cfg$status_resume, stop = cfg$status_stop)
}

#' Pause, resume or stop a run from eLabFTW
#'
#' The bridge calls this when a student sets an experiment's status to
#' `cfg$status_pause`, `cfg$status_resume` or `cfg$status_stop`. It sends
#' the action to the robot when it makes sense for the run's state, writes
#' what happened into the body and as a step, and sets the status back to
#' `cfg$status_running` so the run keeps being followed. A run that has not
#' started is never started from here: Play is pressed on the robot.
#'
#' @param cfg A [bridge_config()].
#' @param exp_id Experiment id.
#' @param action `"pause"`, `"resume"` or `"stop"`.
#' @param state Bridge state.
#' @return Updated state.
#' @export
bridge_control <- function(cfg, exp_id, action = c("pause", "resume", "stop"), state = list()) {
  action <- match.arg(action)
  key <- as.character(exp_id)
  st <- state[[key]]
  exp <- elab_experiment(cfg, exp_id)
  if (elab_is_locked(exp)) {
    note_lock(exp_id, "nobody: the experiment is locked")
    return(state)
  }
  who <- elab_edit_lock(cfg, exp_id, exp)
  if (!is.na(who)) {
    note_lock(exp_id, who)
    return(state)
  }
  run_id <- st$run_id %||% run_id_from_tags(exp$tags)
  label <- c(pause = "Pause", resume = "Resume", stop = "Stop")[[action]]
  if (is.na(run_id)) {
    elab_append_body(cfg, exp_id, log_line(sprintf("%s requested from eLabFTW, but this experiment has no Flex run.", label)))
    elab_set_status(cfg, exp_id, cfg$status_fix)
    return(state)
  }
  run <- flex_run(cfg, run_id)
  status <- run$status %||% "unknown"
  if (status %in% flex_terminal_states && is.null(st)) {
    # Already finished and written up: just put the outcome back.
    elab_append_body(cfg, exp_id, log_line(sprintf("%s requested from eLabFTW, but run %s had already %s.", label, run_id, status)))
    elab_set_status(cfg, exp_id, if (identical(status, "succeeded")) cfg$status_done else cfg$status_failed)
    return(state)
  }
  robot_action <- switch(action,
    pause = if (status == "running") "pause",
    resume = if (status %in% c("paused", "blocked-by-open-door")) "play",
    stop = if (!status %in% c(flex_terminal_states, "stop-requested")) "stop"
  )
  text <- if (!is.null(robot_action)) {
    flex_run_action(cfg, run_id, robot_action)
    switch(action,
      pause = "Pause sent to the Flex from eLabFTW. The robot finishes its current step, then waits.",
      resume = "Resume sent to the Flex from eLabFTW.",
      stop = "Stop sent to the Flex from eLabFTW. The run is cancelled and cannot be resumed."
    )
  } else if (status == "idle") {
    sprintf("%s requested from eLabFTW, but the run has not started. %s", label,
            if (action == "stop") "" else "Press Play on the robot to start it.")
  } else if (status == "awaiting-recovery") {
    sprintf("%s requested from eLabFTW, but the robot is waiting for someone at the touchscreen to recover from an error.", label)
  } else {
    sprintf("%s requested from eLabFTW, but the run is %s; nothing sent.", label, status)
  }
  message(sprintf("[%s] experiment %s: %s", format(Sys.time()), exp_id, text))
  elab_append_body(cfg, exp_id, log_line(text))
  add_steps(cfg, exp_id, text)
  if (!is.null(st) && !is.null(robot_action)) {
    st$controls <- c(st$controls, action)
    state[[key]] <- st
  }
  elab_set_status(cfg, exp_id, cfg$status_running)
  state
}

# Steps and alerts for what happened since the last pass: new commands
# (deck loaded, protocol comments, protocol pauses, failures) and status
# changes (started, paused, door open, waiting for recovery, resumed).
live_updates <- function(cfg, new, run, st) {
  steps <- character()
  alerts <- character()
  st$n_load <- st$n_load %||% 0L
  st$n_comments <- st$n_comments %||% 0L
  pause_msg <- NULL
  for (c in new) {
    type <- c$commandType %||% ""
    if (!isTRUE(st$started) && !grepl("^load", type)) {
      steps <- c(steps, "Run started on the Flex.")
      st$started <- TRUE
    }
    if (grepl("^load", type)) {
      st$n_load <- st$n_load + 1L
      next
    }
    if (!isTRUE(st$deck_logged) && st$n_load > 0 && !identical(type, "home")) {
      steps <- c(steps, sprintf("Deck loaded (%d items).", st$n_load))
      st$deck_logged <- TRUE
    }
    if (identical(type, "comment")) {
      st$n_comments <- st$n_comments + 1L
      if (st$n_comments <= (cfg$max_comment_steps %||% 20)) steps <- c(steps, c$params$message %||% "")
      if (st$n_comments == (cfg$max_comment_steps %||% 20) + 1L) steps <- c(steps, "More protocol comments follow; see the run log.")
    } else if (type %in% c("waitForResume", "pause")) {
      pause_msg <- c$params$message %||% ""
      steps <- c(steps, paste("Protocol paused:", pause_msg))
    } else if (identical(c$status, "failed")) {
      steps <- c(steps, sprintf("Failed: %s. %s", describe_command(c), c$error$detail %||% ""))
    }
  }
  old <- st$status %||% "idle"
  now <- run$status %||% old
  if (!identical(now, old)) {
    if (now == "running") {
      if (!isTRUE(st$started)) steps <- c(steps, "Run started on the Flex.")
      else if (old %in% c("paused", "blocked-by-open-door", "awaiting-recovery")) steps <- c(steps, "Run resumed.")
      st$started <- TRUE
    } else if (now == "paused") {
      steps <- c(steps, "Run paused.")
      alerts <- c(alerts, if (!is.null(pause_msg)) {
        sprintf("the run is paused by the protocol: %s Do what it asks, then press Resume on the robot or set the status to %s.",
                pause_msg, cfg$status_resume)
      } else {
        sprintf("the run is paused. Set the status to %s (or press Play on the robot) to carry on.", cfg$status_resume)
      })
    } else if (now == "blocked-by-open-door") {
      steps <- c(steps, "Front door opened; the robot waits until it is closed.")
      alerts <- c(alerts, "the front door is open, so the run is waiting. Close the door to carry on.")
    } else if (now == "awaiting-recovery") {
      steps <- c(steps, "The robot hit an error and waits for someone at the touchscreen.")
      alerts <- c(alerts, "the robot hit an error and needs you at its touchscreen to recover or cancel the run.")
    } else if (now == "stop-requested") {
      steps <- c(steps, "Stop requested.")
    }
  }
  list(steps = steps[nzchar(steps)], alerts = alerts, st = st)
}

# The outcome comment when a run ends.
outcome_alert <- function(cfg, run, st, errs) {
  switch(run$status,
    succeeded = sprintf("run %s finished successfully after %d steps. Take your plates off the deck.", st$run_id, st$done),
    stopped = sprintf("run %s was stopped after %d steps.", st$run_id, st$done),
    sprintf("run %s failed after %d steps.%s Check the deck and the run log in this experiment.",
            st$run_id, st$done, if (length(errs)) paste0(" ", paste(errs, collapse = "; ")) else "")
  )
}
