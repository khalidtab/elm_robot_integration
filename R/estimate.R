# How long a run will take, before it is sent, and how far along it is
# while it goes.

# Rough seconds per robot command, for when there are no earlier runs of
# the protocol to learn from. Moves between steps are part of each step.
command_seconds <- c(
  pickUpTip = 8, dropTip = 7, dropTipInPlace = 4, aspirate = 6, aspirateInPlace = 4, dispense = 6,
  dispenseInPlace = 4, blowout = 4, blowOutInPlace = 2, touchTip = 4, moveToWell = 4,
  moveToAddressableArea = 4, moveToAddressableAreaForDropTip = 4, moveToCoordinates = 4,
  moveRelative = 2, moveLabware = 30, home = 20, retractAxis = 3, configureForVolume = 1,
  prepareToAspirate = 2, configureNozzleLayout = 1, liquidProbe = 6, tryLiquidProbe = 6,
  verifyTipPresence = 1, getTipPresence = 1
)
command_seconds_other <- 2

#' Estimate a run's duration
#'
#' From the robot's analysis of the protocol with this sample sheet (the
#' list of commands it will run). When earlier runs of the same protocol
#' are in the run log, their seconds per step are used (median of up to
#' the last 10 that ran to the end); otherwise each command gets a typical
#' duration (`command_seconds`), and delays, waits and module holds count
#' in full.
#' @param commands Commands from the protocol analysis.
#' @param protocol Protocol title, to look up earlier runs.
#' @param runs Run log ([runs_log()]), or `NULL`.
#' @return A list: `seconds`, `steps` (commands), `method` ("history" or
#'   "steps") and `n_runs` (earlier runs used).
#' @export
estimate_run <- function(commands, protocol = NULL, runs = NULL) {
  steps <- length(commands)
  waits <- sum(vapply(commands, wait_seconds, 0))
  if (!is.null(runs) && nrow(runs) && !is.null(protocol)) {
    past <- runs[runs$protocol %in% protocol & runs$outcome %in% "succeeded" &
                   is.finite(runs$minutes) & runs$minutes > 0 & is.finite(runs$steps) & runs$steps > 0, , drop = FALSE]
    past <- utils::tail(past, 10)
    if (nrow(past) >= 2) {
      per_step <- stats::median(past$minutes * 60 / past$steps)
      return(list(seconds = per_step * steps, steps = steps, method = "history", n_runs = nrow(past)))
    }
  }
  types <- vapply(commands, function(c) c$commandType %||% "", "")
  secs <- ifelse(types %in% names(command_seconds), command_seconds[types], command_seconds_other)
  secs[grepl("^load", types) | types %in% c("comment", "waitForResume", "pause", "custom", "waitForDuration", "delay")] <- 0
  list(seconds = sum(secs) + waits, steps = steps, method = "steps", n_runs = 0L)
}

# Time a command waits on purpose: delays, module holds.
wait_seconds <- function(c) {
  p <- c$params %||% list()
  type <- c$commandType %||% ""
  if (type %in% c("waitForDuration", "delay")) return(as.numeric(p$seconds %||% 0) + 60 * as.numeric(p$minutes %||% 0))
  if (grepl("(runProfile|waitForBlockTemperature|waitForLidTemperature|waitForTemperature)$", type)) {
    return(as.numeric(p$holdTimeSeconds %||% 0) + 60)
  }
  if (grepl("^absorbanceReader/read$", type)) return(30)
  0
}

format_minutes <- function(secs) {
  if (!is.finite(secs)) return("unknown")
  m <- secs / 60
  if (m < 1) "less than a minute" else if (m < 90) sprintf("%d min", round(m)) else sprintf("%.1f h", m / 60)
}

# "about 8 min", but "less than a minute" on its own.
about_minutes <- function(secs) {
  m <- format_minutes(secs)
  if (m %in% c("less than a minute", "unknown")) m else paste("about", m)
}

estimate_html <- function(est) {
  if (is.null(est) || !est$steps) return("")
  how <- if (identical(est$method, "history")) {
    sprintf("from %d earlier run%s of this protocol", est$n_runs, if (est$n_runs == 1) "" else "s")
  } else {
    "from the robot's plan; it gets more accurate after a few runs of this protocol"
  }
  log_line(sprintf("Expected run time: %s (%d steps, %s). Follow the progress in the Progress field above.",
                   about_minutes(est$seconds), est$steps, how))
}

#' Progress of a run, as text
#' @param done Steps done.
#' @param total Steps expected.
#' @param expected_seconds Expected run time.
#' @param elapsed Seconds since the run started (`NA` before it starts).
#' @return For example "45\% done, about 8 min left".
#' @export
progress_text <- function(done, total, expected_seconds, elapsed = NA) {
  if (!is.finite(total) || total <= 0) return(NA_character_)
  frac <- min(done / total, 0.99)
  left <- if (is.finite(elapsed) && done >= 5) elapsed / done * max(total - done, 0) else expected_seconds * (1 - frac)
  sprintf("%d%% done, %s left", floor(100 * frac), about_minutes(left))
}

# Write the Progress field when the shown text changes (whole 5% steps and
# minutes), so eLabFTW is not written on every pass.
update_progress <- function(cfg, exp_id, st, run) {
  if (!isTRUE(cfg$progress) || is.null(st$expected_steps)) return(st)
  if (identical(run$status, "running") && is.null(st$t_started)) st$t_started <- Sys.time()
  elapsed <- if (is.null(st$t_started)) NA else as.numeric(difftime(Sys.time(), st$t_started, units = "secs"))
  txt <- if (run$status %in% flex_terminal_states) {
    switch(run$status, succeeded = "Done", sprintf("%s at %d%%", tools::toTitleCase(run$status),
                                                   floor(100 * min(st$done / st$expected_steps, 1))))
  } else if (!isTRUE(st$started) && !identical(run$status, "running")) {
    sprintf("Waiting for Play; %s once started", about_minutes(st$expected_seconds))
  } else {
    pct <- 5 * floor(20 * min(st$done / st$expected_steps, 0.99))
    sprintf("%s%s", sub("^\\d+%", paste0(pct, "%"), progress_text(st$done, st$expected_steps, st$expected_seconds, elapsed)),
            if (run$status %in% c("paused", "blocked-by-open-door", "awaiting-recovery")) " (paused)" else "")
  }
  if (identical(txt, st$progress_shown)) return(st)
  ok <- tryCatch({
    elab_set_experiment_fields(cfg, exp_id, list(Progress = list(type = "text", value = txt, readonly = TRUE)),
                               group = "Flex run")
    TRUE
  }, error = function(e) {
    if (is_lock_error(e)) stop(e)
    message(sprintf("[%s] experiment %s: progress not written: %s", format(Sys.time()), exp_id, conditionMessage(e)))
    FALSE
  })
  if (ok) st$progress_shown <- txt
  st
}
