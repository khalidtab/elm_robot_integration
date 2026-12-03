# After a run: the run's numbers as experiment fields and in the run log
# (for the dashboard), then a trusted timestamp and a lock.

#' Timestamp and lock a finished experiment
#'
#' Called by the bridge as the very last write when a run ends (when
#' `cfg$timestamp_after` / `cfg$lock_after` are on). A timestamp that fails
#' (for instance when no timestamp authority is set up) is noted in the
#' experiment and the lock still happens.
#' @param cfg A [bridge_config()].
#' @param exp_id Experiment id.
#' @return Character vector of what was done, invisibly.
#' @export
finalize_experiment <- function(cfg, exp_id) {
  done <- character()
  if (isTRUE(cfg$timestamp_after)) {
    ok <- tryCatch({
      elab_timestamp(cfg, exp_id)
      TRUE
    }, error = function(e) {
      tryCatch(elab_append_body(cfg, exp_id, log_line(paste0(
        "No trusted timestamp: ", elab_error_text(e$resp) %|NA|% conditionMessage(e),
        ". The eLabFTW sysadmin sets up timestamping under Sysadmin panel > Timestamping."))),
        error = function(e2) NULL)
      FALSE
    })
    if (ok) done <- c(done, "timestamped")
  }
  if (isTRUE(cfg$lock_after)) {
    ok <- tryCatch({
      elab_lock(cfg, exp_id)
      TRUE
    }, error = function(e) {
      message(sprintf("[%s] experiment %s: not locked: %s", format(Sys.time()), exp_id, conditionMessage(e)))
      FALSE
    })
    if (ok) done <- c(done, "locked")
  }
  if (length(done)) message(sprintf("[%s] experiment %s %s", format(Sys.time()), exp_id, paste(done, collapse = " and ")))
  invisible(done)
}

run_log_columns <- c("finished", "experiment", "title", "owner", "protocol", "run_id", "outcome", "started", "ended",
                     "minutes", "steps", "tips", "aspirated_ul", "samples", "errors", "controls", "practice",
                     "consumables", "expected_minutes")

# One row for the run log and the experiment's "Flex run" fields.
run_record_row <- function(cfg, exp, st, run, s, consumables = "") {
  errs <- vapply(run$errors %||% list(), function(e) e$detail %||% e$errorType %||% "", "")
  fmt <- function(t) if (is.na(t)) "" else format(t, "%Y-%m-%d %H:%M:%S", tz = cfg$elab_tz %||% "")
  data.frame(
    finished = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    experiment = as.integer(exp$id), title = exp$title %||% "", owner = exp$fullname %||% "",
    protocol = st$protocol_title %||% "", run_id = st$run_id, outcome = run$status %||% "",
    started = fmt(s$started), ended = fmt(s$ended), minutes = s$minutes %||% NA,
    steps = s$steps, tips = s$tips, aspirated_ul = s$aspirated,
    samples = NROW(st$samples), errors = paste(errs, collapse = "; "),
    controls = paste(st$controls %||% character(), collapse = ", "),
    practice = is_simulated(cfg), consumables = consumables %||% "",
    expected_minutes = if (is.null(st$expected_seconds)) NA else round(st$expected_seconds / 60, 1),
    stringsAsFactors = FALSE
  )
}

record_run <- function(cfg, exp_id, row) {
  fields <- list(
    "Flex run id" = list(type = "text", value = row$run_id, readonly = TRUE),
    "Outcome" = list(type = "text", value = row$outcome, readonly = TRUE),
    "Started" = list(type = "text", value = row$started, readonly = TRUE),
    "Run time (min)" = list(type = "number", value = format(row$minutes), readonly = TRUE),
    "Steps" = list(type = "number", value = format(row$steps), readonly = TRUE),
    "Tips used" = list(type = "number", value = format(row$tips), readonly = TRUE)
  )
  tryCatch(elab_set_experiment_fields(cfg, exp_id, fields, group = "Flex run"),
           error = function(e) message("Run fields not written: ", conditionMessage(e)))
  if (nzchar(cfg$run_log %||% "")) {
    tryCatch({
      migrate_run_log(cfg$run_log)
      new <- !file.exists(cfg$run_log)
      utils::write.table(row[run_log_columns], cfg$run_log, sep = ",", row.names = FALSE, col.names = new,
                         append = !new, qmethod = "double")
    }, error = function(e) message("Run log not written: ", conditionMessage(e)))
  }
  invisible(row)
}

# A run log written by an older elmflex lacks the newer columns: add them,
# so new rows line up.
migrate_run_log <- function(path) {
  if (!file.exists(path)) return(invisible())
  head <- names(utils::read.csv(path, nrows = 1, check.names = FALSE))
  if (identical(head, run_log_columns)) return(invisible())
  old <- utils::read.csv(path, stringsAsFactors = FALSE, colClasses = "character", check.names = FALSE)
  for (n in setdiff(run_log_columns, names(old))) old[[n]] <- rep("", nrow(old))
  utils::write.csv(old[run_log_columns], path, row.names = FALSE, na = "")
  invisible()
}

#' Finished runs, for the dashboard
#'
#' `runs_log()` reads the bridge's run log (one row per finished run).
#' `runs_from_elab()` rebuilds the same table from eLabFTW, from the
#' "Flex run" fields the bridge writes into each experiment, for runs from
#' before the log existed or from another computer.
#' @param cfg A [bridge_config()].
#' @param path Run log file.
#' @param limit How many recent experiments to look through.
#' @return Data frame with one row per run.
#' @export
runs_log <- function(cfg = NULL, path = cfg$run_log) {
  empty <- as.data.frame(stats::setNames(replicate(length(run_log_columns), character(), FALSE), run_log_columns))
  if (is.null(path) || !file.exists(path)) return(tidy_runs(empty))
  tidy_runs(utils::read.csv(path, stringsAsFactors = FALSE, colClasses = "character"))
}

#' @rdname runs_log
#' @export
runs_from_elab <- function(cfg, limit = 1000) {
  exps <- elab_req(cfg, "experiments") |> httr2::req_url_query(limit = limit) |> elab_json()
  exps <- Filter(function(e) any(grepl("flex-run:", unlist(e$tags))), exps)
  rows <- lapply(exps, function(e) {
    full <- tryCatch(elab_experiment(cfg, e$id), error = function(x) NULL)
    if (is.null(full)) return(NULL)
    f <- extra_fields(full$metadata)
    if (is.null(f[["Outcome"]])) return(NULL)
    links <- full$items_links %||% list()
    prot <- Filter(function(l) identical(l$category_title, cfg$protocol_category), links)
    data.frame(
      finished = full$modified_at %||% "", experiment = as.character(full$id), title = full$title %||% "",
      owner = full$fullname %||% "", protocol = if (length(prot)) prot[[1]]$title %||% "" else "",
      run_id = f[["Flex run id"]] %||% "", outcome = f[["Outcome"]] %||% "", started = f[["Started"]] %||% "",
      ended = "", minutes = f[["Run time (min)"]] %||% "", steps = f[["Steps"]] %||% "", tips = f[["Tips used"]] %||% "",
      aspirated_ul = "", samples = "", errors = "", controls = "", practice = "", consumables = "",
      expected_minutes = f[["Expected run time (min)"]] %||% "",
      stringsAsFactors = FALSE
    )
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) return(runs_log(path = NULL))
  tidy_runs(do.call(rbind, rows))
}

tidy_runs <- function(d) {
  for (n in setdiff(run_log_columns, names(d))) d[[n]] <- rep("", nrow(d))
  for (n in c("minutes", "steps", "tips", "aspirated_ul", "samples", "expected_minutes")) d[[n]] <- suppressWarnings(as.numeric(d[[n]]))
  d$consumables[is.na(d$consumables)] <- ""
  d$experiment <- suppressWarnings(as.integer(d$experiment))
  d$started <- as.POSIXct(d$started, format = "%Y-%m-%d %H:%M:%S")
  d$practice <- d$practice %in% c("TRUE", "true", TRUE)
  d$owner[is.na(d$owner) | !nzchar(d$owner)] <- "(unknown)"
  d$protocol[is.na(d$protocol) | !nzchar(d$protocol)] <- "(unknown)"
  d
}

#' Summary tables of finished runs
#' @param runs From [runs_log()] or [runs_from_elab()].
#' @param by Column to group by, e.g. `"owner"` or `"protocol"`.
#' @return Data frame: runs, succeeded, failed, stopped, failure rate (%
#'   of runs that ran to the end, so stopped runs are not counted), stop
#'   rate (% of all runs), robot hours, tips, per group.
#' @export
runs_summary <- function(runs, by = "owner") {
  if (!nrow(runs)) {
    return(data.frame(group = character(), runs = integer(), succeeded = integer(), failed = integer(), stopped = integer(),
                      failure_rate = numeric(), stop_rate = numeric(), hours = numeric(), tips = numeric()))
  }
  g <- split(runs, runs[[by]])
  out <- do.call(rbind, lapply(names(g), function(k) {
    d <- g[[k]]
    data.frame(group = k, runs = nrow(d), succeeded = sum(d$outcome == "succeeded"), failed = sum(d$outcome == "failed"),
               stopped = sum(d$outcome == "stopped"),
               failure_rate = if (any(d$outcome %in% c("succeeded", "failed"))) {
                 round(100 * sum(d$outcome == "failed") / sum(d$outcome %in% c("succeeded", "failed")), 1)
               } else NA_real_,
               stop_rate = round(100 * mean(d$outcome == "stopped"), 1),
               hours = round(sum(d$minutes, na.rm = TRUE) / 60, 2), tips = sum(d$tips, na.rm = TRUE),
               stringsAsFactors = FALSE)
  }))
  names(out)[1] <- by
  out[order(-out$runs), , drop = FALSE]
}

#' Open the run dashboard
#'
#' A Shiny app with runs per student and protocol, failure rates, robot
#' time and tip use, read from the run log (or from eLabFTW).
#' @param ... Passed to [shiny::runApp()].
#' @export
run_dashboard <- function(...) {
  if (!requireNamespace("shiny", quietly = TRUE)) stop("Install the 'shiny' package first.", call. = FALSE)
  shiny::runApp(system.file("dashboard", package = "elmflex"), ...)
}
