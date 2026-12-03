# What the bridge writes into the experiment when a run ends, beyond the
# status line and the JSON log: a run summary (timings, instruments with
# serial numbers and calibration dates, labware, offsets, parameter values,
# errors), eLabFTW steps for the run's milestones, and any files the run
# produced on the robot.

#' Summarise a finished run
#'
#' @param run Run record from [flex_run()].
#' @param commands Commands from [flex_run_commands()].
#' @param instruments From [flex_instruments()] (may be empty).
#' @param errors From [flex_run_errors()] (may be empty).
#' @return A list of data frames and numbers; see [run_summary_html()].
#' @export
run_summary <- function(run, commands, instruments = list(), errors = list()) {
  ok_cmds <- Filter(function(c) identical(c$status, "succeeded"), commands)
  type_n <- function(t) sum(vapply(ok_cmds, function(c) identical(c$commandType, t), logical(1)))
  vol <- function(t) sum(vapply(ok_cmds, function(c) {
    if (identical(c$commandType, t)) as.numeric(c$params$volume %||% 0) else 0
  }, numeric(1)))

  inst_by_mount <- list()
  for (i in instruments) inst_by_mount[[i$mount %||% ""]] <- i
  pip <- lapply(run$pipettes %||% list(), function(p) {
    i <- inst_by_mount[[p$mount %||% ""]] %||% list()
    c(mount = p$mount %||% "", model = p$pipetteName %||% i$instrumentModel %||% "",
      serial = i$serialNumber %||% "",
      calibrated = i$data$calibratedOffset$last_modified %||% "not calibrated")
  })
  gr <- Filter(function(i) identical(i$instrumentType, "gripper"), instruments)
  if (length(gr)) {
    pip <- c(pip, list(c(mount = "extension", model = gr[[1]]$instrumentModel %||% "gripper",
                         serial = gr[[1]]$serialNumber %||% "",
                         calibrated = gr[[1]]$data$calibratedOffset$last_modified %||% "not calibrated")))
  }

  offsets <- lapply(run$labwareOffsets %||% list(), function(o) {
    c(slot = o$location$slotName %||% "", labware = sub("^.*/(.*)/\\d+$", "\\1", o$definitionUri %||% ""),
      x = fmt_num(o$vector$x), y = fmt_num(o$vector$y), z = fmt_num(o$vector$z))
  })
  all_lw <- run[["labware"]] %||% list()
  all_lw <- all_lw[!duplicated(vapply(all_lw, function(l) l$id %||% "", ""))]
  labware <- lapply(Filter(function(l) !grepl("trash", l$loadName %||% ""), all_lw), function(l) {
    c(slot = location_slot(l$location, all_lw, run$modules %||% list()), labware = l$loadName %||% "",
      label = l$displayName %||% "")
  })
  params <- lapply(Filter(function(p) !identical(p$type, "csv_file"), run$runTimeParameters %||% list()),
                   function(p) c(parameter = p$displayName %||% p$variableName, value = format_param(p$value)))
  errs <- c(errors, run$errors %||% list())
  errs <- errs[!duplicated(vapply(errs, function(e) e$id %||% paste(e$errorType, e$detail), ""))]
  errors_df <- lapply(errs, function(e) {
    c(time = e$createdAt %||% "", error = e$errorType %||% "", detail = e$detail %||% "")
  })

  started <- parse_time(run$startedAt)
  ended <- parse_time(run$completedAt)
  list(
    status = run$status,
    started = started, ended = ended,
    minutes = if (!is.na(started) && !is.na(ended)) round(as.numeric(difftime(ended, started, units = "mins")), 1) else NA,
    steps = length(commands),
    tips = type_n("pickUpTip"),
    aspirated = vol("aspirate"),
    dispensed = vol("dispense"),
    instruments = rows_df(pip, c("mount", "model", "serial", "calibrated")),
    labware = rows_df(labware, c("slot", "labware", "label")),
    offsets = rows_df(offsets, c("slot", "labware", "x", "y", "z")),
    params = rows_df(params, c("parameter", "value")),
    errors = rows_df(errors_df, c("time", "error", "detail"))
  )
}

rows_df <- function(rows, cols) {
  if (!length(rows)) {
    return(as.data.frame(stats::setNames(replicate(length(cols), character(), FALSE), cols)))
  }
  as.data.frame(do.call(rbind, lapply(rows, function(r) r[cols])), stringsAsFactors = FALSE)
}

fmt_num <- function(x) if (is.null(x)) "" else formatC(as.numeric(x), format = "f", digits = 2)

parse_time <- function(x) {
  if (is.null(x)) return(as.POSIXct(NA))
  as.POSIXct(sub("(\\.\\d+)?(Z|[+-]\\d\\d:?\\d\\d)$", "", x), format = "%Y-%m-%dT%H:%M:%S", tz = "UTC")
}

#' @rdname run_summary
#' @param s A run summary.
#' @export
run_summary_html <- function(s) {
  section <- function(title, df) {
    if (!nrow(df)) return("")
    names(df) <- tools::toTitleCase(names(df))
    paste0("<h3>", title, "</h3>", html_table(df))
  }
  paste0(
    "<h2>Run summary</h2><ul>",
    sprintf("<li>Outcome: <strong>%s</strong></li>", html_escape(s$status)),
    if (!is.na(s$minutes)) sprintf("<li>Run time: %s min (%s to %s UTC)</li>", s$minutes,
                                   format(s$started, "%H:%M"), format(s$ended, "%H:%M")),
    sprintf("<li>%d steps, %d tips used, %s uL aspirated, %s uL dispensed</li>",
            s$steps, s$tips, format(s$aspirated), format(s$dispensed)),
    "</ul>",
    section("Instruments", s$instruments),
    section("Parameters", s$params),
    section("Labware", s$labware),
    section("Labware position offsets", s$offsets),
    section("Errors (including recovered ones)", s$errors)
  )
}

#' Milestones of a run, as eLabFTW steps
#'
#' Pauses and their messages, failed steps, and the protocol's own
#' `protocol.comment()` lines when there are at most `max_comments` of them
#' (otherwise one step counting them). Ends with the outcome.
#'
#' @param commands From [flex_run_commands()].
#' @param run Run record.
#' @param max_comments See above.
#' @return Character vector of step texts.
#' @export
run_steps <- function(commands, run, max_comments = 20) {
  when <- function(c) {
    t <- parse_time(c$completedAt %||% c$startedAt %||% c$createdAt)
    if (is.na(t)) "" else paste0(format(t, "%H:%M"), " UTC: ")
  }
  comments <- Filter(function(c) identical(c$commandType, "comment"), commands)
  out <- character()
  load <- Filter(function(c) grepl("^load", c$commandType %||% ""), commands)
  if (length(load)) out <- c(out, sprintf("%sDeck loaded (%d items).", when(load[[length(load)]]), length(load)))
  for (c in commands) {
    if (identical(c$commandType, "comment") && length(comments) <= max_comments) {
      out <- c(out, paste0(when(c), c$params$message %||% ""))
    } else if (c$commandType %in% c("waitForResume", "pause")) {
      out <- c(out, paste0(when(c), "Paused: ", c$params$message %||% ""))
    } else if (identical(c$status, "failed")) {
      out <- c(out, paste0(when(c), "Failed: ", describe_command(c), ". ", c$error$detail %||% ""))
    }
  }
  if (length(comments) > max_comments) out <- c(out, sprintf("%d protocol comments (see run log).", length(comments)))
  c(out, sprintf("Run %s.", run$status))
}

#' Ids of data files a run wrote on the robot (e.g. plate reader output)
#' @param commands From [flex_run_commands()].
#' @export
run_output_file_ids <- function(commands) {
  # GUESS: commands that write files report them as result$fileIds.
  ids <- unlist(lapply(commands, function(c) c$result$fileIds %||% c$result$fileId))
  unique(as.character(ids))
}

# Everything the richer run record adds. Each part is independent: a failure
# is logged into the experiment and the rest carries on. Returns the run
# summary, consumables running low and any plate reader results.
write_run_record <- function(cfg, exp_id, run_id, run, commands, st) {
  notes <- character()
  attempt <- function(what, expr) {
    tryCatch(expr, error = function(e) {
      notes <<- c(notes, sprintf("%s skipped: %s", what, conditionMessage(e)))
      NULL
    })
  }
  instruments <- if (isTRUE(cfg$run_record)) attempt("Instrument details", flex_instruments(cfg)) %||% list() else list()
  errors <- if (isTRUE(cfg$run_record)) attempt("Robot error list", flex_run_errors(cfg, run_id)) %||% list() else list()
  s <- run_summary(run, commands, instruments, errors)
  if (isTRUE(cfg$run_record)) {
    attempt("Run summary", elab_append_body(cfg, exp_id, run_summary_html(s)))
    steps <- if (isTRUE(cfg$live_steps)) {
      # The rest were written while the run went.
      sprintf("Run %s.", run$status)
    } else {
      run_steps(commands, run)
    }
    attempt("Steps", for (txt in steps) elab_add_step(cfg, exp_id, txt))
  }
  results <- NULL
  if (isTRUE(cfg$output_files)) {
    for (fid in run_output_file_ids(commands)) {
      attempt(paste("Output file", fid), {
        path <- flex_download_file(cfg, fid)
        elab_upload(cfg, exp_id, path, "Data file written by the Flex during the run")
        notes <- c(notes, sprintf("Attached robot output file %s.", basename(path)))
        if (length(st$samples) && grepl("\\.(csv|txt|tsv)$", path, ignore.case = TRUE)) {
          # A plate reader export: write the values back to the samples.
          res <- tryCatch(results_import(cfg, exp_id, path, samples = as.data.frame(st$samples, stringsAsFactors = FALSE),
                                         attach = FALSE),
                          error = function(e) NULL)
          if (!is.null(res)) results <- res
        }
      })
    }
  }
  if (isTRUE(cfg$update_inventory) && length(st$samples)) {
    attempt("Inventory update", {
      changes <- inventory_update(cfg, commands, st$samples)
      if (nrow(changes)) elab_append_body(cfg, exp_id, paste0("<h3>Inventory updated</h3>", html_table(changes)))
    })
  }
  low <- character()
  used <- ""
  if (isTRUE(cfg$track_consumables)) {
    attempt("Consumables", {
      ch <- consumables_update(cfg, run, commands)
      low <- attr(ch, "low")
      if (nrow(ch)) used <- paste(sprintf("%s: %s", ch[[1]], ch[[2]]), collapse = "; ")
      if (nrow(ch)) {
        ch$Before <- format(ch$Before)
        ch$After <- format(ch$After)
        elab_append_body(cfg, exp_id, paste0("<h3>Consumables used</h3>", html_table(ch),
                                             if (length(low)) log_line(paste0("Running low: ", paste(low, collapse = ", "), "."))))
      }
    })
  }
  if (length(notes)) elab_append_body(cfg, exp_id, paste(vapply(notes, log_line, ""), collapse = ""))
  invisible(list(notes = notes, summary = s, low = low, results = results, consumables = used))
}
