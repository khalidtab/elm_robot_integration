# Runs started on the robot itself (touchscreen or Opentrons App) rather
# than from eLabFTW. The bridge notices them on the robot's run list and
# gives each one an eLabFTW experiment, which it then follows like any
# other run: live steps, run record, files, booking, lock and timestamp.

#' Runs on the robot
#' @param cfg A [bridge_config()].
#' @return List of run summaries (`id`, `status`, `protocolId`,
#'   `createdAt`, ...), as the robot lists them (it keeps its last 20 runs).
#' @export
flex_runs <- function(cfg) flex_data(flex_req(cfg, "runs")) %||% list()

#' A protocol stored on the robot
#' @param cfg A [bridge_config()].
#' @param protocol_id Protocol id on the robot.
#' @return Protocol record (`id`, `metadata`, `files`, ...).
#' @export
flex_protocol <- function(cfg, protocol_id) flex_data(flex_req(cfg, "protocols", protocol_id))

#' Give robot-started runs an eLabFTW experiment
#'
#' Called by [bridge_tick()] when `cfg$capture_robot_runs` is on. The first
#' time, it only notes the runs already on the robot, so old runs are left
#' alone. After that, each new run that the bridge did not create gets an
#' experiment once it has started (or ended): titled after its protocol,
#' tagged `flex-run:<id>` and `robot-started`, linked to the protocol
#' Resource (and made from its template) when there is one, with the
#' run's sample sheet attached and its samples linked when the sheet has
#' an `elab_id` column. The experiment is then followed like any other
#' run.
#' @param cfg A [bridge_config()].
#' @param state Bridge state.
#' @return Updated state.
#' @export
bridge_capture <- function(cfg, state = list()) {
  runs <- flex_runs(cfg)
  ids <- vapply(runs, function(r) as.character(r$id %||% ""), "")
  meta <- state$.meta %||% list()
  ours <- unlist(lapply(state[names(state) != ".meta"], function(s) s$run_id))
  if (is.null(meta$known_runs)) {
    meta$known_runs <- ids
    state$.meta <- meta
    return(state)
  }
  for (i in seq_along(runs)) {
    r <- runs[[i]]
    if (ids[i] %in% c(meta$known_runs, ours) || identical(r$status %||% "idle", "idle")) next
    state <- tryCatch({
      s <- capture_run(cfg, r, state)
      message(sprintf("[%s] run %s was started on the robot; experiment %s made for it", format(Sys.time()), ids[i],
                      attr(s, "exp_id")))
      attr(s, "exp_id") <- NULL
      s
    }, error = function(e) {
      message(sprintf("[%s] robot-started run %s not recorded: %s", format(Sys.time()), ids[i], conditionMessage(e)))
      state
    })
    meta <- state$.meta %||% meta
    meta$known_runs <- c(meta$known_runs, ids[i])
    state$.meta <- meta
  }
  # The robot forgets old runs; so can we.
  state$.meta$known_runs <- intersect(unique(c(state$.meta$known_runs, ours)), ids)
  state
}

capture_run <- function(cfg, run, state) {
  run_id <- as.character(run$id)
  proto <- tryCatch(flex_protocol(cfg, run$protocolId), error = function(e) NULL)
  pname <- proto$metadata$protocolName %||% tools::file_path_sans_ext(basename(
    Filter(function(f) identical(f$role, "main"), proto$files %||% list())[[1]]$name %||% "protocol"))
  item <- Filter(function(i) identical(i$title, pname), elab_items_in_category(cfg, cfg$protocol_category))
  item_id <- if (length(item)) as.integer(item[[1]]$id) else NA_integer_
  tid <- if (!is.na(item_id)) protocol_template_id(cfg, item_id) else NA_integer_
  started <- run$startedAt %||% run$createdAt %||% format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  when <- format(as.POSIXct(sub("\\.\\d+", "", started), format = "%Y-%m-%dT%H:%M:%S", tz = "UTC"),
                 "%Y-%m-%d %H:%M", tz = cfg$elab_tz %||% "")
  title <- sprintf("Robot run: %s (%s)", pname, when)

  body <- if (is.na(tid)) stats::setNames(list(), character()) else list(template = tid)
  resp <- elab_req(cfg, "experiments") |>
    httr2::req_body_json(body, auto_unbox = TRUE) |>
    httr2::req_perform()
  exp_id <- as.integer(sub(".*/", "", httr2::resp_header(resp, "Location")))
  # The template's how-to is for students starting a run from eLabFTW.
  made <- elab_experiment(cfg, exp_id)
  body <- gsub(paste0("(?s)<h3>", howto_heading, "</h3>\\s*<ol>.*?</ol>"), "", made$body %||% "", perl = TRUE)
  elab_patch_experiment(cfg, exp_id, c(list(title = title), if (!identical(body, made$body %||% "")) list(body = body)))
  elab_add_tag(cfg, exp_id, paste0("flex-run:", run_id))
  elab_add_tag(cfg, exp_id, "robot-started")
  exp <- elab_experiment(cfg, exp_id)
  have <- elab_linked_item_ids(exp)
  if (!is.na(item_id) && !item_id %in% have) elab_link_item(cfg, "experiments", exp_id, item_id)

  # The run's sample sheet, when it has one.
  samples <- data.frame(elab_id = integer(), name = character(), Well = character())
  csv <- Filter(function(p) identical(p$type, "csv_file") && !is.null(p$file$id), run$runTimeParameters %||% list())
  if (length(csv)) {
    tryCatch({
      dir <- tempfile("robot-run-")
      dir.create(dir)
      path <- flex_download_file(cfg, csv[[1]]$file$id, dir)
      elab_upload(cfg, exp_id, path, "Sample sheet the run was started with on the robot")
      sh <- utils::read.csv(text = readLines(path, warn = FALSE), check.names = FALSE, stringsAsFactors = FALSE, colClasses = "character")
      if ("elab_id" %in% names(sh)) {
        ids <- unique(stats::na.omit(suppressWarnings(as.integer(sh$elab_id))))
        for (id in setdiff(ids, c(have, item_id))) {
          tryCatch(elab_link_item(cfg, "experiments", exp_id, id),
                   error = function(e) message("Sample ", id, " not linked: ", conditionMessage(e)))
        }
        sh$elab_id <- suppressWarnings(as.integer(sh$elab_id))
        samples <- sh[, intersect(c("elab_id", "name", "Well", "Destination well"), names(sh)), drop = FALSE]
      }
    }, error = function(e) message("Robot run sample sheet not read: ", conditionMessage(e)))
  }

  elab_append_body(cfg, exp_id, paste0(
    "<h2>Opentrons Flex run started on the robot</h2>",
    log_line(sprintf(paste(
      "Run %s of %s was started on the robot (touchscreen or Opentrons App), not from eLabFTW, so the bridge",
      "made this experiment to record it. Whoever ran it: add your name and what the run was for."), run_id, pname)),
    if (is.na(item_id)) log_line(sprintf("No '%s' Resource is called %s, so none is linked.", cfg$protocol_category, pname)),
    if (nrow(samples)) paste0("<h3>Samples</h3>", html_table(samples))
  ))

  st <- list(run_id = run_id, status = "idle", seen = 0L, done = 0L,
             protocol_item = if (!is.na(item_id)) item_id, protocol_title = pname,
             samples = samples, robot_started = TRUE)
  if (isTRUE(cfg$equipment)) {
    st$equipment_id <- tryCatch({
      state <- ensure_equipment(cfg, state)
      eq_id <- state$.meta$equipment_id
      if (!eq_id %in% c(have, item_id)) elab_link_item(cfg, "experiments", exp_id, eq_id)
      if (isTRUE(cfg$book_robot)) {
        st$event_start <- Sys.time()
        st$event_id <- elab_book(cfg, eq_id, st$event_start, st$event_start + cfg$booking_minutes * 60,
                                 sprintf("Experiment %s: %s", exp_id, title))
      }
      eq_id
    }, error = function(e) {
      message(sprintf("[%s] experiment %s: equipment/booking skipped: %s", format(Sys.time()), exp_id, conditionMessage(e)))
      NULL
    })
  }
  elab_set_status(cfg, exp_id, cfg$status_running)
  state[[as.character(exp_id)]] <- st
  attr(state, "exp_id") <- exp_id
  state
}
