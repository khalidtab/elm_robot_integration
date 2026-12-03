# A simulated Opentrons Flex, so the whole eLabFTW flow can be rehearsed
# without a robot. It answers the robot HTTP API calls the bridge makes,
# inside the R process (no network port): set FLEX_HOST=simulator, or call
# practice_mode(). eLabFTW requests still go to the real eLabFTW.
#
# A simulated run waits like the real robot does after the bridge creates
# it. Where an operator would press Play, the simulator starts the run by
# itself after `play_after` seconds, then finishes one step every
# `step_seconds`. Steps come from the sample sheet: per sample, pick up a
# tip, aspirate from its well, dispense into the same well of the
# destination plate, drop the tip. A sample whose name matches
# `fail_pattern` (default: the word FAIL) makes its aspirate step fail, so
# failures can be rehearsed too.

# Host name (FLEX_HOST) that selects the simulated Flex.
simulator_host <- "simulator"

#' Is this configuration pointed at the simulated Flex?
#' @param cfg A [bridge_config()].
#' @export
is_simulated <- function(cfg) {
  identical(httr2::url_parse(cfg$flex_url)$hostname, simulator_host)
}

#' A simulated Opentrons Flex
#'
#' Returns an object whose `handler` answers the Flex HTTP API requests the
#' package makes. You rarely need it directly: [practice_mode()] and
#' [bridge_run()] with `FLEX_HOST=simulator` set it up, and
#' [with_flex_simulator()] lets you try single calls such as
#' [flex_health()].
#'
#' @param play_after Seconds after a run is created before the simulated
#'   operator presses Play. `NA` waits for a Play action from the bridge
#'   (`bridge_config(auto_play = TRUE)`).
#' @param step_seconds Seconds per simulated step.
#' @param fail_pattern Regular expression (case-insensitive) on sample
#'   names. A matching sample's aspirate step fails and the run ends as
#'   failed. `NULL` turns this off.
#' @param state_file Where runs are remembered, so a restarted bridge can
#'   keep following a simulated run. `NULL` keeps them in memory only.
#' @param plate_reader End each successful run with a simulated plate
#'   reader read that writes an absorbance file for the samples, so the
#'   results import can be rehearsed.
#' @return An environment with `handler(req)`, `runs`, `reset()` and
#'   `clock()` (seconds; replace it to fast-forward in tests).
#' @export
flex_simulator <- function(play_after = 20, step_seconds = 3, fail_pattern = "\\bFAIL\\b",
                           state_file = NULL, plate_reader = TRUE) {
  sim <- new.env()
  sim$plate_reader <- plate_reader
  sim$play_after <- play_after
  sim$step_seconds <- step_seconds
  sim$fail_pattern <- fail_pattern
  sim$state_file <- state_file
  sim$clock <- function() as.numeric(Sys.time())
  sim$reset <- function() {
    sim$runs <- list(); sim$files <- list(); sim$protocols <- list(); sim$n <- 0L
    sim_save(sim)
  }
  loaded <- if (!is.null(state_file) && file.exists(state_file)) {
    tryCatch(readRDS(state_file), error = function(e) NULL)
  }
  sim$runs <- loaded$runs %||% list()
  sim$files <- loaded$files %||% list()
  sim$protocols <- loaded$protocols %||% list()
  sim$n <- loaded$n %||% 0L
  sim$handler <- function(req) sim_handle(sim, req)
  sim
}

#' Run code with Flex requests answered by the simulator
#'
#' @param code Code to run, e.g. `flex_health(cfg)`.
#' @param sim A [flex_simulator()].
#' @examples
#' \dontrun{
#' cfg <- bridge_config(flex_host = "simulator")
#' with_flex_simulator(flex_health(cfg))
#' }
#' @export
with_flex_simulator <- function(code, sim = flex_simulator()) {
  httr2::with_mocked_responses(sim_mock(sim), code)
}

# The simulator's handler, passing anything else to a mock that is already
# in place (tests), or to the network.
sim_mock <- function(sim) {
  prev <- getOption("httr2_mock")
  if (is.null(prev)) return(sim$handler)
  function(req) sim$handler(req) %||% prev(req)
}

#' Practice mode: the bridge with a simulated Flex
#'
#' Runs the bridge against your real eLabFTW and a simulated robot, so
#' students (and you) can rehearse the whole flow: start an experiment from
#' a template, link or scan samples, set it to *Ready for Flex*, and watch
#' the run being written back. Nothing is sent to a robot.
#'
#' The same thing happens when the background service runs with
#' `FLEX_HOST=simulator` in `~/.Renviron`.
#'
#' @param cfg A [bridge_config()]. Its robot address is replaced by the
#'   simulator.
#' @param every Seconds between bridge passes.
#' @param play_after,step_seconds,fail_pattern See [flex_simulator()].
#' @param ticks Stop after this many passes (default: run until
#'   interrupted).
#' @export
practice_mode <- function(cfg = practice_config(), every = 5, play_after = 20,
                          step_seconds = 3, fail_pattern = "\\bFAIL\\b", ticks = Inf) {
  cfg$flex_url <- sprintf("http://%s:31950", simulator_host)
  sim <- flex_simulator(play_after, step_seconds, fail_pattern, simulator_state_file(cfg))
  bridge_run(cfg, every = every, simulator = sim, ticks = ticks)
}

#' Bridge settings for practice mode
#'
#' Like [bridge_config()], but the robot is the simulator, so no robot
#' address is needed. eLabFTW settings still come from `~/.Renviron`.
#' @param ... Passed to [bridge_config()].
#' @export
practice_config <- function(...) bridge_config(flex_host = simulator_host, ...)

simulator_state_file <- function(cfg) {
  sub("(\\.rds)?$", "_simulated_flex.rds", cfg$state_file)
}

sim_save <- function(sim) {
  if (is.null(sim$state_file)) return(invisible())
  saveRDS(list(runs = sim$runs, files = sim$files, protocols = sim$protocols, n = sim$n), sim$state_file)
}

sim_id <- function(sim, kind) {
  sim$n <- sim$n + 1L
  sprintf("sim-%s-%d", kind, sim$n)
}

sim_reply <- function(x, status = 200L) {
  httr2::response(
    status_code = status,
    headers = list(`Content-Type` = "application/json"),
    body = charToRaw(as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null")))
  )
}

sim_not_found <- function(what) {
  sim_reply(list(errors = list(list(id = "NotFound", detail = paste("Simulated Flex has no", what)))), 404L)
}

sim_time <- function(t) format(as.POSIXct(t, origin = "1970-01-01"), "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC")

sim_handle <- function(sim, req, now = sim$clock()) {
  u <- httr2::url_parse(req$url)
  if (!identical(u$hostname, simulator_host)) return(NULL)
  parts <- strsplit(sub("^/", "", u$path), "/")[[1]]
  n <- length(parts)
  verb <- req$method %||% if (is.null(req$body)) "GET" else "POST"
  body <- req$body$data

  if (identical(parts, "health")) {
    return(sim_reply(list(name = "Simulated Flex", robot_model = "OT-3 Standard",
                          robot_serial = "SIM-FLEX-0001", api_version = "8.0.0 (simulated)")))
  }
  if (identical(parts, "instruments")) {
    return(sim_reply(list(data = list(list(
      mount = "left", instrumentType = "pipette", instrumentModel = "p1000_single_v3.6",
      instrumentName = "p1000_single_flex", serialNumber = "SIM-P1KS-0001",
      data = list(calibratedOffset = list(last_modified = "2026-12-01T09:00:00Z"))
    )))))
  }
  if (identical(parts, "modules")) return(sim_reply(list(data = list())))
  if (identical(parts, "deck_configuration")) {
    return(sim_reply(list(data = list(cutoutFixtures = list(
      list(cutoutId = "cutoutA3", cutoutFixtureId = "trashBinAdapter")
    )))))
  }
  if (n == 2 && parts[1] == "logs") {
    txt <- paste(format(Sys.time(), "%Y-%m-%d %H:%M:%S,000"), "INFO simulated robot log")
    return(httr2::response(200L, headers = list(`Content-Type` = "text/plain"), body = charToRaw(txt)))
  }

  if (parts[1] == "dataFiles") {
    if (n == 1 && verb == "POST") {
      id <- sim_id(sim, "file")
      path <- body$file$path
      sim$files[[id]] <- list(name = basename(path), text = readLines(path, warn = FALSE))
      sim_save(sim)
      return(sim_reply(list(data = list(id = id, name = basename(path))), 201L))
    }
    f <- sim$files[[parts[2]]]
    if (is.null(f)) return(sim_not_found(paste("data file", parts[2])))
    if (n == 2) return(sim_reply(list(data = list(id = parts[2], name = f$name))))
    return(httr2::response(200L, body = charToRaw(paste(f$text, collapse = "\n"))))
  }

  if (parts[1] == "protocols") {
    if (n == 1 && verb == "POST") {
      id <- sim_id(sim, "protocol")
      files <- vapply(req$body$data[names(req$body$data) == "files"], function(f) f$path, "")
      path <- grep("\\.py$", files, value = TRUE)[1] %|NA|% files[1]
      defs <- lapply(setdiff(files, path), function(f) jsonlite::read_json(f, simplifyVector = FALSE))
      rtp <- body$runTimeParameterFiles
      csv_id <- if (!is.null(rtp)) unlist(jsonlite::fromJSON(rtp))[1] else NULL
      sim$protocols[[id]] <- list(id = id, files = lapply(c(path, setdiff(files, path)), function(f) {
                                    list(name = basename(f), role = if (identical(f, path)) "main" else "labware")
                                  }),
                                  source = readLines(path, warn = FALSE), labware_defs = defs, csv_id = csv_id)
      sim_save(sim)
      return(sim_reply(list(data = list(id = id)), 201L))
    }
    if (n == 1) {
      return(sim_reply(list(data = unname(lapply(sim$protocols, function(p) p[c("id", "files")])))))
    }
    if (n == 2 && !is.null(sim$protocols[[parts[2]]])) {
      p <- sim$protocols[[parts[2]]]
      src <- paste(p$source, collapse = "\n")
      m <- regmatches(src, regexec("[\"']protocolName[\"']\\s*:\\s*[\"']([^\"']*)[\"']", src))[[1]]
      return(sim_reply(list(data = list(id = p$id, files = p$files, protocolType = "python",
                                        metadata = list(protocolName = if (length(m)) m[2] else NULL)))))
    }
    # The simulator does not run Python: a protocol sent with a sample
    # sheet gets an analysis built from its load_labware calls and the
    # sheet, like the steps of a simulated run.
    if (n == 3 && parts[3] == "analyses") {
      proto <- sim$protocols[[parts[2]]]
      if (is.null(proto) || is.null(proto$csv_id)) return(sim_reply(list(data = list())))
      return(sim_reply(list(data = list(sim_analysis(sim, proto)))))
    }
    return(sim_not_found(paste(parts, collapse = "/")))
  }

  if (parts[1] == "runs") {
    if (n == 1 && verb == "POST") return(sim_create_run(sim, body$data, now))
    if (n == 1) {
      sim_touchscreen_pending(sim, now)
      return(sim_reply(list(data = unname(lapply(sim$runs, function(r) sim_run_record(sim, r, now))))))
    }
    run <- sim$runs[[parts[2]]]
    if (is.null(run)) return(sim_not_found(paste("run", parts[2])))
    if (n == 2) return(sim_reply(list(data = sim_run_record(sim, run, now))))
    if (parts[3] == "actions") {
      action <- body$data$actionType
      if (identical(action, "play") && is.na(run$play_at)) run$play_at <- now
      if (identical(action, "play") && !is.na(run$paused_at %||% NA)) {
        run$play_at <- run$play_at + (now - run$paused_at)
        run$paused_at <- NA
      }
      if (identical(action, "pause") && !is.na(run$play_at)) run$paused_at <- now
      if (identical(action, "stop")) run$stopped_at <- now
      sim$runs[[parts[2]]] <- run
      sim_save(sim)
      return(sim_reply(list(data = list(actionType = action)), 201L))
    }
    if (parts[3] == "commands") {
      all <- sim_progress(sim, run, now)$commands
      cursor <- as.integer(u$query$cursor %||% 0L)
      len <- as.integer(u$query$pageLength %||% 200L)
      page <- if (cursor < length(all)) all[(cursor + 1):min(length(all), cursor + len)] else list()
      return(sim_reply(list(data = page, meta = list(cursor = cursor, totalLength = length(all)))))
    }
    if (parts[3] == "commandErrors") {
      p <- sim_progress(sim, run, now)
      return(sim_reply(list(data = p$errors)))
    }
  }
  sim_not_found(paste(verb, u$path))
}

sim_create_run <- function(sim, data, now) {
  proto <- sim$protocols[[data$protocolId %||% ""]]
  if (is.null(proto)) return(sim_not_found(paste("protocol", data$protocolId)))
  file_id <- unlist(data$runTimeParameterFiles)[1]
  csv <- sim$files[[file_id %||% ""]]
  samples <- if (is.null(csv)) data.frame() else {
    utils::read.csv(text = paste(csv$text, collapse = "\n"), check.names = FALSE,
                    stringsAsFactors = FALSE, colClasses = "character")
  }
  id <- sim_id(sim, "run")
  deck <- sim_deck(proto$source, proto$labware_defs)
  sim$runs[[id]] <- list(
    id = id, created = now, protocolId = proto$id,
    play_at = if (is.na(sim$play_after)) NA_real_ else now + sim$play_after,
    paused_at = NA_real_, stopped_at = NA_real_,
    steps = sim_steps(samples, deck, sim$fail_pattern, if (isTRUE(sim$plate_reader)) sim_reader_file(sim, samples)),
    deck = deck,
    params = c(
      lapply(names(data$runTimeParameterFiles %||% list()), function(v) {
        list(variableName = v, displayName = v, type = "csv_file", value = NULL,
             file = list(id = file_id, name = csv$name %||% ""))
      }),
      lapply(names(data$runTimeParameterValues %||% list()), function(v) {
        val <- data$runTimeParameterValues[[v]]
        list(variableName = v, displayName = v, type = if (is.numeric(val)) "float" else "str", value = val)
      })
    )
  )
  sim_save(sim)
  sim_reply(list(data = list(id = id, status = "idle")), 201L)
}

# Labware and pipettes a protocol loads, read from its source with
# regular expressions (no Python needed). Falls back to a small default
# deck when nothing is found.
sim_deck <- function(source, defs = list()) {
  src <- paste(source, collapse = "\n")
  q <- "[\"']([^\"']+)[\"']"
  lw_re <- paste0("load_labware\\(\\s*", q, "\\s*,\\s*", q, "(?:\\s*,\\s*", q, ")?")
  m <- regmatches(src, gregexpr(lw_re, src, perl = TRUE))[[1]]
  labware <- lapply(seq_along(m), function(i) {
    g <- regmatches(m[i], regexec(lw_re, m[i], perl = TRUE))[[1]]
    list(id = sprintf("sim-labware-%d", i), loadName = g[2], location = list(slotName = g[3]),
         displayName = if (nzchar(g[4])) g[4] else g[2])
  })
  pip_re <- paste0("load_instrument\\(\\s*", q, "\\s*,\\s*", q)
  m <- regmatches(src, gregexpr(pip_re, src, perl = TRUE))[[1]]
  pipettes <- lapply(seq_along(m), function(i) {
    g <- regmatches(m[i], regexec(pip_re, m[i], perl = TRUE))[[1]]
    list(id = sprintf("sim-pipette-%d", i), pipetteName = g[2], mount = g[3])
  })
  if (!length(pipettes)) pipettes <- list(list(id = "sim-pipette-1", pipetteName = "flex_1channel_1000", mount = "left"))
  if (!length(labware)) {
    labware <- list(
      list(id = "sim-labware-1", loadName = "opentrons_flex_96_tiprack_200ul", location = list(slotName = "B2"),
           displayName = "opentrons_flex_96_tiprack_200ul"),
      list(id = "sim-labware-2", loadName = "nest_96_wellplate_200ul_flat", location = list(slotName = "C2"),
           displayName = "Samples"),
      list(id = "sim-labware-3", loadName = "nest_96_wellplate_200ul_flat", location = list(slotName = "D2"),
           displayName = "Destination")
    )
  }
  labware <- lapply(labware, function(l) {
    l$definition <- sim_definition(l$loadName, defs)
    l
  })
  list(labware = labware, pipettes = pipettes)
}

# A small labware definition: the custom one sent with the protocol when
# there is one, else wells and volumes read from the load name.
sim_definition <- function(load_name, defs = list()) {
  for (d in defs) if (identical(d$parameters$loadName, load_name)) return(d)
  n <- suppressWarnings(as.integer(sub("^.*?_(\\d+)_.*$", "\\1", load_name)))
  layout <- list(`96` = c(8, 12), `384` = c(16, 24), `48` = c(6, 8), `24` = c(4, 6), `12` = c(1, 12), `6` = c(2, 3), `1` = c(1, 1))
  rc <- layout[[as.character(n %|NA|% 96)]] %||% c(8, 12)
  wells <- paste0(rep(LETTERS[seq_len(rc[1])], rc[2]), rep(seq_len(rc[2]), each = rc[1]))
  vol <- volume_from_name(load_name)
  list(parameters = list(loadName = load_name, isTiprack = grepl("tiprack", load_name)),
       wells = stats::setNames(lapply(wells, function(w) list(totalLiquidVolume = if (is.na(vol)) NULL else vol)), wells))
}

sim_analysis <- function(sim, proto) {
  csv <- sim$files[[proto$csv_id]]
  samples <- if (is.null(csv)) data.frame() else {
    utils::read.csv(text = paste(csv$text, collapse = "\n"), check.names = FALSE, stringsAsFactors = FALSE, colClasses = "character")
  }
  deck <- sim_deck(proto$source, proto$labware_defs)
  steps <- sim_steps(samples, deck, NULL)
  cmds <- lapply(seq_along(steps), function(i) {
    s <- steps[[i]]
    c(list(id = sprintf("analysis-cmd-%d", i), commandType = s$commandType, params = s$params, status = "succeeded"),
      if (!is.null(s$result)) list(result = s$result))
  })
  list(id = paste0(proto$id, "-analysis"), status = "completed", result = "ok", errors = list(),
       robotType = "OT-3 Standard", pipettes = deck$pipettes,
       labware = lapply(deck$labware, function(l) l[c("id", "loadName", "location", "displayName")]),
       modules = list(), commands = cmds, runTimeParameters = list())
}

# The absorbance file a simulated plate reader writes at the end of a run.
sim_reader_file <- function(sim, samples) {
  if (!nrow(samples) || is.null(samples[["Well"]])) return(NULL)
  id <- sim_id(sim, "file")
  sim$files[[id]] <- list(name = "plate_reader_absorbance.csv",
                          text = plate_grid_csv(normalise_well(samples[["Well"]]), seed = sim$n,
                                                label = "Absorbance 450 nm"))
  id
}

# The run's steps, before timing is applied.
sim_steps <- function(samples, deck, fail_pattern, reader_file = NULL) {
  lw <- deck$labware
  is_tips <- vapply(lw, function(l) grepl("tiprack", l$loadName), logical(1))
  plates <- lw[!is_tips]
  tips <- if (any(is_tips)) lw[[which(is_tips)[1]]]$id else "sim-tips"
  src <- if (length(plates)) plates[[1]]$id else "sim-source"
  dst <- if (length(plates) > 1) plates[[2]]$id else src
  pip <- deck$pipettes[[1]]$id
  step <- function(type, params = list(), result = NULL, fail = NULL) {
    list(commandType = type, params = params, result = result, fail = fail)
  }
  tip_max <- if (any(is_tips)) volume_from_name(lw[[which(is_tips)[1]]]$loadName) else NA
  out <- c(
    lapply(lw, function(l) step("loadLabware", list(loadName = l$loadName, location = l$location,
                                                    displayName = l$displayName),
                                result = list(labwareId = l$id, definition = l$definition))),
    list(step("home"))
  )
  tip_wells <- plate_wells(96)
  for (i in seq_len(nrow(samples))) {
    r <- samples[i, ]
    well <- r[["Well"]] %||% tip_wells[i]
    vol <- suppressWarnings(as.numeric(r[["Volume (uL)"]] %||% NA))
    if (is.na(vol)) vol <- 50
    fails <- !is.null(fail_pattern) && grepl(fail_pattern, r[["name"]] %||% "", ignore.case = TRUE, perl = TRUE)
    # Like transfer(): volumes larger than a tip are moved in several trips.
    trips <- if (is.na(tip_max) || vol <= tip_max) vol else c(rep(tip_max, vol %/% tip_max), vol %% tip_max)
    trips <- trips[trips > 0]
    moves <- unlist(lapply(seq_along(trips), function(k) list(
      step("aspirate", list(pipetteId = pip, labwareId = src, wellName = well, volume = trips[k]),
           fail = if (fails && k == 1) sprintf("Simulated error: no liquid detected in well %s.", well)),
      step("dispense", list(pipetteId = pip, labwareId = dst, wellName = well, volume = trips[k]))
    )), recursive = FALSE)
    out <- c(out, list(
      step("comment", list(message = sprintf("eLabFTW %s: %s (%s uL, %s)", r[["elab_id"]] %||% "", r[["name"]] %||% "", vol, well))),
      step("pickUpTip", list(pipetteId = pip, labwareId = tips, wellName = tip_wells[i]))),
      moves,
      list(step("dropTipInPlace", list(pipetteId = pip)))
    )
    if (fails) break
  }
  if (!is.null(reader_file) && !any(vapply(out, function(s) !is.null(s$fail), logical(1)))) {
    out <- c(out, list(step("absorbanceReader/read", list(fileName = "plate_reader_absorbance"),
                            result = list(fileIds = list(reader_file)))))
  }
  out
}

# Where a run is at time `now`: its status, the commands the robot has
# reported so far and any errors.
sim_progress <- function(sim, run, now) {
  steps <- run$steps
  total <- length(steps)
  if (is.na(run$play_at) || now < run$play_at) {
    return(list(status = if (!is.na(run$stopped_at)) "stopped" else "idle", commands = list(),
                errors = list(), started = NA, ended = if (!is.na(run$stopped_at)) run$stopped_at else NA))
  }
  clock <- now
  if (!is.na(run$paused_at)) clock <- run$paused_at
  if (!is.na(run$stopped_at)) clock <- min(clock, run$stopped_at)
  per <- max(sim$step_seconds, 0.001)
  n_done <- min(total, floor((clock - run$play_at) / per))
  fail_at <- which(vapply(steps, function(s) !is.null(s$fail), logical(1)))[1]

  status <- "running"
  shown <- min(total, n_done + 1)
  if (!is.na(fail_at) && n_done >= fail_at) {
    status <- "failed"; shown <- fail_at
  } else if (n_done >= total) {
    status <- "succeeded"; shown <- total
  } else if (!is.na(run$stopped_at)) {
    status <- "stopped"; shown <- n_done
  } else if (!is.na(run$paused_at)) {
    status <- "paused"
  }
  errors <- list()
  commands <- lapply(seq_len(shown), function(i) {
    s <- steps[[i]]
    started <- run$play_at + (i - 1) * per
    finished <- i <= n_done
    cmd <- list(id = sprintf("%s-cmd-%d", run$id, i), key = sprintf("cmd-%d", i),
                commandType = s$commandType, params = s$params,
                status = if (!finished) "running" else if (!is.null(s$fail)) "failed" else "succeeded",
                createdAt = sim_time(started), startedAt = sim_time(started),
                completedAt = if (finished) sim_time(started + per))
    if (!is.null(s$result)) cmd$result <- s$result
    if (finished && !is.null(s$fail)) {
      cmd$error <- list(id = paste0(cmd$id, "-error"), errorType = "LiquidNotFoundError",
                        detail = s$fail, createdAt = sim_time(started + per))
      errors[[length(errors) + 1]] <<- cmd$error
    }
    cmd
  })
  ended <- if (status %in% flex_terminal_states) {
    if (status == "stopped") run$stopped_at else run$play_at + shown * per
  } else NA
  list(status = status, commands = commands, errors = errors, started = run$play_at, ended = ended)
}

sim_run_record <- function(sim, run, now) {
  p <- sim_progress(sim, run, now)
  list(
    id = run$id, status = p$status, protocolId = run$protocolId,
    createdAt = sim_time(run$created),
    startedAt = if (!is.na(p$started)) sim_time(p$started),
    completedAt = if (!is.na(p$ended)) sim_time(p$ended),
    errors = p$errors,
    pipettes = run$deck$pipettes,
    labware = run$deck$labware,
    modules = list(),
    labwareOffsets = list(),
    runTimeParameters = run$params
  )
}

# ---- runs started on the (simulated) touchscreen ---------------------------

touchscreen_request_file <- function(sim_state_file) {
  if (is.null(sim_state_file)) return(NULL)
  sub("(_simulated_flex)?\\.rds$", "_touchscreen_request.rds", sim_state_file)
}

# Start a run as if someone chose the example protocol on the touchscreen
# and pressed Play, with the given sample sheet.
sim_touchscreen_run <- function(sim, samples, now = sim$clock()) {
  src <- readLines(system.file("protocols", "sample_transfer.py", package = "elmflex"), warn = FALSE)
  fid <- sim_id(sim, "file")
  tmp <- tempfile(fileext = ".csv")
  utils::write.csv(samples, tmp, row.names = FALSE, na = "")
  sim$files[[fid]] <- list(name = "samples_from_touchscreen.csv", text = readLines(tmp, warn = FALSE))
  unlink(tmp)
  pid <- sim_id(sim, "protocol")
  sim$protocols[[pid]] <- list(id = pid, files = list(list(name = "sample_transfer.py", role = "main")),
                               source = src, labware_defs = list(), csv_id = fid)
  resp <- sim_create_run(sim, list(protocolId = pid, runTimeParameterFiles = list(samples = fid)), now)
  rid <- httr2::resp_body_json(resp)$data$id
  sim$runs[[rid]]$play_at <- now
  sim_save(sim)
  rid
}

sim_touchscreen_pending <- function(sim, now) {
  f <- touchscreen_request_file(sim$state_file)
  if (is.null(f) || !file.exists(f)) return(invisible())
  samples <- tryCatch(readRDS(f), error = function(e) NULL)
  unlink(f)
  if (is.data.frame(samples)) sim_touchscreen_run(sim, samples, now)
  invisible()
}

#' Practice a run started on the robot
#'
#' In practice mode, pretends that someone started the example protocol on
#' the robot's touchscreen (not from eLabFTW), with the first practice
#' samples. Within a few bridge passes the bridge notices the run, makes an
#' eLabFTW experiment for it ("Robot run: ..."), and follows it like any
#' other run (see [bridge_capture()]). Call it from any R session on the
#' computer where the practice bridge runs.
#' @param cfg The practice bridge's settings ([practice_config()]).
#' @param n How many practice samples (by barcode PRACTICE-001, ...).
#' @return The sample sheet used, invisibly.
#' @export
practice_robot_run <- function(cfg = practice_config(), n = 3) {
  codes <- sprintf("PRACTICE-%03d", seq_len(n))
  ids <- elab_find_by_barcode(cfg, codes)
  if (anyNA(ids)) stop("Practice samples missing (", paste(names(ids)[is.na(ids)], collapse = ", "),
                       "); run elab_setup() first.", call. = FALSE)
  samples <- data.frame(elab_id = unname(ids), name = sprintf("Practice sample %d", seq_len(n)),
                        Well = plate_wells(n), "Volume (uL)" = "20", check.names = FALSE, stringsAsFactors = FALSE)
  f <- touchscreen_request_file(simulator_state_file(cfg))
  saveRDS(samples, f)
  message("Practice run requested on the simulated touchscreen; the practice bridge picks it up on its next passes.")
  invisible(samples)
}
