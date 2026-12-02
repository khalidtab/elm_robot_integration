# Protocol import: every protocol imported into the Opentrons App (or saved
# in a folder) becomes a versioned eLabFTW Resource, with its runtime
# parameters as extra fields and a matching experiment template.

#' Where the Opentrons App keeps imported protocols
#'
#' The App stores each imported protocol in its own folder with the source
#' under `src/` and the App's analyses under `analysis/`. The paths here are
#' the App's data folders on each system; they have not been checked on
#' every App version, so set `OPENTRONS_PROTOCOLS_DIR` if yours differs.
#' @export
default_protocols_dir <- function() {
  env <- Sys.getenv("OPENTRONS_PROTOCOLS_DIR")
  if (nzchar(env)) return(env)
  switch(Sys.info()[["sysname"]],
    Darwin = "~/Library/Application Support/Opentrons/protocols",
    Windows = file.path(Sys.getenv("APPDATA"), "Opentrons", "protocols"),
    "~/.config/Opentrons/protocols"
  )
}

#' Find protocol files on this computer
#'
#' Looks for Opentrons App protocol folders (`<key>/src/*.py|json`) and for
#' `.py`/`.json` protocols saved straight into `dir`.
#'
#' @param dir Folder to scan, see [default_protocols_dir()].
#' @return Data frame with `file` (path), `name` (file name), `md5` and
#'   `analysis` (path of the App's latest analysis, or `NA`).
#' @export
local_protocols <- function(dir = default_protocols_dir()) {
  dir <- path.expand(dir)
  empty <- data.frame(file = character(), name = character(), md5 = character(),
                      analysis = character(), stringsAsFactors = FALSE)
  if (!dir.exists(dir)) return(empty)

  pick_main <- function(files) {
    py <- grep("\\.py$", files, value = TRUE)
    if (length(py)) py[1] else grep("\\.json$", files, value = TRUE)[1]
  }
  rows <- list()
  for (d in list.dirs(dir, recursive = FALSE)) {
    src <- list.files(file.path(d, "src"), pattern = "\\.(py|json)$", full.names = TRUE)
    if (!length(src)) next
    an <- list.files(file.path(d, "analysis"), pattern = "\\.json$", full.names = TRUE)
    an <- if (length(an)) an[which.max(file.mtime(an))] else NA_character_
    rows[[length(rows) + 1]] <- list(file = pick_main(src), analysis = an)
  }
  for (f in list.files(dir, pattern = "\\.(py|json)$", full.names = TRUE)) {
    rows[[length(rows) + 1]] <- list(file = f, analysis = NA_character_)
  }
  if (!length(rows)) return(empty)
  files <- vapply(rows, `[[`, "", "file")
  out <- data.frame(
    file = files, name = basename(files), md5 = unname(tools::md5sum(files)),
    analysis = vapply(rows, `[[`, "", "analysis"), stringsAsFactors = FALSE
  )
  # The same file imported twice: keep the newest copy.
  out <- out[order(file.mtime(out$file), decreasing = TRUE), ]
  out[!duplicated(out$name), , drop = FALSE]
}

#' Describe a protocol from its source and analysis
#'
#' @param file Protocol file.
#' @param analysis An analysis record (list), e.g. from the App's analysis
#'   folder or [flex_protocol_analysis()]; may be `NULL`.
#' @return A list: `name`, `file`, `md5`, `robot_type`, `api_level`,
#'   `author`, `description`, `pipettes`, `labware`, `modules` (data frames)
#'   and `params` (list of runtime parameter definitions).
#' @export
protocol_info <- function(file, analysis = NULL) {
  src <- paste(readLines(file, warn = FALSE), collapse = "\n")
  grab <- function(key) {
    m <- regmatches(src, regexec(sprintf("[\"']%s[\"']\\s*:\\s*[\"']([^\"']*)[\"']", key), src))[[1]]
    if (length(m) == 2) m[2] else NA_character_
  }
  md <- analysis$metadata %||% list()
  df <- function(x, cols) {
    if (!length(x)) return(as.data.frame(stats::setNames(replicate(length(cols), character(), FALSE), cols)))
    as.data.frame(lapply(stats::setNames(cols, cols), function(cl) {
      vapply(x, function(r) as.character(pluck_path(r, cl) %||% NA), character(1))
    }), stringsAsFactors = FALSE, check.names = FALSE)
  }
  labware <- Filter(function(l) !grepl("^opentrons/opentrons_flex_.*trash|fixed_trash", l$definitionUri %||% ""),
                    analysis[["labware"]] %||% list())
  list(
    name = md$protocolName %||% grab("protocolName") %|NA|% tools::file_path_sans_ext(basename(file)),
    file = basename(file),
    md5 = unname(tools::md5sum(file)),
    robot_type = analysis$robotType %||% grab("robotType"),
    api_level = md$apiLevel %||% grab("apiLevel"),
    author = md$author %||% grab("author"),
    description = md$description %||% grab("description"),
    pipettes = df(analysis$pipettes, c("mount", "pipetteName")),
    labware = df(labware, c("location.slotName", "loadName", "displayName")),
    modules = df(analysis$modules, c("location.slotName", "model")),
    params = analysis$runTimeParameters %||% list()
  )
}

`%|NA|%` <- function(x, y) if (is.null(x) || is.na(x) || !nzchar(x)) y else x

pluck_path <- function(x, path) {
  for (p in strsplit(path, ".", fixed = TRUE)[[1]]) {
    if (!is.list(x)) return(NULL)
    x <- x[[p]]
  }
  x
}

# ---- parameters as extra fields --------------------------------------------

param_tag <- "Flex runtime parameter"

#' Turn Flex runtime parameter definitions into eLabFTW extra fields
#'
#' Numbers become number fields, booleans checkboxes, choices select lists,
#' and strings text fields. CSV file parameters are left out because the
#' bridge fills them with the sample sheet. Each field's description starts
#' with "Flex runtime parameter `name` (type ...)" so the bridge can read the
#' value back when it starts the run.
#'
#' @param params `runTimeParameters` from a protocol analysis.
#' @return Named list of extra field definitions.
#' @export
params_to_fields <- function(params) {
  params <- Filter(function(p) !identical(p$type, "csv_file"), params)
  out <- list()
  for (p in params) {
    range <- if (!is.null(p$min)) sprintf(", %s to %s", p$min, p$max) else ""
    desc <- sprintf("%s `%s` (%s%s, default %s). %s", param_tag, p$variableName, p$type, range,
                    format_param(p$default), p$description %||% "")
    f <- if (length(p$choices)) {
      vals <- vapply(p$choices, function(ch) format_param(ch$value), "")
      list(type = "select", options = as.list(vals), value = format_param(p$default))
    } else if (identical(p$type, "bool")) {
      list(type = "checkbox", value = if (isTRUE(p$default)) "on" else "")
    } else if (p$type %in% c("int", "float")) {
      list(type = "number", value = format_param(p$default))
    } else {
      list(type = "text", value = format_param(p$default))
    }
    f$description <- trimws(desc)
    out[[p$displayName %||% p$variableName]] <- f
  }
  out
}

format_param <- function(x) if (is.null(x)) "" else if (is.logical(x)) tolower(as.character(x)) else as.character(x)

is_param_field <- function(name, field) startsWith(field$description %||% "", param_tag)

#' Read runtime parameter values from an experiment's extra fields
#'
#' @param metadata Experiment `metadata`.
#' @return Named list `variableName = value`, typed for the robot.
#' @export
fields_to_params <- function(metadata) {
  ef <- parse_metadata(metadata)$extra_fields %||% list()
  out <- list()
  for (f in Filter(function(f) is_param_field(NULL, f), ef)) {
    m <- regmatches(f$description, regexec("`([^`]+)` \\((\\w+)", f$description))[[1]]
    if (length(m) != 3) next
    v <- f$value %||% ""
    out[[m[2]]] <- switch(m[3],
      int = as.integer(v),
      float = as.numeric(v),
      bool = identical(v, "on") || identical(tolower(v), "true"),
      as.character(v)
    )
  }
  out
}

# ---- syncing into eLabFTW --------------------------------------------------

protocol_body <- function(info, history = character()) {
  tbl <- function(df, names) {
    if (!nrow(df)) return("<p><em>None found in the analysis.</em></p>")
    names(df) <- names
    html_table(df)
  }
  params <- Filter(function(p) !identical(p$type, "csv_file"), info$params)
  ptab <- data.frame(
    Parameter = vapply(params, function(p) p$displayName %||% "", ""),
    Variable = vapply(params, function(p) p$variableName %||% "", ""),
    Type = vapply(params, function(p) p$type %||% "", ""),
    Default = vapply(params, function(p) format_param(p$default), ""),
    stringsAsFactors = FALSE
  )
  paste0(
    "<h2>", html_escape(info$name), "</h2>",
    if (!is.na(info$description %||% NA)) paste0("<p>", html_escape(info$description), "</p>"),
    "<p>File <code>", html_escape(info$file), "</code>",
    if (!is.na(info$author %||% NA)) paste0(", by ", html_escape(info$author)),
    if (!is.na(info$api_level %||% NA)) paste0(", API level ", html_escape(info$api_level)), ".</p>",
    "<h3>Pipettes</h3>", tbl(info$pipettes, c("Mount", "Pipette")),
    "<h3>Labware</h3>", tbl(info$labware, c("Slot", "Labware", "Label")),
    "<h3>Modules</h3>", tbl(info$modules, c("Slot", "Module")),
    "<h3>Runtime parameters</h3>", tbl(ptab, names(ptab)),
    versions_heading, paste(history, collapse = "")
  )
}

# eLabFTW strips HTML comments and attributes from bodies, so sections are
# found by their visible headings.
versions_heading <- "<h3>Versions</h3>"

# Paragraphs after a heading, up to the next heading.
section_paragraphs <- function(body, heading) {
  body <- body %||% ""
  at <- regexpr(heading, body, fixed = TRUE)
  if (at < 0) return(character())
  rest <- substring(body, at + nchar(heading))
  rest <- sub("<h[1-6][ >].*$", "", rest)
  regmatches(rest, gregexpr("<p>.*?</p>", rest, perl = TRUE))[[1]]
}

body_history <- function(body) section_paragraphs(body, versions_heading)

protocol_fields <- function(info, version) {
  list(
    "Protocol file" = list(type = "text", value = info$file, readonly = TRUE),
    "MD5" = list(type = "text", value = info$md5, readonly = TRUE),
    "Version" = list(type = "number", value = as.character(version), readonly = TRUE),
    "Robot type" = list(type = "text", value = info$robot_type %|NA|% "", readonly = TRUE)
  )
}

#' Import new and changed protocols into eLabFTW
#'
#' For each protocol file found by [local_protocols()]:
#'
#' * new file: creates a Resource in `cfg$protocol_category` with the file
#'   attached, a summary of pipettes, labware, modules and runtime
#'   parameters, and each parameter as an extra field (default value);
#' * changed file (different MD5): replaces the attachment (eLabFTW keeps the
#'   old one as an earlier version), bumps the `Version` field and adds a
#'   line to the version list;
#' * unchanged: nothing.
#'
#' The analysis comes from the Opentrons App's analysis folder, or else from
#' the robot when the same file name has been sent to it.
#'
#' @param cfg A [bridge_config()].
#' @param dir Folder to scan.
#' @param equipment_id Flex equipment item to link new templates to.
#' @return Data frame of what was done (`file`, `item`, `action`, `version`).
#' @export
protocol_sync <- function(cfg, dir = cfg$protocols_dir, equipment_id = NULL) {
  local <- local_protocols(dir)
  done <- data.frame(file = character(), item = integer(), action = character(),
                     version = integer(), stringsAsFactors = FALSE)
  if (!nrow(local)) return(done)

  existing <- elab_items_in_category(cfg, cfg$protocol_category)
  by_file <- list()
  for (it in existing) {
    f <- extra_fields(it$metadata)[["Protocol file"]]
    if (!is.null(f) && !is.na(f)) by_file[[f]] <- it
  }
  robot <- NULL

  for (i in seq_len(nrow(local))) {
    row <- local[i, ]
    it <- by_file[[row$name]]
    old <- if (is.null(it)) NULL else extra_fields(it$metadata)
    if (!is.null(old) && identical(old[["MD5"]], row$md5)) next

    analysis <- if (!is.na(row$analysis)) {
      tryCatch(jsonlite::read_json(row$analysis, simplifyVector = FALSE), error = function(e) NULL)
    }
    if (is.null(analysis)) {
      if (is.null(robot)) robot <- tryCatch(flex_protocols(cfg), error = function(e) list())
      hit <- Filter(function(p) row$name %in% vapply(p$files %||% list(), `[[`, "", "name"), robot)
      if (length(hit)) {
        analysis <- tryCatch(flex_protocol_analysis(cfg, hit[[length(hit)]]$id), error = function(e) NULL)
      }
    }
    info <- protocol_info(row$file, analysis)
    version <- if (is.null(old)) 1L else as.integer(old[["Version"]] %||% 0L) + 1L
    line <- log_line(sprintf("Version %d imported from %s (MD5 %s).", version, row$name, substr(row$md5, 1, 8)))

    if (is.null(it)) {
      md <- set_extra_fields(NULL, protocol_fields(info, version))
      md <- set_extra_fields(md, params_to_fields(info$params), group = "Flex parameters")
      id <- elab_create_item(cfg, cfg$protocol_category, info$name,
                             list(body = protocol_body(info, line), metadata = md))
      elab_upload_to(cfg, "items", id, row$file, sprintf("Flex protocol, version %d", version))
      action <- "created"
    } else {
      id <- as.integer(it$id)
      md <- set_extra_fields(it$metadata, protocol_fields(info, version))
      md <- set_extra_fields(md, params_to_fields(info$params), group = "Flex parameters",
                             drop = is_param_field)
      elab_patch_item(cfg, id, list(title = info$name, metadata = md,
                                    body = protocol_body(info, c(body_history(it$body), line))))
      ups <- Filter(function(u) identical(u$real_name, row$name), elab_uploads(cfg, "items", id, current = TRUE))
      if (length(ups)) {
        elab_replace_upload(cfg, "items", id, ups[[1]]$id, row$file, sprintf("Flex protocol, version %d", version))
      } else {
        elab_upload_to(cfg, "items", id, row$file, sprintf("Flex protocol, version %d", version))
      }
      action <- "updated"
    }
    if (isTRUE(cfg$make_templates)) {
      tryCatch(protocol_template_sync(cfg, id, info, equipment_id),
               error = function(e) message("Template for ", row$name, " not updated: ", conditionMessage(e)))
    }
    message(sprintf("[%s] protocol %s %s as item %d (version %d)", format(Sys.time()), row$name, action, id, version))
    done[nrow(done) + 1, ] <- list(row$name, id, action, version)
  }
  done
}

#' Keep an experiment template in step with a protocol Resource
#'
#' The template is called "Flex: <protocol name>", is linked to the protocol
#' (and to the Flex equipment item when known), and carries the protocol's
#' runtime parameters as extra fields, so a new experiment made from it only
#' needs its samples linked and its status set to Ready for Flex.
#'
#' @param cfg A [bridge_config()].
#' @param item_id Protocol item id.
#' @param info From [protocol_info()].
#' @param equipment_id Optional Flex equipment item id to link.
#' @return The template id.
#' @export
protocol_template_sync <- function(cfg, item_id, info, equipment_id = NULL) {
  title <- paste0("Flex: ", info$name)
  link_field <- "Flex protocol item"
  tid <- protocol_template_id(cfg, item_id)
  mine <- if (is.na(tid)) list() else list(elab_template(cfg, tid))
  body <- paste0(
    "<h2>", html_escape(info$name), " on the Opentrons Flex</h2>",
    "<ol><li>Link the sample Resources (they go into the sample sheet; a <code>Well</code> field places them).</li>",
    "<li>Check the parameters below.</li>",
    "<li>Set the status to <strong>", html_escape(cfg$status_ready), "</strong>. ",
    "The bridge sends the run; press Play on the robot.</li></ol>"
  )
  fields <- list()
  fields[[link_field]] <- list(type = "number", value = as.character(item_id), readonly = TRUE)
  fields[[cfg$plate_barcode_field]] <- list(type = "text", value = "",
                                            description = "Scan the destination plate barcode (optional)")
  if (length(mine)) {
    tid <- as.integer(mine[[1]]$id)
    md <- set_extra_fields(mine[[1]]$metadata, fields[link_field])
    md <- set_extra_fields(md, params_to_fields(info$params), group = "Flex parameters", drop = is_param_field)
    elab_patch(cfg, "experiments_templates", tid, fields = list(title = title, metadata = md))
  } else {
    md <- set_extra_fields(NULL, fields)
    md <- set_extra_fields(md, params_to_fields(info$params), group = "Flex parameters")
    tid <- elab_create_template(cfg, title, list(body = body, metadata = md))
    elab_link_item(cfg, "experiments_templates", tid, item_id)
    if (!is.null(equipment_id)) elab_link_item(cfg, "experiments_templates", tid, equipment_id)
  }
  tid
}
