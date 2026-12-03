# Protocol import: every protocol imported into the Opentrons App (or saved
# in a folder) becomes a versioned eLabFTW Resource, with its runtime
# parameters as extra fields and a matching experiment template.

#' Where the Opentrons App keeps imported protocols
#'
#' The App stores each imported protocol in its own folder, `<id>/src/`
#' for the files and `<id>/analysis/<time>.json` for its analyses. App 9.1
#' and later use the folder `protocols-9.1-plus` (checked with App 10.1 on
#' macOS); older Apps used `protocols`, which newer Apps leave behind empty.
#' The newer folder is used when it exists. Windows and Linux locations
#' follow the same pattern but have not been checked. Set
#' `OPENTRONS_PROTOCOLS_DIR` to override.
#' @export
default_protocols_dir <- function() {
  env <- Sys.getenv("OPENTRONS_PROTOCOLS_DIR")
  if (nzchar(env)) return(env)
  base <- switch(Sys.info()[["sysname"]],
    Darwin = "~/Library/Application Support/Opentrons",
    Windows = file.path(Sys.getenv("APPDATA"), "Opentrons"),
    "~/.config/Opentrons"
  )
  pick_protocols_dir(base)
}

pick_protocols_dir <- function(base) {
  new <- file.path(base, "protocols-9.1-plus")
  if (dir.exists(path.expand(new))) new else file.path(base, "protocols")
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

  pick_main <- function(files, analysis) {
    if (length(files) > 1 && !is.na(analysis)) {
      # The App's analysis names the main file of a multi-file protocol.
      an <- tryCatch(jsonlite::read_json(analysis, simplifyVector = FALSE), error = function(e) NULL)
      main <- Filter(function(f) identical(f$role, "main"), an$files %||% list())
      if (length(main)) {
        hit <- files[basename(files) == main[[1]]$name]
        if (length(hit)) return(hit[1])
      }
    }
    py <- grep("\\.py$", files, value = TRUE)
    if (length(py)) py[1] else grep("\\.json$", files, value = TRUE)[1]
  }
  rows <- list()
  for (d in list.dirs(dir, recursive = FALSE)) {
    src <- list.files(file.path(d, "src"), pattern = "\\.(py|json)$", full.names = TRUE)
    if (!length(src)) next
    an <- list.files(file.path(d, "analysis"), pattern = "\\.json$", full.names = TRUE)
    an <- if (length(an)) an[which.max(file.mtime(an))] else NA_character_
    rows[[length(rows) + 1]] <- list(file = pick_main(src, an), analysis = an)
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
  out$protocol_name <- vapply(out$file, source_protocol_name, "", USE.NAMES = FALSE)
  # Re-importing a file into the App makes a new folder and leaves the old
  # one, so the same file name appears more than once: keep the newest.
  out <- out[order(file.mtime(out$file), decreasing = TRUE), ]
  dup <- duplicated(out$name)
  for (n in unique(out$name[dup])) {
    names_seen <- unique(stats::na.omit(out$protocol_name[out$name == n]))
    if (length(names_seen) > 1) {
      message(sprintf("Different protocols share the file name %s (%s). Only the newest, '%s', is imported; rename the other file.",
                      n, paste(names_seen, collapse = ", "), names_seen[1]))
    }
  }
  rownames(out) <- NULL
  out[!dup, , drop = FALSE]
}

source_protocol_name <- function(file) {
  src <- paste(readLines(file, warn = FALSE, n = 200), collapse = "\n")
  m <- regmatches(src, regexec("[\"']protocolName[\"']\\s*:\\s*[\"']([^\"']*)[\"']", src))[[1]]
  if (length(m) == 2) m[2] else NA_character_
}

#' Read the newest usable App analysis
#'
#' Starts from `path` and walks back through older analyses in the same
#' folder, skipping ones that failed. An analysis that only stopped because
#' a runtime parameter has no value (every protocol with a CSV parameter,
#' result `"parameter-value-required"`) is used: it lists the parameters,
#' though not the deck.
#' @param path Newest analysis file, from [local_protocols()].
#' @return The analysis (list) or `NULL`.
#' @export
read_app_analysis <- function(path) {
  if (is.na(path) || !file.exists(path)) return(NULL)
  files <- list.files(dirname(path), pattern = "\\.json$", full.names = TRUE)
  for (f in files[order(file.mtime(files), files, decreasing = TRUE)]) {
    an <- tryCatch(jsonlite::read_json(f, simplifyVector = FALSE), error = function(e) NULL)
    if (!identical(analysis_state(an), "failed")) return(an)
  }
  NULL
}

# "ok", "needs-params" (stopped for want of a parameter value, typically
# the CSV sample sheet: parameters listed, deck empty) or "failed".
analysis_state <- function(an) {
  if (is.null(an)) return("failed")
  codes <- vapply(an$errors %||% list(), function(e) as.character(e$errorCode %||% e$errorType %||% ""), "")
  param_only <- length(codes) && all(codes %in% c("4010", "RuntimeParameterRequired"))
  result <- an$result %||% "ok"
  if (identical(result, "parameter-value-required") || (identical(result, "not-ok") && param_only)) return("needs-params")
  if (identical(result, "ok") && !length(codes)) return("ok")
  if (param_only) return("needs-params")
  "failed"
}

# Deck slot of a labware or module location. A location can be a slot, a
# module (use the module's slot), another labware (an adapter or stack: use
# its slot), or a named place such as "offDeck" or "wasteChuteLocation".
location_slot <- function(loc, labware = list(), modules = list(), depth = 0) {
  if (is.null(loc)) return("")
  if (is.character(loc)) return(loc)
  if (!is.null(loc$slotName)) return(loc$slotName)
  if (!is.null(loc$addressableAreaName)) return(loc$addressableAreaName)
  if (depth > 5) return("")
  if (!is.null(loc$moduleId)) {
    m <- Filter(function(x) identical(x$id, loc$moduleId), modules)
    return(if (length(m)) location_slot(m[[1]]$location, labware, modules, depth + 1) else "")
  }
  if (!is.null(loc$labwareId)) {
    l <- Filter(function(x) identical(x$id, loc$labwareId), labware)
    return(if (length(l)) location_slot(l[[1]]$location, labware, modules, depth + 1) else "")
  }
  ""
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
  state <- analysis_state(analysis)
  if (identical(state, "failed")) analysis <- NULL
  md <- analysis$metadata %||% list()
  df <- function(x, cols) {
    if (!length(x)) return(as.data.frame(stats::setNames(replicate(length(cols), character(), FALSE), cols)))
    as.data.frame(lapply(stats::setNames(cols, cols), function(cl) {
      vapply(x, function(r) as.character(pluck_path(r, cl) %||% NA), character(1))
    }), stringsAsFactors = FALSE, check.names = FALSE)
  }
  all_lw <- analysis[["labware"]] %||% list()
  all_lw <- all_lw[!duplicated(vapply(all_lw, function(l) l$id %||% "", ""))]
  mods <- analysis$modules %||% list()
  with_slot <- function(x) lapply(x, function(r) { r$slot <- location_slot(r$location, all_lw, mods); r })
  labware <- with_slot(Filter(function(l) !grepl("^opentrons/opentrons_flex_.*trash|fixed_trash", l$definitionUri %||% ""), all_lw))
  api <- analysis$config$apiVersion
  api <- if (length(api)) paste(unlist(api), collapse = ".") else NULL
  list(
    name = md$protocolName %||% grab("protocolName") %|NA|% tools::file_path_sans_ext(basename(file)),
    file = basename(file),
    md5 = unname(tools::md5sum(file)),
    robot_type = analysis$robotType %||% grab("robotType"),
    api_level = md$apiLevel %||% api %||% grab("apiLevel"),
    author = md$author %||% grab("author"),
    description = md$description %||% grab("description"),
    pipettes = df(analysis$pipettes, c("mount", "pipetteName")),
    labware = df(labware, c("slot", "loadName", "displayName")),
    modules = df(with_slot(mods), c("slot", "model")),
    params = analysis$runTimeParameters %||% list(),
    reagents = tryCatch(read_reagents(file), error = function(e) NULL),
    # Deck not known yet: the App can't analyse without a sample sheet.
    deck_pending = !identical(state, "ok")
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

deck_pending_note <- "Deck details will be filled in after the first run"

protocol_deck_html <- function(info, source = NULL) {
  tbl <- function(df, names) {
    if (!nrow(df)) return("<p><em>None.</em></p>")
    names(df) <- names
    html_table(df)
  }
  if (isTRUE(info$deck_pending)) {
    return(paste0("<h3>Pipettes</h3><p><em>", deck_pending_note,
                  ". The Opentrons App can't analyse this protocol without a sample sheet,",
                  " so the bridge copies the deck from the robot when the protocol first runs.</em></p>"))
  }
  paste0(
    "<h3>Pipettes</h3>", if (!is.null(source)) paste0("<p><em>", html_escape(source), "</em></p>"),
    tbl(info$pipettes, c("Mount", "Pipette")),
    "<h3>Labware</h3>", tbl(info$labware, c("Slot", "Labware", "Label")),
    "<h3>Modules</h3>", tbl(info$modules, c("Slot", "Module"))
  )
}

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
    protocol_deck_html(info),
    "<h3>Runtime parameters</h3>", tbl(ptab, names(ptab)),
    if (NROW(info$reagents)) paste0("<h3>Reagents</h3><p>Volumes per sample and per run; each experiment gets a ",
                                    "reagent prep sheet with the totals.</p>",
                                    tbl(info$reagents, c("Reagent", "Per sample", "Per run", "Part of"))),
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
    if (!is.null(old) && grepl(paste0("MD5 ", substr(row$md5, 1, 8)), it$body %||% "", fixed = TRUE)) {
      # An earlier version: the newest copy was removed from the App, so an
      # older one is showing again. Don't re-import it as a new version.
      message(sprintf("Protocol %s on this computer matches an earlier version in eLabFTW; not re-imported.", row$name))
      next
    }

    analysis <- read_app_analysis(row$analysis)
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

# The first step of templates made before elmflex 0.5.0; such templates
# get the how-to below in place of their old list.
old_samples_step <- "<ol><li>Link the sample Resources (they go into the sample sheet; a <code>Well</code> field places them).</li>"
howto_heading <- "How to run this on the Flex"

# Short how-to steps every Flex template opens with.
template_howto_html <- function(cfg) {
  b <- function(x) paste0("<strong>", html_escape(x), "</strong>")
  picker <- if (nzchar(cfg$picker_url %||% "")) {
    sprintf(paste0("; pick them in the <a href=\"%s\" target=\"_blank\">sample picker</a> ",
                   "(%s, on the robot computer)"), html_escape(cfg$picker_url), html_escape(cfg$picker_url))
  } else ""
  paste0(
    "<h3>", howto_heading, "</h3><ol>",
    "<li>Add your samples, whichever way is easiest: attach a plate layout spreadsheet (CSV or Excel with columns ",
    "<code>Sample</code>, <code>Well</code>, <code>Volume (uL)</code>; samples that don't exist yet are created) ",
    "or paste that table into this page; scan their barcodes into the ", b(cfg$barcodes_field), " field", picker,
    "; or link the sample Resources (a <code>Well</code> field places them).</li>",
    "<li>Check the parameters below.</li>",
    "<li>Save, then leave edit mode (switch to view mode). The bridge cannot write to an experiment that is open for editing.</li>",
    "<li>Set the status to ", b(cfg$status_ready), ".</li>",
    "<li>Reload the page after a few seconds. The bridge checks your samples first: if something is wrong the status becomes ",
    b(cfg$status_fix), " and the reason is at the bottom of the page. Otherwise a deck setup sheet is attached: load the deck ",
    "exactly as it shows.</li>",
    "<li>Press Play on the robot.</li>",
    "<li>Reload to follow the run: steps are ticked off as it goes, and you get a comment when the robot needs you or is done. ",
    "To pause, resume or stop, set the status to ", b(cfg$status_pause), ", ", b(cfg$status_resume), " or ", b(cfg$status_stop),
    ".</li></ol>"
  )
}

# Bring a template made by an older elmflex up to date: the "Sample
# barcodes" field and the how-to steps (which carry the picker link).
template_upgrade <- function(cfg, tpl) {
  if (is.null(extra_fields(tpl$metadata)[[cfg$barcodes_field]])) {
    tpl$metadata <- set_extra_fields(tpl$metadata, stats::setNames(list(barcodes_field_def()), cfg$barcodes_field))
  }
  body <- tpl$body %||% ""
  if (!grepl(howto_heading, body, fixed = TRUE)) {
    howto <- template_howto_html(cfg)
    start <- regexpr(old_samples_step, body, fixed = TRUE)
    if (start > 0) {
      end <- regexpr("</ol>", substring(body, start), fixed = TRUE)
      stop_at <- if (end > 0) start + end + nchar("</ol>") - 1L else start + nchar(old_samples_step) - 1L
      body <- paste0(substr(body, 1, start - 1), howto, substring(body, stop_at + 1))
    } else {
      h2 <- regexpr("</h2>", body, fixed = TRUE)
      body <- if (h2 > 0) paste0(substr(body, 1, h2 + 4), howto, substring(body, h2 + 5)) else paste0(howto, body)
    }
  } else if (nzchar(cfg$picker_url %||% "") && !grepl(cfg$picker_url, body, fixed = TRUE)) {
    body <- paste0(body, "<p>Sample picker: ", html_escape(cfg$picker_url), "</p>")
  }
  tpl$body <- body
  tpl
}

#' Bring existing Flex templates up to date
#'
#' For templates made by an older elmflex: adds the `cfg$barcodes_field`
#' field and the how-to steps (with the sample picker link).
#' [elab_setup()] calls this.
#' @param cfg A [bridge_config()].
#' @return Ids of the templates changed, invisibly.
#' @export
templates_upgrade <- function(cfg) {
  tpl <- tryCatch(elab_templates(cfg), error = function(e) list())
  changed <- integer()
  for (t in Filter(function(t) startsWith(t$title %||% "", "Flex: "), tpl)) {
    full <- elab_template(cfg, t$id)
    new <- template_upgrade(cfg, full)
    patch <- list()
    if (!identical(new$metadata, full$metadata)) patch$metadata <- new$metadata
    if (!identical(new$body, full$body)) patch$body <- new$body
    if (length(patch)) {
      elab_patch(cfg, "experiments_templates", t$id, fields = patch)
      changed <- c(changed, as.integer(t$id))
    }
  }
  invisible(changed)
}

barcodes_field_def <- function() {
  list(type = "text", value = "",
       description = "Scan or paste sample barcodes, separated by commas or spaces; the bridge links those samples")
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
    template_howto_html(cfg)
  )
  fields <- list()
  fields[[link_field]] <- list(type = "number", value = as.character(item_id), readonly = TRUE)
  fields[[cfg$plate_barcode_field]] <- list(type = "text", value = "",
                                            description = "Scan the destination plate barcode (optional)")
  fields[[cfg$barcodes_field]] <- barcodes_field_def()
  if (length(mine)) {
    tid <- as.integer(mine[[1]]$id)
    old <- template_upgrade(cfg, mine[[1]])
    md <- set_extra_fields(old$metadata, fields[link_field])
    md <- set_extra_fields(md, params_to_fields(info$params), group = "Flex parameters", drop = is_param_field)
    patch <- list(title = title, metadata = md)
    if (!identical(old$body, mine[[1]]$body)) patch$body <- old$body
    elab_patch(cfg, "experiments_templates", tid, fields = patch)
  } else {
    md <- set_extra_fields(NULL, fields)
    md <- set_extra_fields(md, params_to_fields(info$params), group = "Flex parameters")
    tid <- elab_create_template(cfg, title, list(body = body, metadata = md))
    elab_link_item(cfg, "experiments_templates", tid, item_id)
    if (!is.null(equipment_id)) elab_link_item(cfg, "experiments_templates", tid, equipment_id)
  }
  tid
}

#' Fill in a protocol Resource's deck from a run
#'
#' The Opentrons App can't analyse a protocol with a CSV parameter, so a
#' newly imported protocol has no pipettes, labware or modules listed. After
#' its first run on the robot, the bridge copies them from the run record.
#' Does nothing when the deck is already filled in.
#'
#' @param cfg A [bridge_config()].
#' @param item_id Protocol item id.
#' @param run Run record from [flex_run()].
#' @return `TRUE` when the Resource was updated.
#' @export
protocol_backfill_deck <- function(cfg, item_id, run) {
  it <- elab_item(cfg, item_id)
  body <- it$body %||% ""
  if (!grepl(deck_pending_note, body, fixed = TRUE)) return(FALSE)
  lw <- run[["labware"]] %||% list()
  lw <- lw[!duplicated(vapply(lw, function(l) l$id %||% "", ""))]
  mods <- run$modules %||% list()
  info <- list(
    pipettes = rows_df(lapply(run$pipettes %||% list(), function(p) c(mount = p$mount %||% "", pipetteName = p$pipetteName %||% "")),
                       c("mount", "pipetteName")),
    labware = rows_df(lapply(Filter(function(l) !grepl("trash", l$loadName %||% ""), lw), function(l) {
      c(slot = location_slot(l$location, lw, mods), loadName = l$loadName %||% "", displayName = l$displayName %||% "")
    }), c("slot", "loadName", "displayName")),
    modules = rows_df(lapply(mods, function(m) c(slot = location_slot(m$location, lw, mods), model = m$model %||% "")),
                      c("slot", "model"))
  )
  deck <- protocol_deck_html(info, sprintf("From robot run %s.", run$id %||% ""))
  start <- regexpr("<h3>Pipettes</h3>", body, fixed = TRUE)
  end <- regexpr("<h3>Runtime parameters</h3>", body, fixed = TRUE)
  if (start < 0 || end < start) return(FALSE)
  elab_patch_item(cfg, item_id, list(body = paste0(substr(body, 1, start - 1), deck, substring(body, end))))
  TRUE
}
