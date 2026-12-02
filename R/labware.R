# Custom labware library: labware definitions (Opentrons labware JSON) are
# kept as eLabFTW Resources in `cfg$labware_category`, one per load name,
# versioned like protocols. When a protocol uses one, the bridge sends the
# definition to the Flex with the protocol, so the robot never needs it
# installed by hand.

#' Where the Opentrons App keeps custom labware
#'
#' The App's custom labware folder (Settings > Custom labware). GUESS: the
#' default location; set `OPENTRONS_LABWARE_DIR` if yours differs.
#' @export
default_labware_dir <- function() {
  env <- Sys.getenv("OPENTRONS_LABWARE_DIR")
  if (nzchar(env)) return(env)
  switch(Sys.info()[["sysname"]],
    Darwin = "~/Library/Application Support/Opentrons/labware",
    Windows = file.path(Sys.getenv("APPDATA"), "Opentrons", "labware"),
    "~/.config/Opentrons/labware"
  )
}

#' Summarise a labware definition
#' @param def A parsed definition, or the path of its JSON file.
#' @return A list: `load_name`, `namespace`, `version`, `name`, `brand`,
#'   `wells`, `well_volume` (uL, largest well), `is_tiprack`.
#' @export
labware_info <- function(def) {
  if (is.character(def)) def <- jsonlite::read_json(def, simplifyVector = FALSE)
  vols <- vapply(def$wells %||% list(), function(w) as.numeric(w$totalLiquidVolume %||% NA), numeric(1))
  list(
    load_name = def$parameters$loadName %||% NA_character_,
    namespace = def$namespace %||% "custom_beta",
    version = as.integer(def$version %||% 1L),
    name = def$metadata$displayName %||% def$parameters$loadName %||% "",
    brand = def$brand$brand %||% "",
    wells = length(def$wells %||% list()),
    well_volume = if (length(vols) && any(!is.na(vols))) max(vols, na.rm = TRUE) else NA_real_,
    is_tiprack = isTRUE(def$parameters$isTiprack)
  )
}

#' Find labware definitions on this computer
#' @param dir Folder to scan (with subfolders).
#' @return Data frame `file`, `load_name`, `md5`.
#' @export
local_labware <- function(dir = default_labware_dir()) {
  dir <- path.expand(dir)
  empty <- data.frame(file = character(), load_name = character(), md5 = character(), stringsAsFactors = FALSE)
  if (!nzchar(dir) || !dir.exists(dir)) return(empty)
  files <- list.files(dir, pattern = "\\.json$", full.names = TRUE, recursive = TRUE)
  rows <- lapply(files, function(f) {
    def <- tryCatch(jsonlite::read_json(f, simplifyVector = FALSE), error = function(e) NULL)
    if (is.null(def$parameters$loadName) || is.null(def$wells)) return(NULL)
    data.frame(file = f, load_name = def$parameters$loadName, md5 = unname(tools::md5sum(f)), stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, c(list(empty), rows))
  # Several versions of one definition: keep the newest file.
  out <- out[order(file.mtime(out$file), decreasing = TRUE), , drop = FALSE]
  out <- out[!duplicated(out$load_name), , drop = FALSE]
  rownames(out) <- NULL
  out
}

labware_fields <- function(info, md5, version) {
  list(
    "Load name" = list(type = "text", value = info$load_name, readonly = TRUE),
    "Namespace" = list(type = "text", value = info$namespace, readonly = TRUE),
    "Definition version" = list(type = "number", value = as.character(info$version), readonly = TRUE),
    "Wells" = list(type = "number", value = as.character(info$wells), readonly = TRUE),
    "Well volume (uL)" = list(type = "number", value = format(info$well_volume), readonly = TRUE),
    "MD5" = list(type = "text", value = md5, readonly = TRUE),
    "Version" = list(type = "number", value = as.character(version), readonly = TRUE)
  )
}

labware_body <- function(info, history) {
  paste0(
    "<h2>", html_escape(info$name), "</h2>",
    "<p>Custom labware for the Opentrons Flex. Load it in a protocol with ",
    "<code>protocol.load_labware(\"", html_escape(info$load_name), "\", ...)</code>; ",
    "the bridge sends this definition to the robot with the protocol.</p>",
    html_table(data.frame(
      Property = c("Load name", "Brand", "Wells", "Largest well (uL)", "Tip rack"),
      Value = c(info$load_name, info$brand, info$wells, format(info$well_volume), if (info$is_tiprack) "yes" else "no"),
      stringsAsFactors = FALSE
    )),
    versions_heading, paste(history, collapse = "")
  )
}

#' Import custom labware definitions into eLabFTW
#'
#' Each definition found by [local_labware()] becomes (or updates) a Resource
#' in `cfg$labware_category` with the JSON attached. A changed definition
#' replaces the attachment (eLabFTW keeps the old one) and bumps `Version`.
#' You can also add definitions by hand: create a Resource in that category
#' and attach the `.json` file; the bridge reads the load name from it.
#' @param cfg A [bridge_config()].
#' @param dir Folder to scan.
#' @return Data frame `load_name`, `item`, `action`, `version`.
#' @export
labware_sync <- function(cfg, dir = cfg$labware_dir) {
  local <- local_labware(dir)
  done <- data.frame(load_name = character(), item = integer(), action = character(), version = integer(),
                     stringsAsFactors = FALSE)
  if (!nrow(local)) return(done)
  existing <- elab_items_in_category(cfg, cfg$labware_category)
  by_name <- list()
  for (it in existing) {
    ln <- extra_fields(it$metadata)[["Load name"]]
    if (!is.null(ln) && !is.na(ln)) by_name[[ln]] <- it
  }
  for (i in seq_len(nrow(local))) {
    row <- local[i, ]
    it <- by_name[[row$load_name]]
    old <- if (is.null(it)) NULL else extra_fields(it$metadata)
    if (!is.null(old) && identical(old[["MD5"]], row$md5)) next
    info <- labware_info(row$file)
    version <- if (is.null(old)) 1L else as.integer(old[["Version"]] %||% 0L) + 1L
    line <- log_line(sprintf("Version %d imported from %s (MD5 %s).", version, basename(row$file), substr(row$md5, 1, 8)))
    comment <- sprintf("Labware definition, version %d", version)
    if (is.null(it)) {
      id <- elab_create_item(cfg, cfg$labware_category, info$name, list(
        body = labware_body(info, line), metadata = set_extra_fields(NULL, labware_fields(info, row$md5, version))
      ))
      elab_upload_to(cfg, "items", id, row$file, comment)
      action <- "created"
    } else {
      id <- as.integer(it$id)
      elab_patch_item(cfg, id, list(
        body = labware_body(info, c(body_history(it$body), line)),
        metadata = set_extra_fields(it$metadata, labware_fields(info, row$md5, version))
      ))
      ups <- Filter(function(u) grepl("\\.json$", u$real_name %||% ""), elab_uploads(cfg, "items", id, current = TRUE))
      if (length(ups)) elab_replace_upload(cfg, "items", id, ups[[1]]$id, row$file, comment)
      else elab_upload_to(cfg, "items", id, row$file, comment)
      action <- "updated"
    }
    message(sprintf("[%s] labware %s %s as item %d (version %d)", format(Sys.time()), row$load_name, action, id, version))
    done[nrow(done) + 1, ] <- list(row$load_name, id, action, version)
  }
  done
}

#' Custom labware definitions a protocol needs
#'
#' Looks through the labware library for load names that appear in the
#' protocol's code and downloads their definitions.
#' @param cfg A [bridge_config()].
#' @param protocol Path of the protocol file.
#' @param dest Directory to save into.
#' @return Paths of the definition files (may be empty).
#' @export
labware_for_protocol <- function(cfg, protocol, dest = dirname(protocol)) {
  src <- paste(readLines(protocol, warn = FALSE), collapse = "\n")
  items <- tryCatch(elab_items_in_category(cfg, cfg$labware_category), error = function(e) list())
  out <- character()
  for (it in items) {
    ln <- extra_fields(it$metadata)[["Load name"]]
    if (is.null(ln) || is.na(ln)) {
      # Added by hand: read the load name from the attached definition.
      path <- tryCatch(elab_download_item_file(cfg, it$id, "\\.json$", tempdir()), error = function(e) NULL)
      ln <- if (!is.null(path)) labware_info(path)$load_name else NA
    }
    if (is.na(ln) || !grepl(paste0("[\"']", ln, "[\"']"), src)) next
    sub_dir <- file.path(dest, paste0("labware-", it$id))
    dir.create(sub_dir, showWarnings = FALSE)
    out <- c(out, elab_download_item_file(cfg, it$id, "\\.json$", sub_dir))
  }
  out
}
