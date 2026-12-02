# More eLabFTW REST API v2 calls: items, categories, uploads, steps,
# templates, bookings and containers. Endpoint names come from the eLabFTW
# API v2 reference. Lines marked GUESS have not been run against a real
# eLabFTW yet.

# eLabFTW answers a create with 201 and the new entity's URL in Location.
location_id <- function(resp) {
  as.integer(sub(".*/", "", httr2::resp_header(resp, "Location")))
}

empty_json <- function() stats::setNames(list(), character())

elab_post_json <- function(cfg, ..., body = empty_json()) {
  elab_req(cfg, ...) |>
    httr2::req_body_json(body, auto_unbox = TRUE, null = "null") |>
    httr2::req_perform()
}

elab_patch <- function(cfg, ..., fields) {
  elab_req(cfg, ...) |>
    httr2::req_method("PATCH") |>
    httr2::req_body_json(fields, auto_unbox = TRUE, null = "null") |>
    httr2::req_perform()
  invisible(TRUE)
}

#' Find (or create) a Resource category by title
#'
#' @param cfg A [bridge_config()].
#' @param title Category title.
#' @param create Create it when missing.
#' @return The category id, or `NA` when missing and `create = FALSE`.
#' @export
elab_category_id <- function(cfg, title, create = TRUE) {
  cats <- elab_json(elab_req(cfg, "teams", "current", "resources_categories"))
  hit <- Filter(function(x) identical(x$title, title), cats)
  if (length(hit)) return(as.integer(hit[[1]]$id))
  if (!create) return(NA_integer_)
  # eLabFTW 6.1.1 ignores `title` on create, so set it afterwards.
  id <- location_id(elab_post_json(cfg, "teams", "current", "resources_categories",
                                   body = list(title = title)))
  elab_patch(cfg, "teams", "current", "resources_categories", id, fields = list(title = title))
  id
}

#' Create a Resource in a category
#' @param cfg A [bridge_config()].
#' @param category Category title (created when missing).
#' @param title Item title.
#' @param fields Other fields to set, e.g. `body`, `metadata`.
#' @return The new item id.
#' @export
elab_create_item <- function(cfg, category, title, fields = list()) {
  cat_id <- elab_category_id(cfg, category)
  id <- location_id(elab_post_json(cfg, "items"))
  # eLabFTW 6.1.1 ignores category_id on create; PATCH it.
  elab_patch(cfg, "items", id, fields = c(list(title = title, category = cat_id), fields))
  id
}

#' Update fields of a Resource
#' @param cfg A [bridge_config()].
#' @param id Item id.
#' @param fields Named list, e.g. `list(body = "...", metadata = "...")`.
#' @export
elab_patch_item <- function(cfg, id, fields) elab_patch(cfg, "items", id, fields = fields)

#' Full records of every Resource in a category
#' @param cfg A [bridge_config()].
#' @param category Category title.
#' @export
elab_items_in_category <- function(cfg, category) {
  hits <- Filter(function(i) identical(i$category_title, category), elab_items(cfg))
  # The list view may leave out the body and metadata; fetch each one.
  lapply(hits, function(i) elab_item(cfg, i$id))
}

#' List and add attachments of any entity
#' @param cfg A [bridge_config()].
#' @param type `"experiments"`, `"items"` or `"experiments_templates"`.
#' @param id Entity id.
#' @param current Only the current version of each file: archived files
#'   (a replaced file is archived, `state` 2) are left out, and of several
#'   files with the same name only the newest is kept. (`latest_upload_id`
#'   can't be used for this: on eLabFTW 6.1.1 it is the newest upload of
#'   the whole entity.)
#' @export
elab_uploads <- function(cfg, type, id, current = FALSE) {
  ups <- elab_json(elab_req(cfg, type, id, "uploads"))
  if (!current) return(ups)
  ups <- Filter(function(u) is.null(u$state) || identical(as.integer(u$state), 1L), ups)
  if (!length(ups)) return(ups)
  ids <- vapply(ups, function(u) as.integer(u$id %||% 0L), integer(1))
  ups <- ups[order(ids, decreasing = TRUE)]
  ups[!duplicated(vapply(ups, function(u) u$real_name %||% "", ""))]
}

#' @rdname elab_uploads
#' @param path Local file.
#' @param comment Upload comment.
#' @export
elab_upload_to <- function(cfg, type, id, path, comment = "") {
  elab_req(cfg, type, id, "uploads") |>
    httr2::req_body_multipart(file = curl::form_file(path), comment = comment) |>
    httr2::req_perform()
  invisible(TRUE)
}

#' @rdname elab_uploads
#' @param upload_id Id of the attachment to replace. eLabFTW archives the old
#'   file and keeps it visible as an earlier version.
#' @export
elab_replace_upload <- function(cfg, type, id, upload_id, path, comment = "") {
  # POST to the upload's own URL replaces it; checked on eLabFTW 6.1.1.
  elab_req(cfg, type, id, "uploads", upload_id) |>
    httr2::req_body_multipart(file = curl::form_file(path), comment = comment) |>
    httr2::req_perform()
  invisible(TRUE)
}

#' Link a Resource to an experiment or template
#' @param cfg A [bridge_config()].
#' @param type `"experiments"` or `"experiments_templates"`.
#' @param id Entity id.
#' @param item Item id to link.
#' @export
elab_link_item <- function(cfg, type, id, item) {
  # Needs a JSON body, checked on eLabFTW 6.1.1.
  elab_post_json(cfg, type, id, "items_links", item)
  invisible(TRUE)
}

#' Add a step to an experiment
#' @param cfg A [bridge_config()].
#' @param exp_id Experiment id.
#' @param body Step text.
#' @param finished Tick it off straight away.
#' @return The step id.
#' @export
elab_add_step <- function(cfg, exp_id, body, finished = TRUE) {
  id <- location_id(elab_post_json(cfg, "experiments", exp_id, "steps", body = list(body = body)))
  # Steps are ticked with action "finish"; checked on eLabFTW 6.1.1.
  if (finished) elab_patch(cfg, "experiments", exp_id, "steps", id, fields = list(action = "finish"))
  id
}

#' Experiment templates
#' @param cfg A [bridge_config()].
#' @export
elab_templates <- function(cfg) elab_json(elab_req(cfg, "experiments_templates"))

#' @rdname elab_templates
#' @param id Template id.
#' @export
elab_template <- function(cfg, id) elab_json(elab_req(cfg, "experiments_templates", id))

#' @rdname elab_templates
#' @param title Template title.
#' @param fields Other fields (body, metadata).
#' @return The new template id.
#' @export
elab_create_template <- function(cfg, title, fields = list()) {
  id <- location_id(elab_post_json(cfg, "experiments_templates", body = list(title = title)))
  elab_patch(cfg, "experiments_templates", id, fields = c(list(title = title), fields))
  id
}

#' Book an item in the eLabFTW scheduler
#' @param cfg A [bridge_config()].
#' @param item_id Bookable item id.
#' @param start,end `POSIXct` times.
#' @param title Booking title.
#' @return The booking (event) id.
#' @export
elab_book <- function(cfg, item_id, start, end, title) {
  # POST events/{item_id}; checked on eLabFTW 6.1.1.
  resp <- elab_post_json(cfg, "events", item_id, body = list(
    start = elab_time(cfg, start), end = elab_time(cfg, end), title = title
  ))
  location_id(resp)
}

#' @rdname elab_book
#' @param event_id Booking id from [elab_book()].
#' @export
elab_end_booking <- function(cfg, event_id, start, end = Sys.time()) {
  # A single booking lives at the singular route event/{id}; the datetime
  # target needs both ends. Checked on eLabFTW 6.1.1.
  elab_patch(cfg, "event", event_id, fields = list(
    target = "datetime", start = elab_time(cfg, start), end = elab_time(cfg, end)
  ))
}

#' @rdname elab_book
#' @export
elab_booking <- function(cfg, event_id) elab_json(elab_req(cfg, "event", event_id))

#' Containers (stored quantities) of a Resource
#' @param cfg A [bridge_config()].
#' @param item_id Item id.
#' @export
elab_containers <- function(cfg, item_id) {
  # Containers are nested under the entity; checked on eLabFTW 6.1.1.
  elab_json(elab_req(cfg, "items", item_id, "containers"))
}

#' @rdname elab_containers
#' @param container_id Container id.
#' @param qty New stored quantity, in the container's unit.
#' @export
elab_set_container_qty <- function(cfg, item_id, container_id, qty) {
  elab_patch(cfg, "items", item_id, "containers", container_id, fields = list(qty_stored = qty))
}

# eLabFTW ignores any UTC offset and stores the wall time as if it were in
# the server's time zone, so send wall time in that zone. It rejects
# "YYYY-MM-DDTHH:MM:SS" without an offset but accepts this form (checked on
# eLabFTW 6.1.1).
elab_time <- function(cfg, t) format(t, "%Y-%m-%d %H:%M:%S", tz = cfg$elab_tz %||% "")

# ---- extra fields ----------------------------------------------------------

parse_metadata <- function(metadata) {
  if (is.null(metadata) || identical(metadata, "")) return(list())
  if (is.character(metadata)) return(jsonlite::fromJSON(metadata, simplifyVector = FALSE))
  metadata
}

#' Set extra fields in eLabFTW metadata, keeping everything else
#'
#' @param metadata Existing `metadata` (string, list or `NULL`).
#' @param fields Named list of field definitions, e.g.
#'   `list(Volume = list(type = "number", value = "50"))`. A `NULL` entry
#'   removes that field.
#' @param group Optional group name to put the fields under.
#' @param drop Function taking (name, field) and returning `TRUE` for
#'   existing fields to remove first, e.g. stale parameters.
#' @return Metadata as a JSON string.
#' @export
set_extra_fields <- function(metadata, fields, group = NULL, drop = NULL) {
  md <- parse_metadata(metadata)
  ef <- md$extra_fields %||% list()
  if (!is.null(drop)) {
    keep <- vapply(names(ef), function(n) !isTRUE(drop(n, ef[[n]])), logical(1))
    ef <- ef[keep]
  }
  gid <- NULL
  if (!is.null(group)) {
    groups <- md$elabftw$extra_fields_groups %||% list()
    hit <- Filter(function(g) identical(g$name, group), groups)
    if (length(hit)) {
      gid <- hit[[1]]$id
    } else {
      gid <- max(c(0L, vapply(groups, function(g) as.integer(g$id), integer(1)))) + 1L
      groups <- c(groups, list(list(id = gid, name = group)))
    }
    md$elabftw$extra_fields_groups <- groups
  }
  for (n in names(fields)) {
    f <- fields[[n]]
    if (is.null(f)) {
      ef[[n]] <- NULL
      next
    }
    if (!is.null(gid)) f$group_id <- gid
    ef[[n]] <- f
  }
  md$extra_fields <- if (length(ef)) ef else empty_json()
  as.character(jsonlite::toJSON(md, auto_unbox = TRUE, null = "null"))
}

# eLabFTW's extended search. A field name with a space must be quoted, or
# eLabFTW answers 400 "SyntaxError" (checked on eLabFTW 6.1.1).
extrafield_query <- function(field, value) sprintf('extrafield:"%s":%s', gsub('"', "", field, fixed = TRUE), value)

#' Find Resources by barcode
#'
#' Matches a scanned code against each item's `custom_id`, an extra field
#' called `Barcode` (or `cfg$barcode_field`), or the title. Works with any
#' keyboard-style barcode or QR scanner.
#'
#' @param cfg A [bridge_config()].
#' @param codes Scanned codes.
#' @return Named integer vector: item id per code (`NA` when not found).
#' @export
elab_find_by_barcode <- function(cfg, codes) {
  codes <- trimws(codes[nzchar(trimws(codes))])
  items <- elab_items(cfg)
  keys <- lapply(items, function(it) c(as.character(it$custom_id %||% NA), it$title %||% NA))
  vapply(stats::setNames(codes, codes), function(code) {
    hit <- which(vapply(keys, function(k) code %in% k, logical(1)))
    if (length(hit)) return(as.integer(items[[hit[1]]]$id))
    # The item list carries no extra fields; ask eLabFTW to search them.
    # Checked on eLabFTW 6.1.1.
    found <- elab_req(cfg, "items") |>
      httr2::req_url_query(extended = extrafield_query(cfg$barcode_field, code)) |>
      elab_json()
    if (length(found)) as.integer(found[[1]]$id) else NA_integer_
  }, integer(1))
}

# ---- comments, lock and timestamp ------------------------------------------

#' Comment on an experiment or Resource
#'
#' eLabFTW notifies the entry's owner of a new comment (in the app, and by
#' email when the owner turned that on and the server can send mail), unless
#' the comment comes from the owner's own account.
#' @param cfg A [bridge_config()].
#' @param id Entity id.
#' @param text Comment text.
#' @param type `"experiments"` or `"items"`.
#' @export
elab_comment <- function(cfg, id, text, type = "experiments") {
  # POST {type}/{id}/comments {"comment": ...}, from the eLabFTW 6.1 API docs.
  elab_post_json(cfg, type, id, "comments", body = list(comment = text))
  invisible(TRUE)
}

#' Timestamp or lock an experiment
#'
#' `elab_timestamp()` asks eLabFTW for an RFC 3161 trusted timestamp of the
#' experiment (the sysadmin sets the timestamp authority; the token is kept
#' as an archived attachment). `elab_lock()` locks the experiment so it can
#' no longer be edited; it does nothing when the experiment is already
#' locked.
#' @param cfg A [bridge_config()].
#' @param id Experiment id.
#' @export
elab_timestamp <- function(cfg, id) {
  elab_patch(cfg, "experiments", id, fields = list(action = "timestamp"))
}

#' @rdname elab_timestamp
#' @export
elab_lock <- function(cfg, id) {
  if (identical(as.integer(elab_experiment(cfg, id)$locked %||% 0L), 1L)) return(invisible(FALSE))
  # "lock" toggles, hence the check above; checked against the eLabFTW 6.1 source.
  elab_patch(cfg, "experiments", id, fields = list(action = "lock"))
  invisible(TRUE)
}

#' Is an experiment locked?
#' @param exp An experiment record.
#' @keywords internal
elab_is_locked <- function(exp) identical(as.integer(exp$locked %||% 0L), 1L)

#' Download an experiment attachment by file name
#' @param cfg A [bridge_config()].
#' @param id Experiment id.
#' @param pattern Regex on the file name; the newest match is used.
#' @param dest Directory to save into.
#' @return Path, or `NULL` when there is no such attachment.
#' @export
elab_download_experiment_file <- function(cfg, id, pattern, dest = tempdir()) {
  ups <- elab_uploads(cfg, "experiments", id, current = TRUE)
  hit <- Filter(function(u) grepl(pattern, u$real_name %||% ""), ups)
  if (!length(hit)) return(NULL)
  up <- hit[[length(hit)]]
  path <- file.path(dest, basename(up$real_name))
  resp <- elab_req(cfg, "experiments", id, "uploads", up$id) |>
    httr2::req_url_query(format = "binary") |>
    httr2::req_perform()
  writeBin(httr2::resp_body_raw(resp), path)
  path
}

#' Link one experiment to another
#' @param cfg A [bridge_config()].
#' @param id Experiment that gets the link.
#' @param other Experiment to link to.
#' @export
elab_link_experiment <- function(cfg, id, other) {
  # GUESS: experiments/{id}/experiments_links/{other}, by analogy with items_links.
  elab_post_json(cfg, "experiments", id, "experiments_links", other)
  invisible(TRUE)
}

#' Set extra fields of an experiment, keeping the others
#' @param cfg A [bridge_config()].
#' @param id Experiment id.
#' @param fields Named list of field definitions, see [set_extra_fields()].
#' @param group Optional group name.
#' @param exp The experiment record, if already fetched.
#' @export
elab_set_experiment_fields <- function(cfg, id, fields, group = NULL, exp = elab_experiment(cfg, id)) {
  if (elab_is_locked(exp)) stop("Experiment ", id, " is locked.", call. = FALSE)
  # Keep what the existing definitions say (description, options, ...).
  old <- parse_metadata(exp$metadata)$extra_fields %||% list()
  for (n in names(fields)) if (!is.null(old[[n]]) && !is.null(fields[[n]])) fields[[n]] <- utils::modifyList(old[[n]], fields[[n]])
  elab_patch(cfg, "experiments", id,
             fields = list(metadata = set_extra_fields(exp$metadata, fields, group = group)))
}
