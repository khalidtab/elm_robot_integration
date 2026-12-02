# Thin client for the eLabFTW REST API v2.
# Checked end to end against eLabFTW 6.1.1. Lines marked GUESS still
# need checking against a running instance.

elab_req <- function(cfg, ...) {
  req <- httr2::request(cfg$elab_url) |>
    httr2::req_url_path_append("api", "v2", ...) |>
    httr2::req_headers(Authorization = cfg$elab_key, .redact = "Authorization") |>
    httr2::req_user_agent("elmflex") |>
    httr2::req_retry(max_tries = 3)
  if (!isTRUE(cfg$verify_ssl)) {
    req <- httr2::req_options(req, ssl_verifypeer = 0L, ssl_verifyhost = 0L)
  }
  req
}

elab_json <- function(req) {
  httr2::resp_body_json(httr2::req_perform(req), simplifyVector = FALSE)
}

#' List experiments with a given status
#'
#' @param cfg A [bridge_config()].
#' @param status Status title, e.g. `cfg$status_ready`.
#' @param limit How many recent experiments to scan.
#' @return A list of experiment records (lists).
#' @export
elab_experiments_with_status <- function(cfg, status, limit = 200) {
  # Filtering client-side on `status_title` keeps this independent of the
  # search syntax, which changed between eLabFTW versions.
  exps <- elab_req(cfg, "experiments") |>
    httr2::req_url_query(limit = limit) |>
    elab_json()
  Filter(function(e) identical(e$status_title, status), exps)
}

#' Get one experiment / item
#' @param cfg A [bridge_config()].
#' @param id Entity id.
#' @export
elab_experiment <- function(cfg, id) elab_json(elab_req(cfg, "experiments", id))

#' @rdname elab_experiment
#' @export
elab_item <- function(cfg, id) elab_json(elab_req(cfg, "items", id))

#' List resource (item) ids for picking samples, e.g. in the Shiny app
#' @param cfg A [bridge_config()].
#' @param limit Max items.
#' @export
elab_items <- function(cfg, limit = 500) {
  elab_req(cfg, "items") |> httr2::req_url_query(limit = limit) |> elab_json()
}

# Ids of items linked to an experiment. eLabFTW 4 used `itemid`, 5 uses
# `entityid`; accept both.
elab_linked_item_ids <- function(exp) {
  vapply(exp$items_links %||% list(), function(l) {
    as.integer(l$entityid %||% l$itemid %||% l$id)
  }, integer(1))
}

#' Look up the numeric id of an experiment status by its title
#' @param cfg A [bridge_config()].
#' @param title Status title.
#' @export
elab_status_id <- function(cfg, title) {
  # "current" as team id works on eLabFTW 6.1.1; older versions may need the numeric id.
  sts <- elab_json(elab_req(cfg, "teams", "current", "experiments_status"))
  hit <- Filter(function(s) identical(s$title, title), sts)
  if (!length(hit)) {
    stop(sprintf("No experiment status called '%s' in eLabFTW. Create it under Admin panel > Status.", title),
         call. = FALSE)
  }
  as.integer(hit[[1]]$id)
}

elab_patch_experiment <- function(cfg, id, fields) {
  elab_req(cfg, "experiments", id) |>
    httr2::req_method("PATCH") |>
    httr2::req_body_json(fields, auto_unbox = TRUE) |>
    httr2::req_perform()
  invisible(TRUE)
}

#' Change an experiment's status
#' @inheritParams elab_status_id
#' @param id Experiment id.
#' @export
elab_set_status <- function(cfg, id, title) {
  elab_patch_experiment(cfg, id, list(status = elab_status_id(cfg, title)))
}

#' Append HTML to the end of an experiment's body
#' @param cfg A [bridge_config()].
#' @param id Experiment id.
#' @param html HTML fragment to add.
#' @export
elab_append_body <- function(cfg, id, html) {
  body <- elab_experiment(cfg, id)$body %||% ""
  elab_patch_experiment(cfg, id, list(body = paste0(body, html)))
}

#' Add a tag to an experiment
#' @inheritParams elab_append_body
#' @param tag Tag text.
#' @export
elab_add_tag <- function(cfg, id, tag) {
  elab_req(cfg, "experiments", id, "tags") |>
    httr2::req_body_json(list(tag = tag), auto_unbox = TRUE) |>
    httr2::req_perform()
  invisible(TRUE)
}

#' Attach a file to an experiment
#' @inheritParams elab_append_body
#' @param path Local file.
#' @param comment Upload comment.
#' @export
elab_upload <- function(cfg, id, path, comment = "") {
  elab_req(cfg, "experiments", id, "uploads") |>
    httr2::req_body_multipart(file = curl::form_file(path), comment = comment) |>
    httr2::req_perform()
  invisible(TRUE)
}

#' Download the first attachment of an item whose name matches a pattern
#' @param cfg A [bridge_config()].
#' @param item_id Item id.
#' @param pattern Regex on the file name.
#' @param dest Directory to save into.
#' @return Path to the downloaded file.
#' @export
elab_download_item_file <- function(cfg, item_id, pattern = "\\.py$", dest = tempdir()) {
  ups <- elab_uploads(cfg, "items", item_id, current = TRUE)
  hit <- Filter(function(u) grepl(pattern, u$real_name), ups)
  if (!length(hit)) {
    stop(sprintf("Item %s has no attachment matching '%s'.", item_id, pattern), call. = FALSE)
  }
  path <- file.path(dest, basename(hit[[1]]$real_name))
  resp <- elab_req(cfg, "items", item_id, "uploads", hit[[1]]$id) |>
    httr2::req_url_query(format = "binary") |>
    httr2::req_perform()
  writeBin(httr2::resp_body_raw(resp), path)
  path
}

`%||%` <- function(x, y) if (is.null(x)) y else x

#' Create an experiment, link items to it and mark it ready for the robot
#'
#' This is what the Shiny picker calls; you can also call it from a script.
#'
#' @param cfg A [bridge_config()].
#' @param title Experiment title.
#' @param protocol_item Id of the item holding the Flex protocol.
#' @param sample_items Ids of the sample items.
#' @param ready If `TRUE`, set the status to `cfg$status_ready` so the bridge
#'   picks it up on its next pass.
#' @param template Experiment template id to start from, so the experiment
#'   gets the protocol's parameter fields. Default: the template made for
#'   this protocol by [protocol_sync()], if any.
#' @return The new experiment id.
#' @export
elab_prepare_experiment <- function(cfg, title, protocol_item, sample_items, ready = TRUE,
                                    template = protocol_template_id(cfg, protocol_item)) {
  body <- if (is.na(template %||% NA)) stats::setNames(list(), character()) else list(template = template)
  resp <- elab_req(cfg, "experiments") |>
    httr2::req_body_json(body, auto_unbox = TRUE) |>
    httr2::req_perform()
  # eLabFTW answers 201 with the new entity's URL in the Location header.
  id <- as.integer(sub(".*/", "", httr2::resp_header(resp, "Location")))
  elab_patch_experiment(cfg, id, list(title = title))
  # A template may already link the protocol (and the Flex item).
  have <- elab_linked_item_ids(elab_experiment(cfg, id))
  for (item in setdiff(c(protocol_item, sample_items), have)) {
    # eLabFTW rejects a body-less POST here ("Incorrect content-type header"),
    # so send an empty JSON object. Checked on eLabFTW 6.1.1.
    elab_req(cfg, "experiments", id, "items_links", item) |>
      httr2::req_body_json(stats::setNames(list(), character())) |>
      httr2::req_perform()
  }
  if (ready) elab_set_status(cfg, id, cfg$status_ready)
  id
}

#' Template made for a protocol item by [protocol_sync()]
#' @param cfg A [bridge_config()].
#' @param protocol_item Protocol item id.
#' @return Template id or `NA`.
#' @export
protocol_template_id <- function(cfg, protocol_item) {
  # The template list has no metadata, so read each "Flex: " template.
  tpl <- tryCatch(elab_templates(cfg), error = function(e) list())
  for (t in Filter(function(t) startsWith(t$title %||% "", "Flex: "), tpl)) {
    full <- tryCatch(elab_template(cfg, t$id), error = function(e) NULL)
    linked <- as.character(extra_fields(full$metadata)[["Flex protocol item"]] %||% "")
    if (identical(linked, as.character(protocol_item))) return(as.integer(t$id))
  }
  NA_integer_
}
