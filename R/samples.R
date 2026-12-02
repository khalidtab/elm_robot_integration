#' Read eLabFTW extra fields into a named list
#'
#' eLabFTW stores extra fields in `metadata` as a JSON string:
#' `{"extra_fields": {"Well": {"type": "text", "value": "A1"}, ...}}`.
#'
#' @param metadata The `metadata` field of an item or experiment (string,
#'   list or `NULL`).
#' @return Named list of field values.
#' @export
extra_fields <- function(metadata) {
  if (is.null(metadata) || identical(metadata, "")) return(list())
  if (is.character(metadata)) metadata <- jsonlite::fromJSON(metadata, simplifyVector = FALSE)
  lapply(metadata$extra_fields %||% list(), function(f) f$value %||% NA)
}

#' Well names on a 96-well plate in column order (A1, B1, ..., H12)
#' @param n Number of wells.
#' @export
plate_wells <- function(n) {
  if (n > 96) stop("More than 96 samples; split them over two runs.", call. = FALSE)
  wells <- paste0(rep(LETTERS[1:8], 12), rep(1:12, each = 8))
  wells[seq_len(n)]
}

#' Build the sample table for an experiment
#'
#' Splits the experiment's linked items into the protocol item (category
#' `cfg$protocol_category`) and samples, ignoring the Flex equipment item. Each sample becomes one row with its
#' eLabFTW id, title, and every extra field. Samples without a `Well` field
#' get the next free well in column order.
#'
#' @param cfg A [bridge_config()].
#' @param exp An experiment record from [elab_experiment()].
#' @param check Stop when two samples share a well. The bridge turns this
#'   off and reports it with the other pre-run checks instead.
#' @return A list with `protocol_item` (id), `protocol_title` and `samples`
#'   (data frame).
#' @export
experiment_samples <- function(cfg, exp, check = TRUE) {
  ids <- elab_linked_item_ids(exp)
  items <- lapply(ids, function(i) elab_item(cfg, i))
  # The Flex equipment item is linked for traceability; it is not a sample.
  is_equipment <- vapply(items, function(it) identical(it$category_title, cfg$equipment_category), logical(1))
  items <- items[!is_equipment]
  is_protocol <- vapply(items, function(it) identical(it$category_title, cfg$protocol_category), logical(1))

  if (sum(is_protocol) != 1) {
    stop(sprintf("Experiment %s needs exactly one linked '%s' item (found %d).",
                 exp$id, cfg$protocol_category, sum(is_protocol)), call. = FALSE)
  }
  if (!any(!is_protocol)) {
    stop(sprintf("Experiment %s has no linked samples.", exp$id), call. = FALSE)
  }
  list(
    protocol_item = as.integer(items[is_protocol][[1]]$id),
    protocol_title = items[is_protocol][[1]]$title %||% "",
    samples = samples_table(items[!is_protocol], check = check)
  )
}

#' Turn eLabFTW item records into a sample data frame
#' @param items List of item records.
#' @param check Stop when two samples share a well.
#' @return A data frame. Its attribute `auto_wells` lists the wells given to
#'   samples that had none.
#' @export
samples_table <- function(items, check = TRUE) {
  rows <- lapply(items, function(it) {
    c(list(elab_id = as.integer(it$id), name = it$title), extra_fields(it$metadata))
  })
  cols <- unique(unlist(lapply(rows, names)))
  df <- as.data.frame(
    lapply(stats::setNames(cols, cols), function(cl) {
      vapply(rows, function(r) as.character(r[[cl]] %||% NA), character(1))
    }),
    stringsAsFactors = FALSE, check.names = FALSE
  )
  df$elab_id <- as.integer(df$elab_id)
  if (!"Well" %in% names(df)) df$Well <- NA_character_
  free <- setdiff(plate_wells(96), df$Well)
  missing <- is.na(df$Well) | df$Well == ""
  df$Well[missing] <- free[seq_len(sum(missing))]
  attr(df, "auto_wells") <- df$Well[missing]
  if (check && anyDuplicated(df$Well)) {
    stop("Two samples share a well: ", paste(unique(df$Well[duplicated(df$Well)]), collapse = ", "),
         call. = FALSE)
  }
  df
}
