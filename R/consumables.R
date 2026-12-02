# Consumables: after a run, count down tips and labware in eLabFTW. Each
# consumable is a Resource in `cfg$consumables_category` with extra fields
#   Load name  - the Opentrons load name, e.g. opentrons_flex_96_tiprack_200ul
#   In stock   - how many are left (a number)
#   Count by   - "tip" (each tip picked up) or "labware" (each rack or plate
#                put on the deck); default: tip for tip racks, labware else
#   Reorder at - optional; an alert is left when stock falls to this
# Nothing happens for labware without such a Resource. Resources whose
# title starts with "Practice" are counted only by practice runs, and
# practice runs count only those.

#' What a run used
#' @param run Run record from [flex_run()].
#' @param commands From [flex_run_commands()].
#' @return Data frame `load_name`, `tips` (picked up), `labware` (how many
#'   were on the deck).
#' @export
consumables_used <- function(run, commands) {
  lw <- deck_labware(list(labware = run[["labware"]], commands = commands))
  lw <- Filter(function(l) !grepl("trash", l$loadName %||% ""), lw)
  empty <- data.frame(load_name = character(), tips = integer(), labware = integer(), stringsAsFactors = FALSE)
  if (!length(lw)) return(empty)
  name_of <- stats::setNames(vapply(lw, function(l) l$loadName %||% "", ""), vapply(lw, function(l) l$id %||% "", ""))
  ok <- Filter(function(c) identical(c$status, "succeeded"), commands)
  # Labware counts as used once the run did anything beyond setting up.
  started <- any(vapply(ok, function(c) !grepl("^(load|home$)", c$commandType %||% ""), logical(1)))
  tips <- table(factor(unlist(lapply(ok, function(c) {
    if (identical(c$commandType, "pickUpTip")) name_of[c$params$labwareId %||% ""]
  })), levels = unique(name_of)))
  n_lw <- table(factor(name_of, levels = unique(name_of)))
  out <- data.frame(load_name = names(n_lw), tips = as.integer(tips[names(n_lw)]),
                    labware = if (started) as.integer(n_lw) else 0L, stringsAsFactors = FALSE)
  out$tips[is.na(out$tips)] <- 0L
  out
}

#' Count down consumables in eLabFTW
#' @param cfg A [bridge_config()].
#' @param run Run record.
#' @param commands Run commands.
#' @return Data frame of changes (`Consumable`, `Used`, `Before`, `After`),
#'   with attribute `low` listing items at or below their reorder level.
#' @export
consumables_update <- function(cfg, run, commands) {
  out <- data.frame(Consumable = character(), Used = character(), Before = numeric(), After = numeric(),
                    stringsAsFactors = FALSE)
  attr(out, "low") <- character()
  items <- elab_items_in_category(cfg, cfg$consumables_category)
  if (!length(items)) return(out)
  used <- consumables_used(run, commands)
  low <- character()
  practice <- is_simulated(cfg)
  for (it in items) {
    if (!identical(startsWith(it$title %||% "", "Practice"), practice)) next
    f <- extra_fields(it$metadata)
    ln <- f[["Load name"]]
    if (is.null(ln) || is.na(ln) || !ln %in% used$load_name) next
    u <- used[used$load_name == ln, ]
    by <- tolower(f[["Count by"]] %||% NA) %|NA|% if (is_tiprack(ln)) "tip" else "labware"
    n <- if (startsWith(by, "tip")) u$tips else u$labware
    if (!n) next
    before <- suppressWarnings(as.numeric(f[["In stock"]] %||% NA))
    if (is.na(before)) before <- 0
    after <- max(0, before - n)
    def <- parse_metadata(it$metadata)$extra_fields[["In stock"]] %||% list(type = "number")
    def$value <- format(after)
    elab_patch_item(cfg, it$id, list(metadata = set_extra_fields(it$metadata, list("In stock" = def))))
    out[nrow(out) + 1, ] <- list(it$title %||% ln, sprintf("%d %s", n, if (startsWith(by, "tip")) "tips" else "items"),
                                 before, after)
    reorder <- suppressWarnings(as.numeric(f[["Reorder at"]] %||% NA))
    if (!is.na(reorder) && after <= reorder) low <- c(low, sprintf("%s (%s left)", it$title %||% ln, format(after)))
  }
  attr(out, "low") <- low
  out
}
