# Inventory: after a run, subtract what the robot aspirated from each
# sample's stored quantity in eLabFTW. Off by default
# (`bridge_config(update_inventory = TRUE)` turns it on).

#' Volume aspirated from each well of the sample labware
#'
#' @param commands From [flex_run_commands()].
#' @param sample_labware How the protocol labels the sample labware: its
#'   label (`load_labware(..., label = "Samples")`), load name or deck slot.
#' @return Data frame `Well`, `used_ul`.
#' @export
aspirated_by_well <- function(commands, sample_labware) {
  ids <- character()
  for (c in commands) {
    if (!identical(c$commandType, "loadLabware")) next
    keys <- c(c$params$displayName, c$params$loadName, c$params$location$slotName, c$result$definition$metadata$displayName)
    if (sample_labware %in% keys) ids <- c(ids, c$result$labwareId)
  }
  asp <- Filter(function(c) identical(c$commandType, "aspirate") && identical(c$status, "succeeded") &&
                  (c$params$labwareId %||% "") %in% ids, commands)
  if (!length(asp)) return(data.frame(Well = character(), used_ul = numeric()))
  well <- vapply(asp, function(c) c$params$wellName %||% "", "")
  vol <- vapply(asp, function(c) as.numeric(c$params$volume %||% 0), numeric(1))
  out <- stats::aggregate(vol, list(Well = well), sum)
  names(out)[2] <- "used_ul"
  out
}

# Microlitres per unit of a container's volume unit, or NA for other units.
# The micro sign arrives in several encodings, so any non-ASCII prefix
# before "L" is taken as micro.
ul_per_unit <- function(unit) {
  u <- tolower(trimws(as.character(unit %||% "")))
  if (!grepl("l$", u, useBytes = TRUE)) return(NA_real_)
  prefix <- sub("l$", "", u, useBytes = TRUE)
  if (prefix == "") return(1e6)
  if (prefix == "m") return(1e3)
  if (prefix == "n") return(1e-3)
  if (prefix == "u" || grepl("[^ -~]", prefix, useBytes = TRUE)) return(1)
  NA_real_
}

#' Subtract used volumes from the samples' eLabFTW containers
#'
#' Each sample's first container with a volume unit (nL, uL, mL, L) is
#' reduced. Samples without such a container are listed but not changed.
#'
#' @param cfg A [bridge_config()].
#' @param commands From [flex_run_commands()].
#' @param samples Data frame with `elab_id` and `Well` (the sample sheet).
#' @return Data frame of changes.
#' @export
inventory_update <- function(cfg, commands, samples) {
  samples <- as.data.frame(samples, stringsAsFactors = FALSE)
  used <- merge(samples[, c("elab_id", "Well")], aspirated_by_well(commands, cfg$sample_labware), by = "Well")
  out <- data.frame(Sample = integer(), Well = character(), `Used (uL)` = numeric(),
                    Before = character(), After = character(), stringsAsFactors = FALSE, check.names = FALSE)
  for (i in seq_len(nrow(used))) {
    r <- used[i, ]
    conts <- elab_containers(cfg, r$elab_id)
    conts <- Filter(function(k) !is.na(ul_per_unit(k$qty_unit)), conts)
    if (!length(conts)) {
      out[nrow(out) + 1, ] <- list(r$elab_id, r$Well, r$used_ul, "no volume container", "unchanged")
      next
    }
    k <- conts[[1]]
    unit <- k$qty_unit
    before <- as.numeric(k$qty_stored %||% 0)
    after <- max(0, before - r$used_ul / ul_per_unit(unit))
    elab_set_container_qty(cfg, r$elab_id, k$id, after)
    out[nrow(out) + 1, ] <- list(r$elab_id, r$Well, r$used_ul, paste(before, unit), paste(signif(after, 6), unit))
  }
  out
}
