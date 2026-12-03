# One-time eLabFTW setup for the bridge. Safe to run again: anything that
# already exists is left alone.

#' Prepare eLabFTW for the Flex bridge
#'
#' Creates, when missing:
#' * the experiment statuses the bridge uses (`cfg$status_ready`,
#'   `cfg$status_running`, `cfg$status_done`, `cfg$status_failed`,
#'   `cfg$status_fix`, and `cfg$status_pause`, `cfg$status_resume`,
#'   `cfg$status_stop` for run control);
#' * the Resource categories for protocols, samples, equipment, custom
#'   labware and consumables;
#' * the bookable "Opentrons Flex" equipment Resource;
#' * with `practice = TRUE`, a practice protocol (the example sample
#'   transfer, imported like any other protocol, so it gets its experiment
#'   template), practice samples with wells, volumes and barcodes, and
#'   practice consumables (tips and plates) that practice runs count down.
#'   "Practice sample FAIL" makes a practice run fail on purpose, and
#'   "Practice sample TOO MUCH" (500 uL, more than a well holds) is stopped
#'   by the pre-run checks. The practice protocol gets an example plate
#'   layout (`practice_plate_layout.csv`) to try the plate layout input
#'   with; one of its rows is a sample that does not exist yet, so the
#'   bridge creates it.
#' * the "Sample barcodes" field and the sample picker link on Flex
#'   experiment templates made by an older elmflex (see
#'   [templates_upgrade()]);
#' * a team announcement with the sample picker's address
#'   (`cfg$picker_url`), added to any announcement already there.
#'
#' Needs an API key of a user who can change the team's statuses and
#' categories (a team admin).
#'
#' @param cfg A [bridge_config()]; [practice_config()] works too, no robot
#'   is contacted.
#' @param sample_category Resource category for samples.
#' @param practice Also add the practice protocol and samples.
#' @param n_practice How many ordinary practice samples.
#' @return A data frame of what was checked (`what`, `name`, `id`,
#'   `action`: "exists" or "created"), invisibly; it is also printed.
#' @export
elab_setup <- function(cfg = practice_config(), sample_category = "Sample", practice = TRUE,
                       n_practice = 3) {
  log <- data.frame(what = character(), name = character(), id = integer(), action = character(),
                    stringsAsFactors = FALSE)
  note <- function(what, name, id, action) {
    log[nrow(log) + 1, ] <<- list(what, name, as.integer(id), action)
    message(sprintf("%-10s %-40s %s%s", what, name, action, if (is.na(id)) "" else sprintf(" (id %s)", id)))
  }

  colors <- c("29AEB9", "FFA500", "54AA08", "C0392B", "8E44AD", "F1C40F", "1ABC9C", "7F8C8D")
  sts <- c(cfg$status_ready, cfg$status_running, cfg$status_done, cfg$status_failed, cfg$status_fix,
           cfg$status_pause, cfg$status_resume, cfg$status_stop)
  for (i in seq_along(sts)) {
    r <- elab_ensure_status(cfg, sts[i], colors[i])
    note("status", sts[i], r$id, r$action)
  }

  for (cat_title in unique(c(cfg$protocol_category, sample_category, cfg$equipment_category,
                             cfg$labware_category, cfg$consumables_category))) {
    had <- elab_category_id(cfg, cat_title, create = FALSE)
    id <- if (is.na(had)) elab_category_id(cfg, cat_title) else had
    note("category", cat_title, id, if (is.na(had)) "created" else "exists")
  }

  had <- Filter(function(i) identical(i$category_title, cfg$equipment_category) &&
                  identical(i$title, cfg$equipment_title), elab_items(cfg))
  eq_id <- flex_equipment_item(cfg)
  note("equipment", cfg$equipment_title, eq_id, if (length(had)) "exists" else "created")

  if (practice) {
    dir <- tempfile("elmflex-practice-")
    dir.create(dir)
    file.copy(system.file("protocols", "sample_transfer.py", package = "elmflex"), dir)
    # The simulator has no protocol analysis, so the deck is filled in after
    # the first (practice) run, like for a protocol with a CSV parameter.
    done <- practice_sync(cfg, dir, eq_id)
    name <- source_protocol_name(file.path(dir, "sample_transfer.py"))
    prot <- Filter(function(i) identical(i$title, name), elab_items_in_category(cfg, cfg$protocol_category))
    if (length(prot)) {
      note("protocol", name, prot[[1]]$id, if (nrow(done)) "created" else "exists")
      tid <- protocol_template_id(cfg, prot[[1]]$id)
      if (!is.na(tid)) note("template", paste0("Flex: ", name), tid, if (nrow(done)) "created" else "exists")
      # An example plate layout students download from the practice
      # protocol and attach to their experiment.
      ups <- tryCatch(elab_uploads(cfg, "items", prot[[1]]$id, current = TRUE), error = function(e) list())
      lay <- Filter(function(u) identical(u$real_name, "practice_plate_layout.csv"), ups)
      if (length(lay)) {
        note("layout", "practice_plate_layout.csv", lay[[1]]$id, "exists")
      } else {
        elab_upload_to(cfg, "items", prot[[1]]$id, system.file("practice", "practice_plate_layout.csv", package = "elmflex"),
                       "Example plate layout: download it, attach it to your experiment, and set Ready for Flex")
        note("layout", "practice_plate_layout.csv", prot[[1]]$id, "created")
      }
    }

    existing <- Filter(function(i) identical(i$category_title, sample_category), elab_items(cfg))
    titles <- vapply(existing, function(i) i$title %||% "", "")
    wells <- plate_wells(n_practice + 2)
    samples <- c(sprintf("Practice sample %d", seq_len(n_practice)), "Practice sample FAIL", "Practice sample TOO MUCH")
    for (k in seq_along(samples)) {
      code <- sprintf("PRACTICE-%03d", k)
      hit <- existing[titles == samples[k]]
      if (length(hit)) {
        note("sample", samples[k], hit[[1]]$id, "exists")
        next
      }
      md <- set_extra_fields(NULL, list(
        Well = list(type = "text", value = wells[k]),
        "Volume (uL)" = list(type = "number", value = if (grepl("TOO MUCH", samples[k])) "500" else "20"),
        Barcode = list(type = "text", value = code)
      ))
      body <- if (grepl("FAIL", samples[k])) {
        "<p>Practice only. Linking this sample makes a practice run fail, so you can see what a failed run looks like.</p>"
      } else if (grepl("TOO MUCH", samples[k])) {
        "<p>Practice only. Its 500 uL does not fit in a 200 uL well, so the pre-run checks stop the run before it reaches the robot.</p>"
      } else {
        "<p>Practice only. Use it to rehearse a Flex run in practice mode.</p>"
      }
      id <- elab_create_item(cfg, sample_category, samples[k], list(body = body, metadata = md))
      note("sample", samples[k], id, "created")
    }

    cons_items <- Filter(function(i) identical(i$category_title, cfg$consumables_category), elab_items(cfg))
    have <- vapply(cons_items, function(i) i$title %||% "", "")
    for (cons in practice_consumables()) {
      hit <- which(have == cons$title)
      if (length(hit)) {
        note("consumable", cons$title, cons_items[[hit[1]]]$id, "exists")
        next
      }
      id <- elab_create_item(cfg, cfg$consumables_category, cons$title, list(
        body = "<p>Practice only. Practice runs count these down; real runs leave them alone.</p>",
        metadata = set_extra_fields(NULL, cons$fields)
      ))
      note("consumable", cons$title, id, "created")
    }
  }
  for (tid in templates_upgrade(cfg)) note("template", "Sample barcodes field and picker link added", tid, "updated")
  if (nzchar(cfg$picker_url %||% "")) {
    a <- elab_team_announcement(cfg, sprintf(
      "Flex sample picker (on the robot computer): %s . Or attach a plate layout, or scan barcodes into the Sample barcodes field.",
      cfg$picker_url), cfg$picker_url)
    note("announcement", "Sample picker link", NA, a)
  }
  print(log, row.names = FALSE)
  invisible(log)
}

practice_consumables <- function() {
  item <- function(title, load_name, stock, by, reorder) {
    list(title = title, fields = list(
      "Load name" = list(type = "text", value = load_name),
      "In stock" = list(type = "number", value = as.character(stock)),
      "Count by" = list(type = "select", options = list("tip", "labware"), value = by),
      "Reorder at" = list(type = "number", value = as.character(reorder))
    ))
  }
  list(
    item("Practice tips 200 uL", "opentrons_flex_96_tiprack_200ul", 960, "tip", 192),
    item("Practice 96-well plates", "nest_96_wellplate_200ul_flat", 20, "labware", 5)
  )
}

# protocol_sync() may look the protocol up on the robot; answer that from
# the simulator so setup never needs a robot.
practice_sync <- function(cfg, dir, eq_id) {
  cfg$flex_url <- sprintf("http://%s:31950", simulator_host)
  with_flex_simulator(protocol_sync(cfg, dir = dir, equipment_id = eq_id))
}

#' Add a line to the team announcement
#'
#' The team announcement shows at the top of eLabFTW for everyone in the
#' team. The line is added to what is already there, once: nothing changes
#' when the announcement already contains `key`.
#' @param cfg A [bridge_config()].
#' @param text Line to add.
#' @param key Text that shows the line is already there.
#' @return "created", "exists", or "skipped" (this eLabFTW's API has no
#'   team announcement, or refused the change; add it by hand in the Admin
#'   panel then).
#' @export
elab_team_announcement <- function(cfg, text, key = text) {
  team <- tryCatch(elab_json(elab_req(cfg, "teams", "current")), error = function(e) NULL)
  if (is.null(team) || !"announcement" %in% names(team)) {
    message("No team announcement in this eLabFTW's API; add the line by hand in the Admin panel: ", text)
    return("skipped")
  }
  old <- team$announcement %||% ""
  if (grepl(key, old, fixed = TRUE)) return("exists")
  new <- if (nzchar(trimws(old))) paste(old, text, sep = "\n") else text
  tryCatch({
    elab_patch(cfg, "teams", "current", fields = list(announcement = new))
    "created"
  }, error = function(e) {
    message("Team announcement not changed (", conditionMessage(e), "); add the line by hand in the Admin panel: ", text)
    "skipped"
  })
}

#' Find or create an experiment status
#'
#' eLabFTW 6.1.1 ignores the title when creating a status, so it is set
#' with a second call.
#' @param cfg A [bridge_config()].
#' @param title Status title.
#' @param color Hex colour without `#`.
#' @return `list(id, action)` with action "exists" or "created".
#' @export
elab_ensure_status <- function(cfg, title, color = "29AEB9") {
  sts <- elab_json(elab_req(cfg, "teams", "current", "experiments_status"))
  hit <- Filter(function(s) identical(s$title, title), sts)
  if (length(hit)) return(list(id = as.integer(hit[[1]]$id), action = "exists"))
  id <- location_id(elab_post_json(cfg, "teams", "current", "experiments_status",
                                   body = list(title = title, color = color)))
  elab_patch(cfg, "teams", "current", "experiments_status", id, fields = list(title = title))
  tryCatch(elab_patch(cfg, "teams", "current", "experiments_status", id, fields = list(color = color)),
           error = function(e) message("Status colour not set: ", conditionMessage(e)))
  list(id = id, action = "created")
}
