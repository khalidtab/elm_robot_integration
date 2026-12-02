# Deck setup sheet: before the student presses Play, the experiment gets a
# slot-by-slot list of what goes where on the deck and a plate map of the
# samples, in the body and as a printable HTML attachment.

#' What goes on the deck
#'
#' @param analysis A robot analysis or run record (with `labware`,
#'   `modules`, `pipettes`), or `NULL`.
#' @param source Protocol source lines, used when there is no analysis
#'   (load_labware and load_instrument calls are read from the code).
#' @return A list with data frames `labware` (`Slot`, `Labware`, `Label`,
#'   `Module`) and `pipettes` (`Mount`, `Pipette`), and `from` ("robot
#'   analysis" or "protocol code").
#' @export
deck_layout <- function(analysis = NULL, source = NULL) {
  if (!is.null(analysis) && length(analysis[["labware"]])) {
    lw <- deck_labware(analysis)
    mods <- analysis$modules %||% list()
    mod_of <- list()
    for (m in mods) mod_of[[m$id %||% ""]] <- m$model %||% ""
    from <- "robot analysis"
  } else if (!is.null(source)) {
    d <- sim_deck(source)
    lw <- d$labware
    analysis <- list(pipettes = d$pipettes)
    mods <- list()
    mod_of <- list()
    from <- "protocol code"
  } else {
    return(list(labware = rows_df(list(), c("Slot", "Labware", "Label", "Module")),
                pipettes = rows_df(list(), c("Mount", "Pipette")), from = "nothing"))
  }
  lw <- Filter(function(l) !grepl("trash", l$loadName %||% ""), lw)
  rows <- lapply(lw, function(l) c(
    Slot = location_slot(l$location, lw, mods),
    Labware = l$loadName %||% "",
    Label = if (!identical(l$displayName, l$loadName)) l$displayName %||% "" else "",
    Module = if (!is.null(l$location$moduleId)) mod_of[[l$location$moduleId]] %||% "" else ""
  ))
  labware <- rows_df(rows, c("Slot", "Labware", "Label", "Module"))
  labware <- labware[order(labware$Slot), , drop = FALSE]
  rownames(labware) <- NULL
  pipettes <- rows_df(lapply(analysis$pipettes %||% list(), function(p) c(Mount = p$mount %||% "", Pipette = p$pipetteName %||% "")),
                      c("Mount", "Pipette"))
  list(labware = labware, pipettes = pipettes, from = from)
}

flex_slots <- function() list(rows = LETTERS[1:4], cols = 1:4)

# Deck grid cells: "Label (load name)" per slot.
deck_cells <- function(layout) {
  cells <- list()
  for (i in seq_len(nrow(layout$labware))) {
    r <- layout$labware[i, ]
    txt <- if (nzchar(r$Label)) sprintf("%s (%s)", r$Label, r$Labware) else r$Labware
    if (nzchar(r$Module)) txt <- paste0(txt, " on ", r$Module)
    cells[[r$Slot]] <- c(cells[[r$Slot]], txt)
  }
  cells
}

deck_grid_html <- function(layout) {
  cells <- deck_cells(layout)
  s <- flex_slots()
  head <- paste0("<tr><th></th>", paste0("<th>", s$cols, "</th>", collapse = ""), "</tr>")
  rows <- vapply(s$rows, function(r) {
    paste0("<tr><th>", r, "</th>", paste0(vapply(s$cols, function(cl) {
      slot <- paste0(r, cl)
      txt <- cells[[slot]]
      paste0("<td>", if (length(txt)) html_escape(paste(txt, collapse = " / ")) else "", "</td>")
    }, ""), collapse = ""), "</tr>")
  }, "")
  paste0("<table>", head, paste(rows, collapse = ""), "</table>")
}

plate_map_html <- function(samples, max_chars = 14) {
  ok <- grepl("^[A-H]([1-9]|1[0-2])$", samples$Well)
  if (!any(ok)) return("")
  name_of <- stats::setNames(samples$name, samples$Well)
  head <- paste0("<tr><th></th>", paste0("<th>", 1:12, "</th>", collapse = ""), "</tr>")
  rows <- vapply(LETTERS[1:8], function(r) {
    paste0("<tr><th>", r, "</th>", paste0(vapply(1:12, function(cl) {
      n <- name_of[paste0(r, cl)]
      if (is.na(n)) return("<td></td>")
      n <- if (nchar(n) > max_chars) paste0(substr(n, 1, max_chars - 1), "\u2026") else n
      paste0("<td>", html_escape(n), "</td>")
    }, ""), collapse = ""), "</tr>")
  }, "")
  paste0("<table>", head, paste(rows, collapse = ""), "</table>")
}

#' Deck setup sheet
#'
#' `deck_sheet_html()` is the part written into the experiment;
#' `deck_sheet_file()` writes a printable page (open it and print it, or
#' check it on screen) with the deck grid, the labware list, the plate map
#' and a checklist.
#' @param layout From [deck_layout()].
#' @param samples Sample sheet.
#' @param exp Experiment record (title, id, owner).
#' @param protocol Protocol name.
#' @param path File to write.
#' @export
deck_sheet_html <- function(layout, samples) {
  paste0(
    "<h3>Deck setup</h3>",
    "<p>Check the deck against this before you press Play (from the ", layout$from, ").</p>",
    deck_grid_html(layout),
    if (nrow(layout$labware)) html_table(layout$labware),
    if (nrow(layout$pipettes)) paste0("<p>Pipettes: ", html_escape(paste(sprintf("%s (%s)", layout$pipettes$Pipette, layout$pipettes$Mount), collapse = ", ")), "</p>"),
    "<h3>Plate map</h3>", plate_map_html(samples)
  )
}

#' @rdname deck_sheet_html
#' @export
deck_sheet_file <- function(layout, samples, exp, protocol, path) {
  css <- paste(
    "body{font-family:-apple-system,Helvetica,Arial,sans-serif;margin:16px;color:#191919;background:#fff}",
    "h1{font-size:20px;margin:0 0 4px}h2{font-size:16px;margin:18px 0 6px}",
    "p{margin:4px 0;font-size:13px}table{border-collapse:collapse;width:100%;table-layout:fixed;font-size:11px}",
    "th,td{border:1px solid #999;padding:4px;vertical-align:top;word-wrap:break-word}",
    "th{background:#eee;width:auto}.deck td{height:64px;font-size:12px}.map td{height:30px}",
    ".list td,.list th{font-size:12px}ul.check{list-style:none;padding:0}ul.check li{font-size:13px;margin:4px 0}",
    "ul.check li:before{content:'\\2610  ';font-size:16px}@media print{body{margin:0}h2{break-after:avoid}}"
  )
  tbl <- function(html, cls) sub("<table>", sprintf("<table class=\"%s\">", cls), html, fixed = TRUE)
  checklist <- c(
    "Every labware item is in the slot shown, A1 corner at the back left.",
    "Tip racks are full and their lids are off.",
    "Samples are in the wells shown on the plate map.",
    "The trash is empty and the deck is clear of anything else.",
    "The front door is closed."
  )
  html <- paste0(
    "<!doctype html><html><head><meta charset=\"utf-8\"><title>Deck setup: experiment ", html_escape(exp$id), "</title>",
    "<style>", css, "</style></head><body>",
    "<h1>Deck setup: ", html_escape(exp$title %||% ""), "</h1>",
    "<p>Experiment ", html_escape(exp$id), if (!is.null(exp$fullname)) paste0(" by ", html_escape(exp$fullname)),
    ". Protocol: ", html_escape(protocol), ". Printed ", format(Sys.time(), "%Y-%m-%d %H:%M"), ".</p>",
    "<h2>Deck (seen from the front)</h2>", tbl(deck_grid_html(layout), "deck"),
    "<p>Column 4 is the staging area. Read from the ", layout$from, ".</p>",
    if (nrow(layout$labware)) paste0("<h2>Labware by slot</h2>", tbl(html_table(layout$labware), "list")),
    if (nrow(layout$pipettes)) paste0("<h2>Pipettes</h2>", tbl(html_table(layout$pipettes), "list")),
    "<h2>Plate map (", nrow(samples), " samples)</h2>", tbl(plate_map_html(samples, 18), "map"),
    "<h2>Before you press Play</h2><ul class=\"check\">", paste0("<li>", checklist, "</li>", collapse = ""), "</ul>",
    "</body></html>"
  )
  writeLines(html, path, useBytes = TRUE)
  invisible(path)
}
