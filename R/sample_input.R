# Easier sample input. Instead of linking every sample by hand, a student
# can
#   * attach a plate layout spreadsheet (CSV, TSV or Excel) to the
#     experiment, or paste it into the body as a table: one row per sample
#     with its name, well and volume (and optionally its barcode). Samples
#     that don't exist yet are created; all are linked, and the layout's
#     wells and volumes are used for the run;
#   * scan or paste barcodes into the experiment's "Sample barcodes" field;
#     the matching samples are linked.
# The bridge does this when the experiment is set to Ready for Flex, just
# before the pre-run checks, which then check the result.

layout_names <- list(
  name = c("sample", "sample name", "name", "title", "sample id"),
  well = c("well", "position", "well position", "destination well", "well id"),
  volume = c("volume", "volume (ul)", "volume ul", "vol", "vol (ul)", "ul", "volume (ml)", "volume ml"),
  barcode = c("barcode", "sample barcode", "code")
)

# Micro signs (either code point) become "u", byte-wise so it works in any
# locale.
norm_header <- function(x) {
  x <- gsub("\xc2\xb5|\xce\xbc", "u", enc2utf8(as.character(x)), useBytes = TRUE)
  gsub("\\s+", " ", trimws(tolower(iconv(x, "UTF-8", "ASCII", sub = ""))))
}

#' Read a plate layout
#'
#' A plate layout has one row per sample and columns for the sample name
#' (`Sample`, `Name`, ...), its `Well`, and optionally `Volume (uL)` (or
#' `Volume (mL)`) and `Barcode`. Other columns are kept and go into the
#' sample sheet the protocol gets. Reads CSV, TSV and Excel files (Excel
#' needs the readxl package), and data frames.
#' @param x File path or data frame.
#' @return Data frame with `name`, `Well`, `Volume (uL)` (character),
#'   `Barcode` and any other columns.
#' @export
read_plate_layout <- function(x) {
  if (is.character(x)) {
    ext <- tolower(tools::file_ext(x))
    if (ext %in% c("xlsx", "xls")) {
      if (!requireNamespace("readxl", quietly = TRUE)) {
        stop("Install the 'readxl' package to read Excel plate layouts, or save the layout as CSV.", call. = FALSE)
      }
      x <- as.data.frame(readxl::read_excel(x, col_types = "text"), stringsAsFactors = FALSE)
    } else {
      raw <- readBin(x, "raw", file.size(x))
      # Excel's "CSV UTF-8" starts with a byte order mark.
      if (length(raw) >= 3 && identical(raw[1:3], as.raw(c(0xef, 0xbb, 0xbf)))) raw <- raw[-(1:3)]
      txt <- rawToChar(raw)
      Encoding(txt) <- "UTF-8"
      lines <- strsplit(txt, "\r?\n|\r")[[1]]
      sep <- if (ext == "tsv" || sum(grepl("\t", lines)) > sum(grepl(",", lines))) "\t" else
        if (sum(grepl(";", lines)) > sum(grepl(",", lines))) ";" else ","
      x <- utils::read.table(text = lines, sep = sep, header = TRUE, quote = "\"", colClasses = "character",
                             check.names = FALSE, comment.char = "", strip.white = TRUE, fill = TRUE,
                             blank.lines.skip = TRUE)
    }
  }
  x <- as.data.frame(x, stringsAsFactors = FALSE, check.names = FALSE)
  x[] <- lapply(x, function(v) trimws(as.character(v)))
  h <- norm_header(names(x))
  pick <- function(role) which(h %in% layout_names[[role]])[1]
  if (is.na(pick("well")) || is.na(pick("name")) && is.na(pick("barcode"))) {
    stop("A plate layout needs a Well column and a Sample (name) or Barcode column.", call. = FALSE)
  }
  out <- data.frame(
    name = if (!is.na(pick("name"))) x[[pick("name")]] else "",
    Well = normalise_well(x[[pick("well")]]),
    stringsAsFactors = FALSE
  )
  vcol <- pick("volume")
  out[["Volume (uL)"]] <- if (is.na(vcol)) "" else {
    v <- x[[vcol]]
    if (grepl("ml", h[vcol]) && !grepl("ul", h[vcol])) {
      n <- suppressWarnings(as.numeric(v))
      ifelse(is.na(n), v, format(n * 1000))
    } else v
  }
  out$Barcode <- if (!is.na(pick("barcode"))) x[[pick("barcode")]] else ""
  used <- stats::na.omit(c(pick("name"), pick("well"), vcol, pick("barcode")))
  for (j in setdiff(seq_along(x), used)) if (nzchar(names(x)[j])) out[[names(x)[j]]] <- x[[j]]
  out[is.na(out)] <- ""
  keep <- nzchar(out$name) | nzchar(out$Barcode) | nzchar(out$Well)
  out <- out[keep, , drop = FALSE]
  rownames(out) <- NULL
  out
}

# Plain tables in an eLabFTW body (eLabFTW strips attributes, and tables
# pasted from a spreadsheet arrive as <table><tr><td>...).
body_tables <- function(body) {
  tabs <- regmatches(body %||% "", gregexpr("(?is)<table\\b.*?</table>", body %||% "", perl = TRUE))[[1]]
  lapply(tabs, function(t) {
    rows <- regmatches(t, gregexpr("(?is)<tr\\b.*?</tr>", t, perl = TRUE))[[1]]
    cells <- lapply(rows, function(r) {
      c <- regmatches(r, gregexpr("(?is)<t[hd]\\b[^>]*>.*?</t[hd]>", r, perl = TRUE))[[1]]
      c <- gsub("(?is)<[^>]+>", " ", c, perl = TRUE)
      c <- gsub("&nbsp;", " ", c, fixed = TRUE)
      c <- gsub("&lt;", "<", gsub("&gt;", ">", gsub("&amp;", "&", c, fixed = TRUE), fixed = TRUE), fixed = TRUE)
      trimws(gsub("\\s+", " ", c))
    })
    cells <- Filter(length, cells)
    if (length(cells) < 2) return(NULL)
    n <- max(lengths(cells))
    m <- do.call(rbind, lapply(cells, function(r) c(r, rep("", n - length(r)))))
    df <- as.data.frame(m[-1, , drop = FALSE], stringsAsFactors = FALSE)
    names(df) <- m[1, ]
    df
  })
}

is_layout_header <- function(h) {
  h <- norm_header(h)
  any(h %in% layout_names$well) && any(h %in% c(layout_names$name, layout_names$barcode)) && !"elab_id" %in% h
}

#' Find a plate layout in an experiment
#'
#' Looks first for an attached spreadsheet (`.csv`, `.tsv`, `.txt`,
#' `.xlsx`, `.xls`; the newest one that reads as a layout, leaving out the
#' files the bridge itself attaches), then for a table in the body with a
#' Well column and a Sample or Barcode column.
#' @param cfg A [bridge_config()].
#' @param exp Experiment record.
#' @return A layout from [read_plate_layout()] with attribute `source`, or
#'   `NULL`.
#' @export
find_plate_layout <- function(cfg, exp) {
  ups <- tryCatch(elab_uploads(cfg, "experiments", exp$id, current = TRUE), error = function(e) list())
  ups <- Filter(function(u) grepl("\\.(csv|tsv|txt|xlsx|xls)$", u$real_name %||% "", ignore.case = TRUE) &&
                  !grepl("^(experiment_\\d+_|flex_run_|flex_errors_|plate_reader)", u$real_name %||% ""), ups)
  for (u in ups) {
    dir <- tempfile("layout-")
    dir.create(dir)
    path <- file.path(dir, basename(u$real_name))
    ok <- tryCatch({
      resp <- elab_req(cfg, "experiments", exp$id, "uploads", u$id) |>
        httr2::req_url_query(format = "binary") |>
        httr2::req_perform()
      writeBin(httr2::resp_body_raw(resp), path)
      TRUE
    }, error = function(e) FALSE)
    if (!ok) next
    lay <- tryCatch(read_plate_layout(path), error = function(e) NULL)
    if (!is.null(lay) && nrow(lay)) {
      attr(lay, "source") <- paste("attached file", u$real_name)
      return(lay)
    }
  }
  for (t in body_tables(exp$body)) {
    if (is.null(t) || !is_layout_header(names(t))) next
    lay <- tryCatch(read_plate_layout(t), error = function(e) NULL)
    if (!is.null(lay) && nrow(lay)) {
      attr(lay, "source") <- "table in the experiment"
      return(lay)
    }
  }
  NULL
}

#' Barcodes scanned or pasted into an experiment
#' @param cfg A [bridge_config()].
#' @param exp Experiment record.
#' @return Character vector of codes (commas, semicolons, spaces and new
#'   lines all separate codes).
#' @export
experiment_barcodes <- function(cfg, exp) {
  v <- extra_fields(exp$metadata)[[cfg$barcodes_field %||% "Sample barcodes"]]
  if (is.null(v) || is.na(v)) return(character())
  codes <- trimws(strsplit(paste(unlist(v), collapse = ","), "[,;\\s]+", perl = TRUE)[[1]])
  unique(codes[nzchar(codes)])
}

#' Link samples from a plate layout and a barcode list
#'
#' Called by the bridge before the pre-run checks. Barcodes in the
#' experiment's `cfg$barcodes_field` are looked up with
#' [elab_find_by_barcode()] and linked. Each plate layout row is matched to
#' a sample by its barcode, else by its exact title; a sample that doesn't
#' exist is created in `cfg$sample_category` (with its barcode, if given).
#' @param cfg A [bridge_config()].
#' @param exp Experiment record.
#' @return A list: `layout` (or `NULL`), `checks` (rows for the pre-run
#'   checks table), `linked` and `created` (item ids), and `changed`
#'   (whether anything was linked, so the experiment must be read again).
#' @export
sample_input <- function(cfg, exp) {
  checks <- no_checks()
  linked <- integer()
  created <- integer()
  have <- elab_linked_item_ids(exp)
  link <- function(id) {
    if (!id %in% c(have, linked)) {
      elab_link_item(cfg, "experiments", exp$id, id)
      linked <<- c(linked, id)
    }
  }

  codes <- experiment_barcodes(cfg, exp)
  if (length(codes)) {
    ids <- elab_find_by_barcode(cfg, codes)
    for (id in stats::na.omit(ids)) link(id)
    miss <- names(ids)[is.na(ids)]
    checks <- rbind(checks, if (length(miss)) {
      check_row("Sample barcodes", "problem", sprintf("No sample has the barcode %s. Check the code, or add the sample to eLabFTW.", few(miss)))
    } else {
      check_row("Sample barcodes", "ok", sprintf("%d scanned samples linked.", length(ids)))
    })
  }

  layout <- tryCatch(find_plate_layout(cfg, exp), error = function(e) {
    checks <<- rbind(checks, check_row("Plate layout", "problem", conditionMessage(e)))
    NULL
  })
  if (!is.null(layout)) {
    items <- NULL
    ids <- integer(nrow(layout))
    unknown <- character()
    for (i in seq_len(nrow(layout))) {
      r <- layout[i, ]
      id <- NA_integer_
      if (nzchar(r$Barcode)) id <- unname(elab_find_by_barcode(cfg, r$Barcode))
      if (is.na(id) && nzchar(r$name)) {
        if (is.null(items)) {
          items <- Filter(function(it) !identical(it$category_title, cfg$protocol_category) &&
                            !identical(it$category_title, cfg$equipment_category), elab_items(cfg))
        }
        hit <- Filter(function(it) identical(it$title, r$name), items)
        if (length(hit)) id <- as.integer(hit[[1]]$id)
      }
      if (is.na(id) && nzchar(r$name)) {
        fields <- if (nzchar(r$Barcode)) list(Barcode = list(type = "text", value = r$Barcode)) else list()
        id <- elab_create_item(cfg, cfg$sample_category %||% "Sample", r$name, list(
          body = sprintf("<p>Created by the Flex bridge from the plate layout of experiment %s.</p>", exp$id),
          metadata = set_extra_fields(NULL, fields)
        ))
        created <- c(created, id)
        items <- c(items, list(list(id = id, title = r$name)))
      }
      if (is.na(id)) {
        unknown <- c(unknown, r$Barcode)
        next
      }
      ids[i] <- id
      link(id)
    }
    layout$elab_id <- ids
    layout <- layout[!is.na(layout$elab_id) & layout$elab_id > 0, , drop = FALSE]
    if (length(unknown)) {
      checks <- rbind(checks, check_row("Plate layout", "problem", sprintf(
        "No sample has the barcode %s, and the row has no sample name to create it with.", few(unknown))))
    }
    checks <- rbind(checks, check_row("Plate layout", "ok", sprintf(
      "%d samples from the %s%s.", nrow(layout), attr(layout, "source") %||% "plate layout",
      if (length(created)) sprintf("; %d new sample%s created", length(created), if (length(created) == 1) "" else "s") else "")))
  }
  list(layout = layout, checks = checks, linked = linked, created = created,
       changed = length(linked) > 0)
}

# Put the layout's wells and volumes into the sample sheet, and flag
# linked samples the layout leaves out.
apply_layout <- function(samples, layout) {
  if (is.null(layout) || !nrow(layout)) return(samples)
  auto <- attr(samples, "auto_wells")
  extra <- setdiff(names(layout), c("name", "Well", "Volume (uL)", "Barcode", "elab_id"))
  for (i in seq_len(nrow(samples))) {
    k <- match(samples$elab_id[i], layout$elab_id)
    if (is.na(k)) next
    auto <- setdiff(auto, samples$Well[i])
    if (nzchar(layout$Well[k])) samples$Well[i] <- layout$Well[k]
    if (nzchar(layout[["Volume (uL)"]][k])) samples[["Volume (uL)"]][i] <- layout[["Volume (uL)"]][k]
    for (cl in extra) {
      if (!cl %in% names(samples)) samples[[cl]] <- NA_character_
      samples[[cl]][i] <- layout[[cl]][k]
    }
  }
  if ("Volume (uL)" %in% names(samples)) samples[["Volume (uL)"]][is.na(samples[["Volume (uL)"]])] <- ""
  # Samples left out of the layout that got a free well before the layout
  # was applied may now sit in a layout well: move them on.
  out <- !samples$elab_id %in% layout$elab_id
  moved <- out & samples$Well %in% auto
  if (any(moved)) {
    free <- setdiff(plate_wells(96), samples$Well[!moved])
    auto <- setdiff(auto, samples$Well[moved])
    samples$Well[moved] <- free[seq_len(sum(moved))]
    auto <- c(auto, samples$Well[moved])
  }
  attr(samples, "auto_wells") <- auto
  attr(samples, "not_in_layout") <- samples$name[out]
  samples
}

# What the plate layout and barcode list did, for the experiment body.
sample_input_html <- function(inp) {
  if (is.null(inp) || (!length(inp$linked) && !length(inp$created) && is.null(inp$layout))) return("")
  bits <- c(
    if (!is.null(inp$layout)) sprintf("Plate layout read from the %s.", attr(inp$layout, "source") %||% "experiment"),
    if (length(inp$linked)) sprintf("%d sample%s linked from the plate layout or barcode list.",
                                    length(inp$linked), if (length(inp$linked) == 1) "" else "s"),
    if (length(inp$created)) sprintf("New sample%s created in eLabFTW: item%s %s.",
                                     if (length(inp$created) == 1) "" else "s", if (length(inp$created) == 1) "" else "s",
                                     paste(inp$created, collapse = ", "))
  )
  log_line(paste(bits, collapse = " "))
}
