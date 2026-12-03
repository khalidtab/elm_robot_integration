# Plate reader results: read a reader export (a plate-shaped grid or a
# well-per-row table), match wells to the experiment's samples, and write
# each sample's values back to its eLabFTW Resource and to the experiment.

# "A01" -> "A1"
normalise_well <- function(x) sub("^([A-Pa-p])0*(\\d+)$", "\\U\\1\\E\\2", trimws(x), perl = TRUE)

#' Read a plate reader export
#'
#' Understands two layouts, with comma, semicolon or tab separators:
#' * plate grids: rows starting with a row letter (A to H, or A to P)
#'   followed by one number per column, under a header row of column
#'   numbers. Several grids in one file (e.g. two wavelengths) are read as
#'   separate measures, named by the nearest line of text above each grid;
#' * tables with a well column (`Well`, `Well position`, ...) and one column
#'   per measure.
#' @param path File path.
#' @return Data frame `Well`, `Measure`, `Value` (numeric).
#' @export
read_plate_file <- function(path) {
  lines <- sub("^\ufeff", "", readLines(path, warn = FALSE, encoding = "UTF-8"))
  counts <- vapply(c(",", ";", "\t"), function(s) sum(lengths(regmatches(lines, gregexpr(s, lines, fixed = TRUE)))), numeric(1))
  sep <- names(which.max(counts))
  cells <- lapply(strsplit(lines, sep, fixed = TRUE), function(x) gsub("^\"|\"$", "", trimws(x)))
  num <- function(x) suppressWarnings(as.numeric(sub(",", ".", x, fixed = TRUE)))
  is_row <- vapply(cells, function(x) {
    length(x) >= 2 && grepl("^[A-Pa-p]$", x[1]) && any(!is.na(num(x[-1])))
  }, logical(1))
  out <- data.frame(Well = character(), Measure = character(), Value = numeric(), stringsAsFactors = FALSE)
  if (any(is_row)) {
    starts <- which(is_row & !c(FALSE, utils::head(is_row, -1)))
    used <- character()
    for (s in starts) {
      e <- s
      while (e < length(is_row) && is_row[e + 1]) e <- e + 1
      cols <- NULL
      label <- NULL
      for (k in rev(seq_len(s - 1))) {
        x <- cells[[k]]
        x <- x[nzchar(x)]
        if (!length(x)) next
        if (is.null(cols) && all(!is.na(num(x))) && length(x) >= 2) {
          cols <- as.integer(num(x))
          next
        }
        if (k < s - 3) break
        label <- paste(x, collapse = " ")
        break
      }
      label <- label %||% "Value"
      if (label %in% used) label <- paste(label, sum(used == label) + 1)
      used <- c(used, label)
      for (i in s:e) {
        x <- cells[[i]]
        vals <- num(x[-1])
        cn <- if (!is.null(cols) && length(cols) >= length(vals)) cols[seq_along(vals)] else seq_along(vals)
        keep <- !is.na(vals)
        if (any(keep)) {
          out <- rbind(out, data.frame(Well = paste0(toupper(x[1]), cn[keep]), Measure = label, Value = vals[keep],
                                       stringsAsFactors = FALSE))
        }
      }
    }
    return(out)
  }
  head_at <- which(vapply(cells, function(x) any(grepl("^well( ?(id|name|position))?$", x, ignore.case = TRUE)), logical(1)))[1]
  if (is.na(head_at)) stop("No plate grid or Well column found in ", basename(path), call. = FALSE)
  head <- cells[[head_at]]
  wcol <- grep("^well( ?(id|name|position))?$", head, ignore.case = TRUE)[1]
  body <- Filter(function(x) length(x) >= wcol && grepl("^[A-Pa-p]\\d{1,2}$", x[wcol]), cells[-seq_len(head_at)])
  for (j in setdiff(seq_along(head), wcol)) {
    vals <- num(vapply(body, function(x) if (length(x) >= j) x[j] else NA_character_, ""))
    if (!length(vals) || all(is.na(vals))) next
    keep <- !is.na(vals)
    out <- rbind(out, data.frame(Well = normalise_well(vapply(body, `[`, "", wcol))[keep],
                                 Measure = head[j], Value = vals[keep], stringsAsFactors = FALSE))
  }
  out
}

sample_sheet_of <- function(cfg, exp_id) {
  dir <- tempfile("sheet-")
  dir.create(dir)
  path <- elab_download_experiment_file(cfg, exp_id, sprintf("^experiment_%s_samples\\.csv$", exp_id), dir)
  if (is.null(path)) stop("Experiment ", exp_id, " has no sample sheet attached.", call. = FALSE)
  utils::read.csv(text = readLines(path, warn = FALSE), check.names = FALSE, stringsAsFactors = FALSE, colClasses = "character")
}

#' Write plate reader results back to an experiment and its samples
#'
#' Each sample is found in the reader file by its well: the sample sheet's
#' `Destination well` column when there is one, else `Well`. Each sample
#' Resource gets the values as extra fields (group "Latest Flex results")
#' and a line in its body. The experiment gets a results table and the
#' file; if it is already locked, a new results experiment linked to it
#' gets them instead.
#'
#' @param cfg A [bridge_config()].
#' @param exp_id Experiment id.
#' @param path Reader export, see [read_plate_file()].
#' @param samples Sample sheet (`elab_id`, `name`, `Well`); default: the one
#'   the bridge attached to the experiment.
#' @param attach Attach the file to the experiment. The bridge passes
#'   `FALSE` for a robot output file it has already attached.
#' @return Data frame of results per sample, invisibly.
#' @export
results_import <- function(cfg, exp_id, path, samples = NULL, attach = TRUE) {
  data <- read_plate_file(path)
  if (!nrow(data)) stop("No values found in ", basename(path), call. = FALSE)
  samples <- samples %||% sample_sheet_of(cfg, exp_id)
  wcol <- intersect(c("Destination well", "Dest well", "Destination"), names(samples))[1] %|NA|% "Well"
  sm <- data.frame(elab_id = as.integer(samples$elab_id), Sample = samples$name,
                   Well = normalise_well(samples[[wcol]]), stringsAsFactors = FALSE)
  long <- merge(sm, data, by = "Well")
  if (!nrow(long)) stop("None of the sample wells are in ", basename(path), call. = FALSE)
  wide <- stats::reshape(long, idvar = c("elab_id", "Sample", "Well"), timevar = "Measure", direction = "wide")
  names(wide) <- sub("^Value\\.", "", names(wide))
  wide <- wide[order(match(wide$elab_id, sm$elab_id)), , drop = FALSE]
  rownames(wide) <- NULL
  measures <- unique(long$Measure)

  exp <- elab_experiment(cfg, exp_id)
  when <- format(Sys.time(), "%Y-%m-%d %H:%M")
  notes <- character()
  for (i in seq_len(nrow(wide))) {
    r <- wide[i, ]
    vals <- vapply(measures, function(m) format(r[[m]]), "")
    tryCatch({
      it <- elab_item(cfg, r$elab_id)
      fields <- lapply(vals, function(v) list(type = "number", value = v))
      fields[["Results from"]] <- list(type = "text", value = sprintf("Experiment %s (%s)", exp_id, when))
      line <- log_line(sprintf("Experiment %s (%s), well %s: %s.", exp_id, exp$title %||% "", r$Well,
                               paste(sprintf("%s = %s", measures, vals), collapse = ", ")))
      elab_patch_item(cfg, r$elab_id, list(
        metadata = set_extra_fields(it$metadata, fields, group = "Latest Flex results"),
        body = paste0(it$body %||% "", line)
      ))
    }, error = function(e) notes <<- c(notes, sprintf("Sample %s not updated: %s", r$elab_id, conditionMessage(e))))
  }

  table <- wide
  for (m in measures) table[[m]] <- format(table[[m]])
  html <- paste0("<h3>Plate reader results</h3><p>From ", html_escape(basename(path)), ", imported ", when,
                 ". Each sample's values are also in its Resource.</p>", html_table(table),
                 paste(vapply(notes, log_line, ""), collapse = ""))
  target <- exp_id
  if (elab_is_locked(exp)) {
    # Locked results experiments can't be deleted, so never make a second
    # one for the same file.
    done <- existing_results_experiment(cfg, exp, basename(path))
    if (!is.na(done)) {
      message(sprintf("[%s] experiment %s: %s was already imported into experiment %s; skipped.",
                      format(Sys.time()), exp_id, basename(path), done))
      attr(wide, "experiment") <- done
      return(invisible(wide))
    }
    target <- results_experiment(cfg, exp, html)
  } else {
    elab_append_body(cfg, exp_id, html)
  }
  # A robot output file is already attached to the run's experiment.
  if (attach || !identical(target, exp_id)) elab_upload(cfg, target, path, "Plate reader results")
  if (!identical(target, exp_id)) finalize_experiment(cfg, target)
  message(sprintf("[%s] experiment %s: results for %d samples imported from %s%s", format(Sys.time()), exp_id, nrow(wide),
                  basename(path), if (!identical(target, exp_id)) sprintf(" (into linked experiment %s)", target) else ""))
  attr(wide, "experiment") <- target
  invisible(wide)
}

results_title <- function(exp) sprintf("Results: %s", exp$title %||% paste("experiment", exp$id))

# A results experiment already made for this experiment from this file.
existing_results_experiment <- function(cfg, exp, file_name) {
  title <- results_title(exp)
  hits <- Filter(function(e) identical(e$title, title),
                 tryCatch(elab_req(cfg, "experiments") |> httr2::req_url_query(limit = 200) |> elab_json(),
                          error = function(e) list()))
  for (h in hits) {
    full <- tryCatch(elab_experiment(cfg, h$id), error = function(e) NULL)
    if (grepl(paste0("From ", html_escape(file_name), ","), full$body %||% "", fixed = TRUE)) return(as.integer(h$id))
  }
  NA_integer_
}

# A locked experiment can't take the results, so they get their own
# experiment, linked to it.
results_experiment <- function(cfg, exp, html) {
  resp <- elab_post_json(cfg, "experiments")
  id <- location_id(resp)
  elab_patch(cfg, "experiments", id, fields = list(
    title = results_title(exp),
    body = paste0("<p>Plate reader results for experiment ", exp$id, ", which was already locked.</p>", html)
  ))
  tryCatch(elab_link_experiment(cfg, id, exp$id), error = function(e) message("Results experiment not linked: ", conditionMessage(e)))
  tryCatch(elab_comment(cfg, exp$id, sprintf("Flex: plate reader results are in experiment %s.", id)),
           error = function(e) NULL)
  id
}

#' Pick up plate reader exports from a folder
#'
#' Every new file in `cfg$results_dir` is matched to an experiment, by
#' `experiment_123` / `exp123` in its name, or else by a plate barcode in
#' its name that matches an experiment's `Plate barcode` field, and
#' imported with [results_import()]. Each file is imported once: it is
#' then moved into an `imported` subfolder (and remembered in the state).
#' @param cfg A [bridge_config()].
#' @param state Bridge state.
#' @return Updated state.
#' @export
results_watch <- function(cfg, state = list()) {
  dir <- path.expand(cfg$results_dir %||% "")
  if (!nzchar(dir) || !dir.exists(dir)) return(state)
  seen <- state$.meta$results_seen %||% character()
  files <- list.files(dir, pattern = "\\.(csv|txt|tsv)$", full.names = TRUE, ignore.case = TRUE)
  for (f in files) {
    md5 <- unname(tools::md5sum(f))
    if (md5 %in% seen) next
    exp_id <- results_match(cfg, f)
    if (is.na(exp_id)) {
      message(sprintf("[%s] results file %s: no matching experiment (put experiment_<id> or the plate barcode in its name).",
                      format(Sys.time()), basename(f)))
      seen <- c(seen, md5)
      next
    }
    ok <- tryCatch({
      results_import(cfg, exp_id, f)
      TRUE
    }, error = function(e) {
      message(sprintf("[%s] results file %s: %s", format(Sys.time()), basename(f), conditionMessage(e)))
      FALSE
    })
    if (ok) {
      seen <- c(seen, md5)
      done_dir <- file.path(dir, "imported")
      dir.create(done_dir, showWarnings = FALSE)
      to <- file.path(done_dir, basename(f))
      if (file.exists(to)) to <- file.path(done_dir, paste0(format(Sys.time(), "%Y%m%d-%H%M%S_"), basename(f)))
      if (!file.rename(f, to)) message(sprintf("[%s] results file %s imported but not moved.", format(Sys.time()), basename(f)))
    }
  }
  state$.meta$results_seen <- seen
  state
}

results_match <- function(cfg, file) {
  name <- basename(file)
  m <- regmatches(name, regexec("(?i)(?:experiment|exp)[ _-]*(\\d+)", name, perl = TRUE))[[1]]
  if (length(m) == 2) return(as.integer(m[2]))
  tokens <- unique(strsplit(tools::file_path_sans_ext(name), "[^A-Za-z0-9-]+")[[1]])
  for (tk in utils::head(tokens[nchar(tokens) >= 4], 6)) {
    # Extra-field search on experiments, checked on eLabFTW 6.1.1.
    found <- tryCatch(elab_req(cfg, "experiments") |>
                        httr2::req_url_query(extended = extrafield_query(cfg$plate_barcode_field, tk)) |>
                        elab_json(), error = function(e) list())
    if (length(found)) return(as.integer(found[[1]]$id))
  }
  NA_integer_
}

#' A practice plate reader export
#'
#' Writes a made-up absorbance file for an experiment's samples, named so
#' the bridge's results folder picks it up, to rehearse [results_watch()].
#' @param cfg A [bridge_config()].
#' @param exp_id Experiment id.
#' @param dir Folder to write into (default: `cfg$results_dir`).
#' @return The file path.
#' @export
practice_results_file <- function(cfg, exp_id, dir = cfg$results_dir) {
  if (!nzchar(dir %||% "")) dir <- tempdir()
  dir.create(path.expand(dir), showWarnings = FALSE, recursive = TRUE)
  samples <- sample_sheet_of(cfg, exp_id)
  path <- file.path(path.expand(dir), sprintf("experiment_%s_plate_reader.csv", exp_id))
  writeLines(plate_grid_csv(normalise_well(samples$Well), seed = exp_id), path)
  path
}

# A 96-well grid with made-up absorbance values in the given wells.
plate_grid_csv <- function(wells, seed = 1, label = "Absorbance 450 nm") {
  set.seed(as.integer(seed) %% 100000L)
  vals <- stats::setNames(round(stats::runif(length(wells), 0.05, 2), 3), wells)
  rows <- vapply(LETTERS[1:8], function(r) {
    paste(c(r, vapply(1:12, function(cl) {
      v <- vals[paste0(r, cl)]
      if (is.na(v)) "" else format(v)
    }, "")), collapse = ",")
  }, "")
  c(label, paste(c("", 1:12), collapse = ","), rows)
}
