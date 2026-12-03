# Class report: who ran what, how it went and what it used, for a class or
# a week. For grading and lab records.

#' Class report of Flex runs
#'
#' A printable HTML page (and a PDF when the pagedown package and Chrome
#' are available) with, for the chosen period: totals, a table per
#' student (runs, succeeded, failed, stopped, robot time, tips), a table
#' per protocol, consumables used, and every run with its date, student,
#' experiment, protocol, outcome, run time and samples. Built from the run
#' log, like the dashboard ([run_dashboard()]).
#'
#' @param cfg A [bridge_config()].
#' @param from,to First and last day (dates or "YYYY-MM-DD"). Default: the
#'   last 7 days.
#' @param students Only these students (eLabFTW full names), e.g. a class
#'   list. `NULL` for everyone.
#' @param title Report title, e.g. "BIOL 301, week 3".
#' @param practice Include practice runs. Default: only in practice mode.
#' @param runs Runs to report on; default [runs_log()] (use
#'   [runs_from_elab()] for runs from before the log or another computer).
#' @param file Where to write the HTML. Default: a file in `cfg$report_dir`
#'   named after the period.
#' @param pdf Also write a PDF next to it (needs pagedown and Chrome).
#' @return Path of the HTML file (with attribute `pdf` when one was
#'   written), invisibly.
#' @export
class_report <- function(cfg, from = Sys.Date() - 6, to = Sys.Date(), students = NULL, title = NULL,
                         practice = is_simulated(cfg), runs = runs_log(cfg), file = NULL, pdf = FALSE) {
  from <- as.Date(from)
  to <- as.Date(to)
  day <- as.Date(format(runs$started, "%Y-%m-%d"))
  keep <- !is.na(day) & day >= from & day <= to
  if (!practice) keep <- keep & !runs$practice
  if (!is.null(students)) keep <- keep & runs$owner %in% students
  d <- runs[keep, , drop = FALSE]
  d <- d[order(d$started), , drop = FALSE]
  period <- if (from == to) format(from) else paste(format(from), "to", format(to))
  title <- title %||% paste("Opentrons Flex runs,", period)

  if (is.null(file)) {
    dir <- cfg$report_dir %||% "."
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    file <- file.path(dir, sprintf("flex_report_%s_to_%s.html", from, to))
  }
  writeLines(class_report_html(d, title, period, students, practice), file, useBytes = TRUE)
  if (isTRUE(pdf)) {
    out <- sub("\\.html$", ".pdf", file)
    ok <- requireNamespace("pagedown", quietly = TRUE) &&
      !inherits(try(pagedown::chrome_print(file, output = out, verbose = 0), silent = TRUE), "try-error")
    if (ok) attr(file, "pdf") <- out else message("No PDF written (needs the pagedown package and Chrome); print the HTML to PDF instead.")
  }
  invisible(file)
}

class_report_html <- function(d, title, period, students, practice) {
  n <- nrow(d)
  ended <- d$outcome %in% c("succeeded", "failed")
  tiles <- c(
    Runs = n,
    Students = length(unique(d$owner)),
    Succeeded = sum(d$outcome == "succeeded"),
    `Failure rate` = if (any(ended)) sprintf("%.0f%%", 100 * mean(d$outcome[ended] == "failed")) else "-",
    `Robot time` = sprintf("%.1f h", sum(d$minutes, na.rm = TRUE) / 60),
    Tips = sum(d$tips, na.rm = TRUE)
  )
  per <- function(by) {
    s <- runs_summary(d, by)
    if (!nrow(s)) return(s)
    s$failure_rate <- ifelse(is.na(s$failure_rate), "-", paste0(s$failure_rate, "%"))
    s$stop_rate <- NULL
    names(s) <- c(tools::toTitleCase(by), "Runs", "Succeeded", "Failed", "Stopped", "Failure rate", "Robot hours", "Tips")
    s
  }
  by_student <- per("owner")
  if (!is.null(students)) {
    none <- setdiff(students, d$owner)
    if (length(none)) {
      extra <- as.data.frame(stats::setNames(rep(list(0), ncol(by_student)), names(by_student)), check.names = FALSE)
      extra <- extra[rep(1, length(none)), , drop = FALSE]
      extra$Owner <- none
      extra[["Failure rate"]] <- "-"
      by_student <- rbind(by_student, extra)
    }
  }
  names(by_student)[1] <- "Student"
  cons <- consumables_total(d$consumables)
  runs_tab <- data.frame(
    Started = format(d$started, "%Y-%m-%d %H:%M"),
    Student = d$owner,
    Experiment = sprintf("%s: %s", d$experiment, d$title),
    Protocol = d$protocol,
    Outcome = d$outcome,
    `Run time (min)` = ifelse(is.na(d$minutes), "", format(d$minutes)),
    Samples = ifelse(is.na(d$samples), "", format(d$samples)),
    Notes = trimws(paste(ifelse(nzchar(d$errors %||% ""), d$errors, ""),
                         ifelse(nzchar(d$controls %||% ""), paste0("(", d$controls, ")"), ""))),
    check.names = FALSE, stringsAsFactors = FALSE
  )
  css <- paste(
    "body{font-family:-apple-system,Helvetica,Arial,sans-serif;margin:24px;color:#191919;background:#fff;font-size:13px}",
    "h1{font-size:22px;margin:0 0 4px}h2{font-size:16px;margin:22px 0 6px;border-bottom:1px solid #ccc;padding-bottom:3px}",
    "p{margin:4px 0}.muted{color:#555}",
    ".tiles{display:grid;grid-template-columns:repeat(6,1fr);gap:8px;margin:14px 0}",
    ".tile{border:1px solid #ccc;border-radius:6px;padding:8px}.tile b{display:block;font-size:20px}.tile span{color:#555;font-size:11px}",
    "table{border-collapse:collapse;width:100%;font-size:12px}th,td{border:1px solid #bbb;padding:4px 6px;text-align:left;vertical-align:top}",
    "th{background:#f0f0f0}@media print{body{margin:0}h2{break-after:avoid}tr{break-inside:avoid}}",
    "@media(max-width:700px){.tiles{grid-template-columns:repeat(2,1fr)}}"
  )
  paste0(
    "<!doctype html><html><head><meta charset=\"utf-8\"><meta name=\"viewport\" content=\"width=device-width,initial-scale=1\">",
    "<title>", html_escape(title), "</title><style>", css, "</style></head><body>",
    "<h1>", html_escape(title), "</h1>",
    "<p class=\"muted\">Runs started ", html_escape(period), if (!practice) ", practice runs left out" else ", practice runs included",
    if (!is.null(students)) sprintf(", %d students on the class list", length(students)),
    ". Made ", format(Sys.time(), "%Y-%m-%d %H:%M"), " from the Flex run log.</p>",
    "<div class=\"tiles\">", paste0("<div class=\"tile\"><b>", html_escape(tiles), "</b><span>", names(tiles), "</span></div>", collapse = ""), "</div>",
    if (!n) "<p>No runs in this period.</p>",
    "<h2>Per student</h2>", if (nrow(by_student)) html_table(by_student) else "<p>None.</p>",
    if (n) paste0("<h2>Per protocol</h2>", html_table(per("protocol"))),
    "<h2>Consumables used</h2>", if (nrow(cons)) html_table(cons) else "<p>None recorded.</p>",
    if (n) paste0("<h2>All runs</h2>", html_table(runs_tab)),
    "</body></html>"
  )
}

# "Tips 200 uL: 24 tips; Plates: 2 items" per run -> totals per consumable.
consumables_total <- function(x) {
  bits <- unlist(strsplit(x[!is.na(x) & nzchar(x)], ";\\s*"))
  if (!length(bits)) return(data.frame(Consumable = character(), Used = character()))
  m <- regmatches(bits, regexec("^(.*):\\s*([0-9.]+)\\s*(.*)$", bits))
  m <- Filter(function(v) length(v) == 4, m)
  d <- data.frame(name = vapply(m, `[`, "", 2), n = as.numeric(vapply(m, `[`, "", 3)), unit = vapply(m, `[`, "", 4),
                  stringsAsFactors = FALSE)
  agg <- stats::aggregate(n ~ name + unit, d, sum)
  agg <- agg[order(agg$name), , drop = FALSE]
  data.frame(Consumable = agg$name, Used = trimws(paste(format(agg$n, trim = TRUE), agg$unit)), stringsAsFactors = FALSE)
}

# Bridge housekeeping: once a week (the first pass on or after Monday
# 06:00), last week's report goes into cfg$report_dir.
weekly_report <- function(cfg, state, now = Sys.time()) {
  if (!nzchar(cfg$report_dir %||% "")) return(state)
  monday <- as.Date(now) - (as.integer(format(now, "%u")) - 1L)
  if (as.integer(format(now, "%u")) == 1L && as.integer(format(now, "%H")) < 6) monday <- monday - 7
  if (identical(state$.meta$last_report, format(monday))) return(state)
  path <- class_report(cfg, from = monday - 7, to = monday - 1, title = paste("Opentrons Flex runs, week of", format(monday - 7)))
  message(sprintf("[%s] weekly class report written: %s", format(Sys.time()), path))
  state$.meta$last_report <- format(monday)
  state
}
