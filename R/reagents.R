# Reagent prep sheet: how much of each reagent (and master mix) to make
# for this run, from the reagents the protocol declares.
#
# A protocol declares its reagents in comment lines, one per reagent:
#
#   # REAGENT: name | per sample | per run | part of
#
#   # REAGENT: PCR buffer (10x) | 2.5 uL | | Master mix
#   # REAGENT: Polymerase | volume * 0.02 uL | | Master mix
#   # REAGENT: Wash buffer | 200 uL | 2 mL
#
# "per sample" and "per run" are a volume in uL or mL. A volume can be a
# small formula of the protocol's runtime parameters (+ - * / and
# brackets), e.g. `volume * 0.02 uL` with the experiment's value of the
# parameter `volume`. "per run" is added once (dead volume, priming).
# Reagents with the same "part of" are mixed together first; the sheet
# lists each component and the mix total.

reagent_line_re <- "^\\s*#\\s*REAGENT:\\s*(.*)$"

#' Reagents a protocol declares
#' @param x Protocol file path, or its lines.
#' @return Data frame: `reagent`, `per_sample`, `per_run`, `part_of`
#'   (text as written); zero rows when none are declared.
#' @export
read_reagents <- function(x) {
  lines <- if (length(x) == 1 && file.exists(x)) readLines(x, warn = FALSE) else x
  hit <- regmatches(lines, regexec(reagent_line_re, lines))
  rows <- lapply(Filter(function(m) length(m) == 2, hit), function(m) {
    f <- trimws(strsplit(m[2], "|", fixed = TRUE)[[1]])
    f <- c(f, rep("", 4 - length(f)))[1:4]
    f
  })
  if (!length(rows)) {
    return(data.frame(reagent = character(), per_sample = character(), per_run = character(), part_of = character(),
                      stringsAsFactors = FALSE))
  }
  m <- do.call(rbind, rows)
  data.frame(reagent = m[, 1], per_sample = m[, 2], per_run = m[, 3], part_of = m[, 4], stringsAsFactors = FALSE)
}

# "volume * 0.02 uL" -> microlitres, with parameter values. Only numbers,
# parameter names and + - * / ^ ( ) are allowed.
reagent_volume <- function(txt, params = list()) {
  txt <- trimws(gsub("\xc2\xb5|\xce\xbc", "u", as.character(txt %||% ""), useBytes = TRUE))
  if (!nzchar(txt)) return(0)
  unit_re <- "(?i)(?<=[0-9\\s).])(ul|ml|l)\\s*$"
  unit <- tolower(regmatches(txt, regexpr(unit_re, txt, perl = TRUE)))
  expr <- trimws(sub(unit_re, "", txt, perl = TRUE))
  e <- tryCatch(parse(text = expr, keep.source = FALSE), error = function(e) NULL)
  if (is.null(e) || length(e) != 1) stop(sprintf("can't read the volume '%s'", txt), call. = FALSE)
  nm <- all.names(e[[1]])
  ops <- c("+", "-", "*", "/", "^", "(")
  vars <- setdiff(nm, ops)
  unknown <- setdiff(vars, names(params))
  if (length(unknown)) stop(sprintf("'%s' uses %s, which is not a parameter of this run", txt,
                                    paste(unknown, collapse = ", ")), call. = FALSE)
  env <- list2env(lapply(params[vars], as.numeric), parent = emptyenv())
  for (op in ops) assign(op, get(op, baseenv()), envir = env)
  v <- eval(e[[1]], env)
  if (!is.numeric(v) || length(v) != 1 || !is.finite(v) || v < 0) stop(sprintf("'%s' is not a volume", txt), call. = FALSE)
  v * if (identical(unit, "ml")) 1000 else if (identical(unit, "l")) 1e6 else 1
}

format_ul <- function(v) {
  vapply(v, function(x) {
    if (is.na(x)) return("?")
    if (x >= 1000) sprintf("%s mL", format(round(x / 1000, 3), trim = TRUE)) else
      sprintf("%s uL", format(signif(x, 4), trim = TRUE, scientific = FALSE))
  }, "", USE.NAMES = FALSE)
}

#' Reagent volumes for a run
#'
#' @param reagents From [read_reagents()].
#' @param n_samples Number of samples in the run.
#' @param params Runtime parameter values (from [fields_to_params()]).
#' @param overage Extra fraction to make, e.g. 0.1 for 10\% more.
#' @return Data frame with `Reagent`, `Per sample`, `Total` (to prepare,
#'   with overage), `Part of`, and `total_ul`; attribute `problems`
#'   (volumes that could not be worked out).
#' @export
reagent_plan <- function(reagents, n_samples, params = list(), overage = 0.1) {
  problems <- character()
  vol <- function(txt) tryCatch(reagent_volume(txt, params), error = function(e) {
    problems <<- c(problems, conditionMessage(e))
    NA_real_
  })
  per_sample <- vapply(reagents$per_sample, vol, 0, USE.NAMES = FALSE)
  per_run <- vapply(reagents$per_run, vol, 0, USE.NAMES = FALSE)
  total <- (per_sample * n_samples + per_run) * (1 + overage)
  out <- data.frame(
    Reagent = reagents$reagent,
    `Per sample` = ifelse(is.na(per_sample), "?", format_ul(per_sample)),
    Total = ifelse(is.na(total), "?", format_ul(total)),
    `Part of` = reagents$part_of,
    total_ul = total,
    check.names = FALSE, stringsAsFactors = FALSE
  )
  attr(out, "problems") <- unique(problems)
  attr(out, "n_samples") <- n_samples
  attr(out, "overage") <- overage
  out
}

reagent_mixes <- function(plan) {
  mixes <- unique(plan$`Part of`[nzchar(plan$`Part of`)])
  lapply(stats::setNames(mixes, mixes), function(m) {
    d <- plan[plan$`Part of` == m, , drop = FALSE]
    list(parts = d, total = sum(d$total_ul))
  })
}

reagent_intro <- function(plan) {
  sprintf("For %d sample%s plus %d%% extra.", attr(plan, "n_samples"), if (attr(plan, "n_samples") == 1) "" else "s",
          round(100 * attr(plan, "overage")))
}

# Section for the experiment body.
reagent_html <- function(plan) {
  if (is.null(plan) || !nrow(plan)) return("")
  mixes <- reagent_mixes(plan)
  shown <- plan[, c("Reagent", "Per sample", "Total", "Part of")]
  paste0(
    "<h3>Reagent prep</h3><p>", reagent_intro(plan), " Prepare these before you load the deck; ",
    "the attached reagent prep sheet has a checklist.</p>", html_table(shown),
    paste(vapply(names(mixes), function(m) {
      sprintf("<p><strong>%s</strong>: %s in total (%s).</p>", html_escape(m), format_ul(mixes[[m]]$total),
              paste(sprintf("%s %s", mixes[[m]]$parts$Total, mixes[[m]]$parts$Reagent), collapse = " + "))
    }, ""), collapse = ""),
    if (length(attr(plan, "problems"))) log_line(paste("Could not work out:", paste(attr(plan, "problems"), collapse = "; ")))
  )
}

# Printable prep sheet with tick boxes.
reagent_sheet_file <- function(plan, exp, protocol, path) {
  mixes <- reagent_mixes(plan)
  single <- plan[!nzchar(plan$`Part of`), , drop = FALSE]
  item <- function(txt) paste0("<li>", txt, "</li>")
  mix_html <- vapply(names(mixes), function(m) {
    d <- mixes[[m]]$parts
    paste0("<h2>", html_escape(m), " (", format_ul(mixes[[m]]$total), " in total)</h2><ul class=\"check\">",
           paste(item(sprintf("%s of %s", d$Total, html_escape(d$Reagent))), collapse = ""),
           item("Mix gently and spin down."), "</ul>")
  }, "")
  css <- paste(
    "body{font-family:-apple-system,Helvetica,Arial,sans-serif;margin:16px;color:#191919;background:#fff}",
    "h1{font-size:20px;margin:0 0 4px}h2{font-size:16px;margin:18px 0 6px}p{margin:4px 0;font-size:13px}",
    "table{border-collapse:collapse;width:100%;font-size:12px}th,td{border:1px solid #999;padding:4px;text-align:left}",
    "th{background:#eee}ul.check{list-style:none;padding:0}ul.check li{font-size:14px;margin:6px 0}",
    "ul.check li:before{content:'\\2610  ';font-size:16px}@media print{body{margin:0}}"
  )
  html <- paste0(
    "<!doctype html><html><head><meta charset=\"utf-8\"><title>Reagent prep: experiment ", html_escape(exp$id),
    "</title><style>", css, "</style></head><body>",
    "<h1>Reagent prep: ", html_escape(exp$title %||% ""), "</h1>",
    "<p>Experiment ", html_escape(exp$id), ". Protocol: ", html_escape(protocol), ". ", reagent_intro(plan),
    " Printed ", format(Sys.time(), "%Y-%m-%d %H:%M"), ".</p>",
    html_table(plan[, c("Reagent", "Per sample", "Total", "Part of")]),
    paste(mix_html, collapse = ""),
    if (nrow(single)) paste0("<h2>Other reagents</h2><ul class=\"check\">",
                             paste(item(sprintf("%s of %s", single$Total, html_escape(single$Reagent))), collapse = ""), "</ul>"),
    if (length(attr(plan, "problems"))) paste0("<p><strong>Could not work out:</strong> ",
                                               html_escape(paste(attr(plan, "problems"), collapse = "; ")), "</p>"),
    "</body></html>"
  )
  writeLines(html, path, useBytes = TRUE)
  path
}
