# Health check for the robot Mac: is the bridge (and the picker) running,
# can eLabFTW and the robot be reached, is the last backup recent?
# A LaunchAgent (inst/macos/org.elmflex.health.plist) runs this every
# minute. It writes the result for the menu-bar icon and, while the bridge
# is down, puts a banner on every eLabFTW page of the team (the team
# announcement) so nobody starts a run that will not be logged.

heartbeat_path <- function(cfg) sub("[^/\\\\]*$", "bridge_heartbeat.json", cfg$state_file)

# Called by bridge_run() after every pass.
write_heartbeat <- function(cfg, ok = TRUE, error = "") {
  try({
    tmp <- paste0(heartbeat_path(cfg), ".tmp")
    jsonlite::write_json(list(time = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), pid = Sys.getpid(),
                              ok = ok, error = error, practice = is_simulated(cfg),
                              version = as.character(utils::packageVersion("elmflex"))),
                         tmp, auto_unbox = TRUE)
    file.rename(tmp, heartbeat_path(cfg))
  }, silent = TRUE)
  invisible()
}

#' Check that everything the Flex needs is running
#'
#' Checks:
#' * **bridge**: it finished a pass in the last `stale_after` seconds;
#' * **picker**: the always-on sample picker answers (when installed);
#' * **eLabFTW**: answers the API;
#' * **robot**: the Flex answers (only information: a robot that is
#'   switched off is not an alarm; skipped in practice mode);
#' * **backup**: the last nightly backup worked and is under 36 hours old
#'   (when backups are installed);
#' * **disk**: at least 10 GB free.
#'
#' The overall state is "down" when the bridge or eLabFTW is down, "warn"
#' when something else needs attention, otherwise "ok".
#'
#' With `banner = TRUE`, when the bridge goes down the team announcement in
#' eLabFTW is set to a warning, shown on top of every page, and the Flex
#' equipment Resource gets a "Bridge" field saying so. The warning is
#' added as the first line of the announcement, and only that line is
#' removed when the bridge is back, so anything else there (such as the
#' picker's address) stays. Both are written only when the state changes.
#'
#' @param cfg A [bridge_config()], or `NULL` to read it from the
#'   environment (a missing setting is reported, not an error).
#' @param dir Folder for the result files (`health.json` and
#'   `menubar.txt`, read by the menu-bar icon) and the backup status.
#' @param stale_after Seconds without a finished bridge pass before the
#'   bridge counts as down.
#' @param picker_url The picker's address, or "" to skip it. Default:
#'   checked when its LaunchAgent is installed.
#' @param banner Show and clear the eLabFTW banner.
#' @param notify Also show a macOS notification when the state changes.
#' @return The result as a list (`overall`, `checks` data frame, ...),
#'   invisibly.
#' @export
elmflex_health <- function(cfg = NULL, dir = ".", stale_after = 300, picker_url = default_picker_url(),
                           banner = TRUE, notify = TRUE) {
  if (is.null(cfg)) cfg <- tryCatch(elab_only_config(), error = function(e) e)
  checks <- data.frame(name = character(), level = character(), detail = character(), stringsAsFactors = FALSE)
  add <- function(name, level, detail) checks[nrow(checks) + 1, ] <<- list(name, level, detail)
  have_cfg <- !inherits(cfg, "error")

  # bridge
  hb <- if (have_cfg && file.exists(heartbeat_path(cfg))) tryCatch(jsonlite::read_json(heartbeat_path(cfg)), error = function(e) NULL)
  if (!have_cfg) {
    add("bridge", "down", paste("Not set up:", conditionMessage(cfg)))
  } else if (is.null(hb)) {
    add("bridge", "down", "Has not run yet (no heartbeat file).")
  } else {
    t <- iso_time(hb$time)
    age <- as.numeric(difftime(Sys.time(), t, units = "secs"))
    mode <- if (isTRUE(hb$practice)) " (practice mode)" else ""
    if (is.na(age) || age > stale_after) {
      add("bridge", "down", sprintf("Not running: last pass %s%s.", format_ago(age), mode))
    } else if (!isTRUE(hb$ok)) {
      add("bridge", "warn", sprintf("Running%s, but the last pass failed: %s", mode, hb$error %||% ""))
    } else {
      add("bridge", "ok", sprintf("Running%s, last pass %s.", mode, format_ago(age)))
    }
  }

  # picker
  if (nzchar(picker_url)) {
    code <- http_status(picker_url)
    add("picker", if (identical(code, 200L)) "ok" else "warn",
        if (identical(code, 200L)) paste("Answering at", picker_url) else paste("Not answering at", picker_url))
  }

  # eLabFTW
  elab_ok <- FALSE
  if (have_cfg) {
    me <- tryCatch(elab_json(httr2::req_retry(elab_req(cfg, "users", "me"), max_tries = 1)), error = function(e) e)
    elab_ok <- !inherits(me, "error")
    add("eLabFTW", if (elab_ok) "ok" else "down",
        if (elab_ok) paste("Answering at", cfg$elab_url) else paste("Not answering at", cfg$elab_url, "-", conditionMessage(me)))
  }

  # robot
  if (have_cfg && !is_simulated(cfg)) {
    code <- http_status(paste0(cfg$flex_url, "/health"), headers = c(`Opentrons-Version` = "*"))
    add("robot", "info", if (identical(code, 200L)) "Flex connected." else "Flex not answering (switched off or USB unplugged?).")
  }

  # backup
  bk <- read_kv(file.path(dir, "backup-status"))
  if (length(bk)) {
    last_ok <- suppressWarnings(as.numeric(bk[["last_success"]] %||% NA))
    age <- as.numeric(Sys.time()) - last_ok
    if (identical(bk[["last_result"]], "fail")) {
      add("backup", "warn", paste("Last backup failed:", bk[["last_message"]] %||% ""))
    } else if (is.na(age) || age > 36 * 3600) {
      add("backup", "warn", sprintf("No backup %s.", if (is.na(age)) "yet" else paste("since", format_ago(age))))
    } else {
      rt <- bk[["last_restore_test"]]
      add("backup", "ok", sprintf("Last backup %s%s.", format_ago(age),
                                  if (!is.null(rt)) paste0("; restore test ", rt) else ""))
    }
  }

  # disk
  free <- disk_free_gb(path.expand("~"))
  if (!is.na(free)) add("disk", if (free < 10) "warn" else "ok", sprintf("%.0f GB free.", free))

  overall <- if (any(checks$level == "down")) "down" else if (any(checks$level == "warn")) "warn" else "ok"
  state_file <- file.path(dir, "health.json")
  prev <- if (file.exists(state_file)) tryCatch(jsonlite::read_json(state_file), error = function(e) list()) else list()
  bridge_down <- any(checks$name == "bridge" & checks$level == "down")
  res <- list(checked = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), overall = overall, checks = checks,
              bridge_down_since = if (bridge_down) prev$bridge_down_since %||% hb$time %||% format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
              banner_on = isTRUE(prev$banner_on), banner_text = prev$banner_text,
              saved_announcement = prev$saved_announcement)

  if (banner && have_cfg && elab_ok) res <- update_banner(cfg, res, bridge_down)
  if (notify && !identical(prev$overall, overall) && !is.null(prev$overall)) {
    mac_notify(sprintf("Flex: %s", switch(overall, ok = "all running", warn = "needs attention", down = "NOT READY")),
               paste(checks$detail[checks$level %in% c("down", "warn")], collapse = " "))
  }

  tmp <- paste0(state_file, ".tmp")
  jsonlite::write_json(res, tmp, auto_unbox = TRUE, null = "null", dataframe = "rows", pretty = TRUE)
  file.rename(tmp, state_file)
  writeLines(enc2utf8(menubar_text(res, cfg)), file.path(dir, "menubar.txt"), useBytes = TRUE)
  invisible(res)
}

# Short: eLabFTW keeps at most 255 characters of announcement, and the
# picker's address is usually there too.
banner_text <- function(since) {
  sprintf("Flex bridge NOT running since %s: runs will not be logged. Do not start a Flex run.",
          format(iso_time(since), "%b %d %H:%M"))
}

banner_key <- "Flex bridge NOT running"
announcement_max <- 255L

# The warning goes first, above whatever the announcement already says
# (such as the picker's address). When the bridge is back, the old
# announcement is put back if nobody changed it meanwhile; otherwise only
# the warning line is taken out. A failed write is logged and retried on
# the next check.
update_banner <- function(cfg, res, bridge_down) {
  tryCatch({
    if (bridge_down && !res$banner_on) {
      team <- elab_json(elab_req(cfg, "teams", "current"))
      old <- drop_banner(team$announcement %||% "")
      warn <- banner_text(res$bridge_down_since)
      rest <- if (nzchar(old)) substr(old, 1, max(0L, announcement_max - nchar(warn) - 3L)) else ""
      # eLabFTW shows the announcement on one line, so " | " separates.
      new <- paste(c(warn, if (nzchar(rest)) rest), collapse = " | ")
      elab_patch(cfg, "teams", "current", fields = list(announcement = new))
      res$banner_on <- TRUE
      res$banner_text <- new
      res$saved_announcement <- old
      equipment_bridge_field(cfg, sprintf("NOT RUNNING since %s", format(iso_time(res$bridge_down_since), "%Y-%m-%d %H:%M")))
      message(format(Sys.time()), " bridge down: banner shown in eLabFTW")
    } else if (!bridge_down && res$banner_on) {
      team <- elab_json(elab_req(cfg, "teams", "current"))
      now <- team$announcement %||% ""
      back <- if (identical(now, res$banner_text %||% NA)) res$saved_announcement %||% "" else drop_banner(now)
      if (!identical(back, now)) elab_patch(cfg, "teams", "current", fields = list(announcement = back))
      res$banner_on <- FALSE
      res$banner_text <- NULL
      res$saved_announcement <- NULL
      equipment_bridge_field(cfg, sprintf("Running (back since %s)", format(Sys.time(), "%Y-%m-%d %H:%M")))
      message(format(Sys.time()), " bridge back: banner removed")
    }
    res
  }, error = function(e) {
    message(format(Sys.time()), " could not change the eLabFTW banner: ", api_message(e))
    res
  })
}

drop_banner <- function(text) {
  text <- gsub("Flex bridge NOT running since [^|\n]*Do not start a Flex run\\.( \\| )?", "", text)
  lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  paste(lines[!grepl(banner_key, lines, fixed = TRUE)], collapse = "\n")
}

equipment_bridge_field <- function(cfg, text) {
  try({
    hit <- Filter(function(i) identical(i$category_title, cfg$equipment_category) &&
                    identical(i$title, cfg$equipment_title), elab_items(cfg))
    if (length(hit)) {
      it <- elab_item(cfg, hit[[1]]$id)
      elab_patch_item(cfg, it$id, list(metadata = set_extra_fields(
        it$metadata, list(Bridge = list(type = "text", value = text)), group = "Robot status")))
    }
  }, silent = TRUE)
}

# SwiftBar / xbar format: first line is the menu-bar title, lines after
# "---" are the menu.
menubar_text <- function(res, cfg) {
  dot <- c(ok = "\U0001F7E2", warn = "\U0001F7E1", down = "\U0001F534", info = "\u26AA")
  title <- c(ok = "Flex ready", warn = "Flex: check", down = "Flex NOT READY")[[res$overall]]
  rows <- res$checks
  menu <- sprintf("%s %s: %s | size=13", dot[rows$level], rows$name, gsub("|", "/", rows$detail, fixed = TRUE))
  elab <- if (!inherits(cfg, "error")) cfg$elab_url else "https://localhost"
  c(paste(dot[[res$overall]], title, "| size=13"), "---", menu, "---",
    sprintf("Checked %s | size=11 color=gray", format(iso_time(res$checked), "%H:%M:%S")),
    paste0("Open eLabFTW | href=", elab))
}

# The picker is checked when its LaunchAgent is installed (or its address
# is set in ELMFLEX_PICKER_URL). It listens on 127.0.0.1 (run_picker.R).
default_picker_url <- function() {
  url <- Sys.getenv("ELMFLEX_PICKER_URL", NA)
  if (!is.na(url)) return(url)
  if (!file.exists(path.expand("~/Library/LaunchAgents/org.elmflex.picker.plist"))) return("")
  paste0("http://127.0.0.1:", Sys.getenv("ELMFLEX_PICKER_PORT", "3838"))
}

http_status <- function(url, headers = character()) {
  r <- tryCatch(
    httr2::request(url) |> httr2::req_headers(!!!as.list(headers)) |> httr2::req_timeout(5) |>
      httr2::req_error(is_error = function(r) FALSE) |> httr2::req_perform(),
    error = function(e) NULL)
  if (is.null(r)) NA_integer_ else as.integer(httr2::resp_status(r))
}

# ISO 8601 time with a UTC offset, as written by write_heartbeat(). (Not
# run_record.R's parse_time(), which reads robot times as UTC.)
iso_time <- function(x) {
  if (is.null(x) || !length(x)) return(as.POSIXct(NA))
  x <- sub("([+-]\\d\\d):?(\\d\\d)$", "\\1\\2", as.character(x))
  as.POSIXct(x, format = "%Y-%m-%dT%H:%M:%S%z")
}

format_ago <- function(secs) {
  if (is.na(secs)) return("never")
  if (secs < 90) return(sprintf("%.0f s ago", secs))
  if (secs < 5400) return(sprintf("%.0f min ago", secs / 60))
  if (secs < 172800) return(sprintf("%.0f h ago", secs / 3600))
  sprintf("%.0f days ago", secs / 86400)
}

# KEY=VALUE lines, as written by backup-elabftw.sh.
read_kv <- function(path) {
  if (!file.exists(path)) return(list())
  l <- grep("=", readLines(path, warn = FALSE), value = TRUE, fixed = TRUE)
  stats::setNames(as.list(sub("^[^=]*=", "", l)), sub("=.*", "", l))
}

disk_free_gb <- function(path) {
  out <- tryCatch(system2("df", c("-Pk", shQuote(path)), stdout = TRUE, stderr = FALSE), error = function(e) character())
  if (length(out) < 2) return(NA_real_)
  as.numeric(strsplit(trimws(out[length(out)]), "\\s+")[[1]][4]) / 1024^2
}

mac_notify <- function(title, text) {
  if (Sys.info()[["sysname"]] != "Darwin") return(invisible())
  q <- function(s) gsub("\"", "'", substr(s, 1, 200))
  try(system2("osascript", c("-e", shQuote(sprintf('display notification "%s" with title "%s" sound name "Basso"',
                                                   q(text), q(title)))), stdout = FALSE, stderr = FALSE),
      silent = TRUE)
  invisible()
}
