# Student accounts from a class list. Checked against eLabFTW 6.1.1:
#   POST  /users {firstname, lastname, email, team, usergroup, valid_until}
#   GET   /users?q=<email>                 (substring search; matched exactly here)
#   PATCH /users/<id> {action: "add", team}
#   PATCH /users/<id> {action: "updatepassword", password}  (sysadmin only)
# Creating users needs a sysadmin key, or an admin key when the instance
# allows admins to create users (Sysadmin panel > Users).

#' Create student accounts from a class list
#'
#' Reads a CSV with one student per row (first name, last name, email) and
#' makes sure each has an eLabFTW account in the team, as an ordinary user
#' (not an admin). Students who already have an account are added to the
#' team if needed and otherwise left alone; their password is never
#' changed.
#'
#' By default nothing is changed: `dry_run = TRUE` only reads eLabFTW and
#' shows what would happen. Run again with `dry_run = FALSE` to do it.
#'
#' eLabFTW on the robot Mac cannot send email, so new accounts get a
#' temporary password. The passwords are written to a CSV and a printable
#' page of slips (one per student) next to the class list, readable only
#' by you. Hand the slips out, ask students to change their password
#' (User panel > Account), then delete both files.
#'
#' @param csv Path to the class list. Column names are matched loosely:
#'   "First name", "firstname", "Given name"; "Last name", "Surname",
#'   "Family name"; "Email", "E-mail". Other columns are ignored.
#' @param team Team name or id. Default: the team of the API key in use,
#'   which is the team the bridge, the Flex statuses and the Flex
#'   templates live in, so students see them.
#' @param cfg A [bridge_config()]; only the eLabFTW settings are used.
#' @param dry_run If `TRUE` (default), change nothing.
#' @param valid_until Optional end date ("2027-04-30", or a `Date`). The
#'   accounts stop working after it, e.g. at the end of term.
#' @param passwords Give new accounts a temporary password (default `TRUE`).
#'   With `FALSE`, students need "Forgot password", which only works when
#'   eLabFTW can send email.
#' @param out Where to write the result with the passwords. Default: next
#'   to `csv`, named `<csv>_accounts_<date>.csv`, plus a `.html` page of
#'   slips.
#' @return A data frame, one row per student: `firstname`, `lastname`,
#'   `email`, `userid`, `action` (e.g. "created", "added to team",
#'   "exists", "would create", "skipped: ...") and `password` (only for new
#'   accounts). Invisibly; a summary is printed.
#' @export
#' @examples
#' \dontrun{
#' class_accounts("BIOL301_class_list.csv")                  # see what would happen
#' class_accounts("BIOL301_class_list.csv", dry_run = FALSE,
#'                valid_until = "2027-04-30")                # do it
#' }
class_accounts <- function(csv, team = NULL, cfg = elab_only_config(), dry_run = TRUE,
                           valid_until = NULL, passwords = TRUE, out = NULL) {
  roster <- read_class_list(csv)
  team <- resolve_team(cfg, team)
  if (!is.null(valid_until)) valid_until <- format(as.Date(valid_until), "%Y-%m-%d")

  if (!dry_run) {
    me <- elab_json(elab_req(cfg, "users", "me"))
    if (!identical(as.integer(me$is_sysadmin %||% 0L), 1L)) {
      message("Note: this API key is not a Sysadmin's. eLabFTW only lets a team admin create accounts ",
              "when the Sysadmin panel allows it, and only a Sysadmin can set temporary passwords.")
    }
  }

  res <- roster
  res$userid <- NA_integer_
  res$action <- ""
  res$password <- ""
  for (i in seq_len(nrow(res))) {
    r <- res[i, ]
    if (nzchar(r$problem)) {
      res$action[i] <- paste("skipped:", r$problem)
      next
    }
    step <- tryCatch(account_one(cfg, r, team, dry_run, valid_until, passwords),
                     error = function(e) list(userid = NA_integer_, action = paste("failed:", api_message(e)), password = ""))
    res$userid[i] <- step$userid
    res$action[i] <- step$action
    res$password[i] <- step$password
  }
  res$problem <- NULL

  cat(sprintf("%s team '%s' (id %d):\n", if (dry_run) "Dry run for" else "Accounts in", team$name, team$id))
  print(table(sub(":.*", "", res$action)))
  bad <- res[grepl("^(skipped|failed)", res$action), c("firstname", "lastname", "email", "action")]
  if (nrow(bad)) print(bad, row.names = FALSE)

  if (!dry_run && any(nzchar(res$password))) {
    if (is.null(out)) out <- paste0(sub("\\.csv$", "", csv, ignore.case = TRUE), "_accounts_", format(Sys.Date()), ".csv")
    write_private(out, function(p) utils::write.csv(res, p, row.names = FALSE))
    slips <- sub("\\.csv$", ".html", out)
    write_private(slips, function(p) writeLines(account_slips_html(res, cfg$elab_url, team$name), p))
    cat("\nTemporary passwords saved (readable only by you):\n  ", out, "\n  ", slips,
        " (print and cut into slips)\nHand them out, then delete both files.\n", sep = "")
  } else if (dry_run) {
    cat("\nNothing was changed. Run again with dry_run = FALSE to do this.\n")
  }
  invisible(res)
}

account_one <- function(cfg, r, team, dry_run, valid_until, passwords) {
  found <- elab_find_user(cfg, r$email)
  if (!is.null(found)) {
    uid <- as.integer(found$userid)
    teams <- elab_json(elab_req(cfg, "users", uid))$teams %||% list()
    in_team <- any(vapply(teams, function(t) identical(as.integer(t$id), team$id), logical(1)))
    if (in_team) return(list(userid = uid, action = "exists", password = ""))
    if (dry_run) return(list(userid = uid, action = "would add to team", password = ""))
    elab_patch(cfg, "users", uid, fields = list(action = "add", team = team$id))
    return(list(userid = uid, action = "added to team", password = ""))
  }
  if (dry_run) return(list(userid = NA_integer_, action = "would create", password = ""))
  body <- list(firstname = r$firstname, lastname = r$lastname, email = r$email,
               team = team$id, usergroup = 4L) # 4 = ordinary user
  if (!is.null(valid_until)) body$valid_until <- valid_until
  uid <- location_id(elab_post_json(cfg, "users", body = body))
  pw <- ""
  if (passwords) {
    pw <- temp_password()
    elab_patch(cfg, "users", uid, fields = list(action = "updatepassword", password = pw))
  }
  list(userid = uid, action = "created", password = pw)
}

#' Find an eLabFTW user by email
#' @param cfg A [bridge_config()].
#' @param email Email address (case is ignored).
#' @return The user record, or `NULL`.
#' @export
elab_find_user <- function(cfg, email) {
  hits <- elab_req(cfg, "users") |> httr2::req_url_query(q = email) |> elab_json()
  hit <- Filter(function(u) identical(tolower(u$email %||% ""), tolower(email)), hits)
  if (length(hit)) hit[[1]] else NULL
}

# A config for eLabFTW-only tools: FLEX_HOST is not needed.
elab_only_config <- function() {
  bridge_config(flex_host = Sys.getenv("FLEX_HOST", "simulator"))
}

resolve_team <- function(cfg, team) {
  if (is.null(team)) {
    t <- elab_json(elab_req(cfg, "teams", "current"))
    return(list(id = as.integer(t$id), name = t$name %||% ""))
  }
  teams <- elab_json(elab_req(cfg, "teams"))
  hit <- Filter(function(t) identical(as.character(t$id), as.character(team)) ||
                  identical(tolower(t$name %||% ""), tolower(as.character(team))), teams)
  if (!length(hit)) {
    stop(sprintf("No eLabFTW team called '%s'. Teams: %s. Create it in the Sysadmin panel first.", team,
                 paste(vapply(teams, function(t) t$name %||% "", ""), collapse = ", ")), call. = FALSE)
  }
  list(id = as.integer(hit[[1]]$id), name = hit[[1]]$name %||% "")
}

#' Read a class list
#'
#' @inheritParams class_accounts
#' @return A data frame with `firstname`, `lastname`, `email` (trimmed,
#'   lower case) and `problem` (empty when the row is usable).
#' @export
read_class_list <- function(csv) {
  x <- utils::read.csv(csv, check.names = FALSE, colClasses = "character", strip.white = TRUE,
                       fileEncoding = "UTF-8-BOM", na.strings = character())
  key <- gsub("[^a-z]", "", tolower(names(x)))
  pick <- function(opts, what) {
    j <- match(opts, key)
    j <- j[!is.na(j)]
    if (!length(j)) {
      stop(sprintf("The class list has no %s column. Columns found: %s.", what, paste(names(x), collapse = ", ")),
           call. = FALSE)
    }
    trimws(x[[j[1]]])
  }
  d <- data.frame(
    firstname = pick(c("firstname", "first", "givenname", "forename", "prenom"), "first name"),
    lastname = pick(c("lastname", "last", "surname", "familyname", "nom"), "last name"),
    email = tolower(pick(c("email", "emailaddress", "mail", "courriel"), "email")),
    stringsAsFactors = FALSE
  )
  d <- d[nzchar(d$firstname) | nzchar(d$lastname) | nzchar(d$email), , drop = FALSE]
  d$problem <- ifelse(!grepl("^[^@[:space:]]+@[^@[:space:]]+\\.[^@[:space:]]+$", d$email), "email missing or not valid",
               ifelse(!nzchar(d$firstname) | !nzchar(d$lastname), "first or last name missing",
               ifelse(duplicated(d$email), "same email as an earlier row", "")))
  rownames(d) <- NULL
  d
}

# 14 characters with upper and lower case letters, digits and hyphens, so
# it passes every eLabFTW password complexity setting; no look-alike
# characters (0/O, 1/l/I).
temp_password <- function() {
  lower <- strsplit("abcdefghijkmnpqrstuvwxyz", "")[[1]]
  upper <- strsplit("ABCDEFGHJKLMNPQRSTUVWXYZ", "")[[1]]
  digit <- as.character(2:9)
  grp <- function() {
    ch <- c(sample(upper, 1), sample(digit, 1), sample(c(lower, digit), 2, replace = TRUE))
    paste(sample(ch), collapse = "")
  }
  paste(grp(), grp(), paste(c(sample(lower, 3, replace = TRUE), sample(digit, 1)), collapse = ""), sep = "-")
}

write_private <- function(path, writer) {
  old <- Sys.umask("077")
  on.exit(Sys.umask(old))
  writer(path)
  Sys.chmod(path, "600")
  invisible(path)
}

account_slips_html <- function(res, url, team) {
  new <- res[nzchar(res$password), , drop = FALSE]
  slip <- sprintf(paste0(
    "<div class='slip'><h3>%s %s</h3><p>eLabFTW (on the robot computer): <b>%s</b></p>",
    "<p>Email: <b>%s</b><br>Temporary password: <code>%s</code></p>",
    "<p class='small'>Team: %s. After you log in, change your password: User panel &gt; Account.</p></div>"),
    html_escape(new$firstname), html_escape(new$lastname), html_escape(url), html_escape(new$email),
    html_escape(new$password), html_escape(team))
  paste0("<!doctype html><html><head><meta charset='utf-8'><title>eLabFTW accounts</title><style>",
         "body{font-family:-apple-system,Helvetica,sans-serif;margin:1cm}",
         ".slip{border:1px dashed #888;padding:.4cm .6cm;margin-bottom:.4cm;break-inside:avoid}",
         "h3{margin:.1cm 0}code{font-size:1.25em;letter-spacing:.05em}.small{font-size:.85em;color:#444}",
         "</style></head><body>", paste(slip, collapse = "\n"), "</body></html>")
}

# The text of an eLabFTW error answer ("An active account already exists ...").
api_message <- function(e) {
  msg <- tryCatch({
    j <- jsonlite::fromJSON(httr2::resp_body_string(e$resp))
    paste(c(j$message, if (nzchar(j$description %||% "")) j$description), collapse = ": ")
  }, error = function(x) "")
  if (nzchar(msg)) msg else conditionMessage(e)
}
