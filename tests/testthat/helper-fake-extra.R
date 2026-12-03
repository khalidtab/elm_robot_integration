# Routes for the calls added by the integration features (protocol import,
# templates, steps, bookings, containers, robot status). Each returns NULL
# when it does not handle the request, so the base fake answers it.

new_id <- function(w) {
  w$next_id <- (w$next_id %||% 1000) + 1
  w$next_id
}

created <- function(path, id) json_resp(list(), 201L, list(Location = paste0("https://elab.test/api/v2/", path, "/", id)))

upload_record <- function(w, body) {
  f <- body$file
  list(id = new_id(w), real_name = basename(f$path), comment = body$comment %||% "",
       text = readLines(f$path, warn = FALSE))
}

# Like eLabFTW, drop HTML comments and tag attributes from saved bodies.
sanitize_body <- function(x) {
  x <- gsub("<!--.*?-->", "", x, perl = TRUE)
  gsub("<([a-zA-Z0-9]+)\\s[^>]*>", "<\\1>", x, perl = TRUE)
}

# Like eLabFTW list views: no metadata or body.
list_view <- function(x) lapply(unname(x), function(r) { r$metadata <- NULL; r$body <- NULL; r })

current_uploads <- function(ups) Filter(function(u) is.null(u$state) || u$state == 1L, ups)

fake_elab_extra <- function(w, req, u, parts, verb, body) {
  n <- length(parts)
  w$categories <- w$categories %||% list(list(id = 1, title = "Flex protocol"), list(id = 2, title = "Sample"))
  cat_title <- function(id) {
    hit <- Filter(function(cc) cc$id == id, w$categories)
    if (length(hit)) hit[[1]]$title else NULL
  }

  if (parts[1] == "experiments" && n >= 2) {
    e <- parts[2]
    if (n == 2 && verb == "PATCH" && !is.null(body$action)) {
      if (identical(body$action, "timestamp")) {
        if (isTRUE(w$no_tsa)) return(json_resp(list(description = "No timestamp authority configured."), 400L))
        w$experiments[[e]]$timestamped <- 1L
      }
      if (identical(body$action, "lock")) w$experiments[[e]]$locked <- 1L - as.integer(w$experiments[[e]]$locked %||% 0L)
      w$actions <- c(w$actions, paste(e, body$action))
      return(json_resp(w$experiments[[e]]))
    }
    # Like eLabFTW: a locked entry takes no more changes, except from whoever
    # locked it (the bridge), so the bridge has to hold back by itself.
    if (verb != "GET" && identical(as.integer(w$experiments[[e]]$locked %||% 0L), 1L) && !identical(parts[3], "comments")) {
      w$locked_writes <- c(w$locked_writes, paste(verb, paste(parts, collapse = "/")))
    }
    if (n == 3 && parts[3] == "comments") {
      w$comments[[e]] <- c(w$comments[[e]], body$comment)
      return(created(paste0("experiments/", e, "/comments"), new_id(w)))
    }
    if (n == 3 && parts[3] == "uploads" && verb == "GET") {
      ups <- w$uploads[[e]] %||% list()
      # Like eLabFTW 6.1.1: latest_upload_id is the newest upload of the entity.
      return(json_resp(lapply(seq_along(ups), function(i) {
        list(id = 5000 + i, real_name = ups[[i]]$name, state = 1L, latest_upload_id = 5000 + length(ups))
      })))
    }
    if (n == 4 && parts[3] == "uploads" && verb == "GET") {
      up <- w$uploads[[e]][[as.integer(parts[4]) - 5000]]
      return(httr2::response(200L, body = up$raw %||% charToRaw(paste(up$text, collapse = "\n"))))
    }
    if (n == 4 && parts[3] == "experiments_links") {
      w$experiments[[e]]$experiments_links <- c(w$experiments[[e]]$experiments_links, list(list(entityid = as.integer(parts[4]))))
      return(json_resp(list(), 201L))
    }
  }
  if (verb == "GET" && !is.null(u$query$extended) && grepl("^extrafield:[^\"]* [^\"]*:", u$query$extended)) {
    return(json_resp(list(description = "SyntaxError: Expected ':' but ' ' found."), 400L))
  }
  if (identical(parts, "experiments") && verb == "GET" && !is.null(u$query$extended)) {
    m <- regmatches(u$query$extended, regexec('^extrafield:"?([^:"]+)"?:(.*)$', u$query$extended))[[1]]
    hits <- Filter(function(x) identical(extra_fields(x$metadata)[[m[2]]], m[3]), w$experiments)
    return(json_resp(unname(hits)))
  }
  if (identical(parts, c("teams", "current", "experiments_status")) && verb == "POST") {
    id <- new_id(w)
    # Like eLabFTW 6.1.1: the title is ignored on create.
    w$statuses <- c(w$statuses, list(list(id = id, title = "New status", color = "000000")))
    return(created("teams/current/experiments_status", id))
  }
  if (n == 4 && identical(parts[1:3], c("teams", "current", "experiments_status")) && verb == "PATCH") {
    for (i in seq_along(w$statuses)) {
      if (w$statuses[[i]]$id == as.integer(parts[4])) for (f in names(body)) w$statuses[[i]][[f]] <- body[[f]]
    }
    return(json_resp(list()))
  }
  if (identical(parts, c("teams", "current", "resources_categories"))) {
    if (verb == "GET") return(json_resp(w$categories))
    id <- new_id(w)
    w$categories <- c(w$categories, list(list(id = id, title = "Default")))
    return(created("teams/current/resources_categories", id))
  }
  if (n == 4 && identical(parts[1:3], c("teams", "current", "resources_categories")) && verb == "PATCH") {
    for (i in seq_along(w$categories)) if (w$categories[[i]]$id == as.integer(parts[4])) w$categories[[i]]$title <- body$title
    return(json_resp(list()))
  }

  if (identical(parts, c("teams", "current"))) {
    if (is.null(w$team)) return(json_resp(list(id = 1L, name = "Lab")))
    if (verb == "PATCH") for (f in names(body)) w$team[[f]] <- body[[f]]
    return(json_resp(w$team))
  }
  if (parts[1] == "items") {
    if (n == 1 && verb == "GET") {
      ext <- u$query$extended
      if (!is.null(ext)) {
        m <- regmatches(ext, regexec('^extrafield:"?([^:"]+)"?:(.*)$', ext))[[1]]
        hits <- Filter(function(it) identical(extra_fields(it$metadata)[[m[2]]], m[3]), w$items)
        return(json_resp(list_view(hits)))
      }
      return(json_resp(list_view(w$items)))
    }
    if (n == 1 && verb == "POST") {
      id <- new_id(w)
      w$items[[as.character(id)]] <- list(id = id, title = "Untitled", category_title = "Default", body = "", metadata = NULL)
      return(created("items", id))
    }
    if (n == 2 && verb == "PATCH") {
      for (f in names(body)) {
        if (f == "category") w$items[[parts[2]]]$category_title <- cat_title(body$category)
        else if (f == "body") w$items[[parts[2]]]$body <- sanitize_body(body$body)
        else w$items[[parts[2]]][[f]] <- body[[f]]
      }
      return(json_resp(w$items[[parts[2]]]))
    }
    if (n >= 3 && parts[3] == "uploads" && (parts[2] %in% names(w$item_uploads) || as.integer(parts[2]) > 1000)) {
      key <- parts[2]
      if (n == 3 && verb == "GET") {
        ups <- w$item_uploads[[key]] %||% list()
        # Like eLabFTW 6.1.1: a replaced file is archived (state 2) and
        # latest_upload_id is the newest upload of the whole entity.
        newest <- max(c(0, vapply(ups, function(x) as.numeric(x$id), 0)))
        return(json_resp(lapply(ups, function(x) {
          list(id = x$id, real_name = x$real_name, state = x$state %||% 1L, latest_upload_id = newest)
        })))
      }
      if (n == 3) {
        w$item_uploads[[key]] <- c(w$item_uploads[[key]], list(upload_record(w, body)))
        return(json_resp(list(), 201L))
      }
      if (n == 4 && verb == "GET") {
        up <- Filter(function(x) x$id == as.integer(parts[4]), w$item_uploads[[key]])[[1]]
        return(httr2::response(200L, body = charToRaw(paste(up$text, collapse = "\n"))))
      }
      if (n == 4 && verb == "POST") {
        # eLabFTW keeps the old file in the list; both point to the new one.
        new <- upload_record(w, body)
        for (i in seq_along(w$item_uploads[[key]])) {
          if (w$item_uploads[[key]][[i]]$id == as.integer(parts[4])) w$item_uploads[[key]][[i]]$state <- 2L
        }
        w$item_uploads[[key]] <- c(w$item_uploads[[key]], list(new))
        return(json_resp(list(), 201L))
      }
    }
    if (n >= 3 && parts[3] == "containers") {
      if (verb == "GET") return(json_resp(w$containers[[parts[2]]] %||% list()))
      k <- as.integer(parts[4])
      for (i in seq_along(w$containers[[parts[2]]])) {
        if (w$containers[[parts[2]]][[i]]$id == k) w$containers[[parts[2]]][[i]]$qty_stored <- body$qty_stored
      }
      return(json_resp(list()))
    }
  }

  if (parts[1] == "experiments_templates") {
    if (n == 1 && verb == "GET") return(json_resp(list_view(w$templates %||% list())))
    if (n == 2 && verb == "GET") return(json_resp(w$templates[[parts[2]]]))
    if (n == 1) {
      id <- new_id(w)
      w$templates[[as.character(id)]] <- list(id = id, title = "Untitled", metadata = NULL, links = list())
      return(created("experiments_templates", id))
    }
    if (n == 2 && verb == "PATCH") {
      for (f in names(body)) w$templates[[parts[2]]][[f]] <- body[[f]]
      return(json_resp(list()))
    }
    if (n == 4 && parts[3] == "items_links") {
      w$templates[[parts[2]]]$links <- c(w$templates[[parts[2]]]$links, list(list(entityid = as.integer(parts[4]))))
      return(json_resp(list(), 201L))
    }
  }

  if (identical(parts, "experiments") && verb == "POST" && !is.null(body$template)) {
    t <- w$templates[[as.character(body$template)]]
    id <- w$next_exp; w$next_exp <- id + 1
    w$experiments[[as.character(id)]] <- list(id = id, title = t$title, body = t$body %||% "",
                                              metadata = t$metadata, items_links = t$links)
    return(created("experiments", id))
  }
  if (parts[1] == "experiments" && n >= 3 && parts[3] == "steps") {
    if (n == 3) {
      id <- new_id(w)
      w$steps[[parts[2]]] <- c(w$steps[[parts[2]]], list(list(id = id, body = body$body, finished = FALSE)))
      return(created(paste0("experiments/", parts[2], "/steps"), id))
    }
    for (i in seq_along(w$steps[[parts[2]]])) {
      if (w$steps[[parts[2]]][[i]]$id == as.integer(parts[4]) && identical(body$action, "finish")) {
        w$steps[[parts[2]]][[i]]$finished <- TRUE
      }
    }
    return(json_resp(list()))
  }

  bad_date <- function(x) grepl("^\\d{4}-\\d\\d-\\d\\dT\\d\\d:\\d\\d:\\d\\d$", x %||% "")
  if (parts[1] %in% c("events", "event") && verb %in% c("POST", "PATCH") && (bad_date(body$start) || bad_date(body$end))) {
    return(json_resp(list(description = "Could not understand date format!"), 400L))
  }
  if (parts[1] == "events" && verb == "POST") {
    id <- new_id(w)
    w$events[[as.character(id)]] <- c(list(item = as.integer(parts[2])), body)
    return(created("events", id))
  }
  if (parts[1] == "events") return(json_resp(list(description = "Internal error"), 500L))
  if (parts[1] == "event" && n == 2) {
    if (verb == "GET") return(json_resp(w$events[[parts[2]]]))
    if (is.null(body$start) || is.null(body$end)) return(json_resp(list(description = "start and end needed"), 400L))
    w$events[[parts[2]]]$patch <- body
    return(json_resp(list()))
  }
  NULL
}

fake_flex_extra <- function(w, req, u, parts, verb, body) {
  n <- length(parts)
  if (identical(parts, "protocols") && verb == "POST") {
    d <- req$body$data
    w$flex$protocol_files <- vapply(d[names(d) == "files"], function(f) basename(f$path), "")
    w$flex$protocol_rtp <- body$runTimeParameterFiles
    return(json_resp(list(data = list(id = "proto-1")), 201L))
  }
  if (identical(parts, "protocols") && verb == "GET") return(json_resp(list(data = w$flex$protocols %||% list())))
  if (n == 3 && parts[1] == "protocols" && parts[3] == "analyses") {
    return(json_resp(list(data = if (is.null(w$flex$analysis)) list() else list(w$flex$analysis))))
  }
  if (identical(parts, "instruments")) return(json_resp(list(data = w$flex$instruments %||% list())))
  if (identical(parts, "modules")) return(json_resp(list(data = list())))
  if (identical(parts, "deck_configuration")) {
    return(json_resp(list(data = list(cutoutFixtures = list(list(cutoutId = "cutoutA3", cutoutFixtureId = "trashBinAdapter"))))))
  }
  if (identical(parts, c("logs", "api.log"))) {
    txt <- paste(w$flex$log_lines %||% "2026-12-02 10:00:00,000 INFO ok", collapse = "\n")
    return(httr2::response(200L, headers = list(`Content-Type` = "text/plain"), body = charToRaw(txt)))
  }
  if (n == 3 && parts[1] == "runs" && parts[3] == "commandErrors") {
    return(json_resp(list(data = w$flex$command_errors %||% list())))
  }
  if (n == 2 && parts[1] == "runs") {
    return(json_resp(list(data = c(list(id = "run-1", status = w$flex$status, errors = w$flex$errors %||% list()),
                                   w$flex$run_extra %||% list()))))
  }
  if (parts[1] == "dataFiles" && n == 2) return(json_resp(list(data = list(id = parts[2], name = "absorbance.csv"))))
  if (parts[1] == "dataFiles" && n == 3) return(httr2::response(200L, body = charToRaw("well,od\nA1,0.5\n")))
  NULL
}
