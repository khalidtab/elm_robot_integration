# Routes for the calls added by the integration features (protocol import,
# templates, steps, bookings, containers, robot status). Each returns NULL
# when it does not handle the request, so the base fake answers it.

new_id <- function(w) {
  w$next_id <- (w$next_id %||% 1000) + 1
  w$next_id
}

created <- function(path, id) json_resp(list(), 201L, list(Location = paste0("https://elab.test/api/v2/", path, "/", id)))

upload_record <- function(body) {
  f <- body$file
  list(real_name = basename(f$path), comment = body$comment %||% "", text = readLines(f$path, warn = FALSE))
}

fake_elab_extra <- function(w, req, u, parts, verb, body) {
  n <- length(parts)
  w$categories <- w$categories %||% list(list(id = 1, title = "Flex protocol"), list(id = 2, title = "Sample"))
  cat_title <- function(id) {
    hit <- Filter(function(cc) cc$id == id, w$categories)
    if (length(hit)) hit[[1]]$title else NULL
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

  if (parts[1] == "items") {
    if (n == 1 && verb == "POST") {
      id <- new_id(w)
      w$items[[as.character(id)]] <- list(id = id, title = "Untitled", category_title = "Default", body = "", metadata = NULL)
      return(created("items", id))
    }
    if (n == 2 && verb == "PATCH") {
      for (f in names(body)) {
        if (f == "category") w$items[[parts[2]]]$category_title <- cat_title(body$category)
        else w$items[[parts[2]]][[f]] <- body[[f]]
      }
      return(json_resp(w$items[[parts[2]]]))
    }
    if (n >= 3 && parts[3] == "uploads" && (parts[2] %in% names(w$item_uploads) || as.integer(parts[2]) > 1000)) {
      key <- parts[2]
      if (n == 3 && verb == "GET") {
        ups <- w$item_uploads[[key]] %||% list()
        return(json_resp(lapply(seq_along(ups), function(i) list(id = i, real_name = ups[[i]]$real_name))))
      }
      if (n == 3) {
        w$item_uploads[[key]] <- c(w$item_uploads[[key]], list(upload_record(body)))
        return(json_resp(list(), 201L))
      }
      if (n == 4 && verb == "POST") {
        old <- w$item_uploads[[key]][[as.integer(parts[4])]]
        w$archived <- c(w$archived, list(old))
        w$item_uploads[[key]][[as.integer(parts[4])]] <- upload_record(body)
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
    if (n == 1 && verb == "GET") return(json_resp(unname(w$templates %||% list())))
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

  if (parts[1] == "events") {
    if (verb == "POST") {
      id <- new_id(w)
      w$events[[as.character(id)]] <- c(list(item = as.integer(parts[2])), body)
      return(created("events", id))
    }
    w$events[[parts[2]]]$patch <- body
    return(json_resp(list()))
  }
  NULL
}

fake_flex_extra <- function(w, req, u, parts, verb, body) {
  n <- length(parts)
  if (identical(parts, "protocols") && verb == "GET") return(json_resp(list(data = w$flex$protocols %||% list())))
  if (n == 3 && parts[1] == "protocols" && parts[3] == "analyses") {
    return(json_resp(list(data = list(w$flex$analysis))))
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
