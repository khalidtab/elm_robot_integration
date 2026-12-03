# In-memory stand-ins for eLabFTW and the Flex, plugged in with
# httr2::local_mocked_responses(). They answer only the calls the package
# makes, with response shapes taken from the two APIs' docs.

test_cfg <- function(..., protocols_dir = tempfile("no-protocols-"), flex_host = "flex.test",
                     analysis_wait = 0, labware_dir = tempfile("no-labware-"), results_dir = "",
                     capture_robot_runs = FALSE) {
  bridge_config(
    elab_url = "https://elab.test", elab_key = "key", flex_host = flex_host,
    state_file = tempfile(fileext = ".rds"), protocols_dir = protocols_dir,
    analysis_wait = analysis_wait, labware_dir = labware_dir, results_dir = results_dir,
    run_log = tempfile("runs-", fileext = ".csv"), capture_robot_runs = capture_robot_runs, ...
  )
}

fake_world <- function() {
  w <- new.env()
  w$statuses <- list(
    list(id = 1, title = "Running"), list(id = 2, title = "Success"),
    list(id = 3, title = "Fail"), list(id = 4, title = "Ready for Flex"),
    list(id = 5, title = "Running on Flex"), list(id = 6, title = "Need to be redone"),
    list(id = 7, title = "Pause Flex"), list(id = 8, title = "Resume Flex"), list(id = 9, title = "Stop Flex")
  )
  w$items <- list(
    "10" = list(id = 10, title = "Transfer protocol", category_title = "Flex protocol", metadata = NULL),
    "11" = list(id = 11, title = "Serum A", category_title = "Sample",
                metadata = '{"extra_fields":{"Volume (uL)":{"type":"number","value":"20"}}}'),
    "12" = list(id = 12, title = "Serum B", category_title = "Sample",
                metadata = '{"extra_fields":{"Well":{"type":"text","value":"A1"}}}')
  )
  w$experiments <- list(
    "100" = list(id = 100, title = "Plate 1", status = 4, status_title = "Ready for Flex",
                 body = "<p>Plan</p>", tags = NULL,
                 items_links = list(list(entityid = 10), list(entityid = 11), list(entityid = 12)))
  )
  w$uploads <- list()
  w$team <- list(id = 1L, name = "Lab", announcement = "")
  w$flex <- list(status = "idle", commands = list(), uploads = list(), run_body = NULL)
  w$next_exp <- 200
  w
}

req_verb <- function(req) {
  if (!is.null(req$method)) req$method else if (!is.null(req$body)) "POST" else "GET"
}

json_resp <- function(x, status = 200L, headers = list()) {
  httr2::response(
    status_code = status,
    headers = c(list(`Content-Type` = "application/json"), headers),
    body = charToRaw(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null"))
  )
}

fake_handler <- function(w) {
  function(req) {
    u <- httr2::url_parse(req$url)
    parts <- strsplit(sub("^/", "", u$path), "/")[[1]]
    verb <- req_verb(req)
    body <- req$body$data

    if (u$hostname == "elab.test") {
      parts <- parts[-(1:2)] # api, v2
      w$log <- c(w$log, paste(verb, paste(parts, collapse = "/")))
      # Like eLabFTW: an entry open in edit mode by its owner refuses writes.
      if (parts[1] == "experiments" && length(parts) >= 2 && verb != "GET" && !is.null(w$locked[[parts[2]]])) {
        return(json_resp(list(code = 400L, message = "Bad Request",
                              description = paste0("This entry is being edited by ", w$locked[[parts[2]]], ".")), 400L))
      }
      extra <- fake_elab_extra(w, req, u, parts, verb, body)
      if (!is.null(extra)) return(extra)
      if (identical(parts, c("teams", "current", "experiments_status"))) return(json_resp(w$statuses))
      if (identical(parts, "items")) return(json_resp(unname(w$items)))
      if (parts[1] == "items" && length(parts) == 2) return(json_resp(w$items[[parts[2]]]))
      if (parts[1] == "items" && length(parts) == 3) {
        return(json_resp(list(list(id = 7, real_name = "transfer.py"))))
      }
      if (parts[1] == "items" && length(parts) == 4) {
        return(httr2::response(200L, body = charToRaw("# protocol\n")))
      }
      if (identical(parts, "experiments") && verb == "GET") return(json_resp(unname(w$experiments)))
      if (identical(parts, "experiments") && verb == "POST") {
        id <- w$next_exp; w$next_exp <- id + 1
        w$experiments[[as.character(id)]] <- list(id = id, title = "Untitled", body = "", items_links = list())
        return(json_resp(list(), 201L, list(Location = paste0("https://elab.test/api/v2/experiments/", id))))
      }
      e <- parts[2]
      if (length(parts) == 2 && verb == "GET") return(json_resp(w$experiments[[e]]))
      if (length(parts) == 2 && verb == "PATCH") {
        for (n in names(body)) w$experiments[[e]][[n]] <- body[[n]]
        if (!is.null(body$body) && exists("sanitize_body")) w$experiments[[e]]$body <- sanitize_body(body$body)
        if (!is.null(body$status)) {
          w$experiments[[e]]$status_title <- Filter(function(s) s$id == body$status, w$statuses)[[1]]$title
        }
        return(json_resp(w$experiments[[e]]))
      }
      if (parts[3] == "tags") {
        w$experiments[[e]]$tags <- paste(c(w$experiments[[e]]$tags, body$tag), collapse = "|")
        return(json_resp(list(), 201L))
      }
      if (parts[3] == "uploads") {
        f <- body$file
        w$uploads[[e]] <- c(w$uploads[[e]], list(list(
          name = basename(f$path), comment = body$comment, text = readLines(f$path, warn = FALSE),
          raw = readBin(f$path, "raw", file.size(f$path))
        )))
        return(json_resp(list(), 201L))
      }
      if (parts[3] == "items_links") {
        # Real eLabFTW answers 400 "Incorrect content-type header" without a JSON body.
        if (is.null(req$body)) return(json_resp(list(description = "Incorrect content-type header."), 400L))
        w$experiments[[e]]$items_links <- c(w$experiments[[e]]$items_links, list(list(entityid = as.integer(parts[4]))))
        return(json_resp(list(), 201L))
      }
    }

    if (u$hostname == "flex.test") {
      w$flex_log <- c(w$flex_log, paste(verb, paste(parts, collapse = "/")))
      extra <- fake_flex_extra(w, req, u, parts, verb, body)
      if (!is.null(extra)) return(extra)
      if (identical(parts, "health")) return(json_resp(list(name = "fake-flex", robot_model = "OT-3 Standard")))
      if (identical(parts, "dataFiles")) {
        w$flex$csv <- readLines(body$file$path, warn = FALSE)
        return(json_resp(list(data = list(id = "file-1")), 201L))
      }
      if (identical(parts, "protocols")) return(json_resp(list(data = list(id = "proto-1")), 201L))
      if (identical(parts, "runs") && verb == "GET") return(json_resp(list(data = list())))
      if (identical(parts, "runs")) {
        w$flex$run_body <- body
        return(json_resp(list(data = list(id = "run-1", status = "idle")), 201L))
      }
      if (length(parts) == 2) {
        return(json_resp(list(data = list(id = "run-1", status = w$flex$status, errors = w$flex$errors %||% list()))))
      }
      if (parts[3] == "actions") return(json_resp(list(data = list()), 201L))
      if (parts[3] == "commands") {
        cursor <- as.integer(u$query$cursor)
        all <- w$flex$commands
        page <- if (cursor < length(all)) all[(cursor + 1):length(all)] else list()
        return(json_resp(list(data = page, meta = list(cursor = cursor, totalLength = length(all)))))
      }
    }
    stop("fake: unhandled ", verb, " ", req$url)
  }
}

cmd <- function(type, status = "succeeded", well = NULL, volume = NULL, error = NULL) {
  list(commandType = type, status = status,
       params = Filter(Negate(is.null), list(wellName = well, volume = volume)), error = error)
}

`%||%` <- function(x, y) if (is.null(x)) y else x
