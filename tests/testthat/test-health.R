health_world <- function() {
  w <- new.env()
  w$elab_up <- TRUE
  w$team <- list(id = 1L, name = "Default team", announcement = "Lab meeting Friday")
  w$item <- list(id = 9L, title = "Opentrons Flex", category_title = "Equipment", metadata = NULL)
  w$writes <- 0L
  w
}
health_handler <- function(w) {
  function(req) {
    u <- httr2::url_parse(req$url)
    if (!w$elab_up) stop("Could not connect to server")
    p <- strsplit(sub("^/api/v2/", "", u$path), "/")[[1]]
    verb <- req$method %||% if (!is.null(req$body)) "POST" else "GET"
    body <- req$body$data
    if (verb != "GET") w$writes <- w$writes + 1L
    if (identical(p, c("users", "me"))) return(json_resp(list(userid = 1L)))
    if (identical(p, c("teams", "current")) && verb == "GET") return(json_resp(w$team))
    if (identical(p, c("teams", "current")) && verb == "PATCH") {
      # Like eLabFTW 6.1.1: teams.announcement is varchar(255).
      if (nchar(body$announcement) > 255) {
        return(json_resp(list(code = 500L, message = "Internal Server Error",
                              description = "Data too long for column 'announcement'"), 500L))
      }
      w$team$announcement <- body$announcement
      return(json_resp(w$team))
    }
    if (identical(p, "items")) return(json_resp(list(w$item)))
    if (identical(p, c("items", "9")) && verb == "GET") return(json_resp(w$item))
    if (identical(p, c("items", "9"))) {
      w$item$metadata <- body$metadata
      return(json_resp(w$item))
    }
    stop("unhandled ", verb, " ", req$url)
  }
}
beat <- function(cfg, ago, ok = TRUE) {
  jsonlite::write_json(list(time = format(Sys.time() - ago, "%Y-%m-%dT%H:%M:%S%z"), ok = ok,
                            error = if (ok) "" else "eLabFTW said no", practice = TRUE),
                       elmflex:::heartbeat_path(cfg), auto_unbox = TRUE)
}

test_that("the bridge writes a heartbeat after each pass", {
  w <- fake_world()
  httr2::local_mocked_responses(fake_handler(w))
  cfg <- test_cfg(sync_protocols = FALSE, equipment = FALSE, sync_labware = FALSE)
  suppressMessages(bridge_run(cfg, ticks = 1))
  hb <- jsonlite::read_json(elmflex:::heartbeat_path(cfg))
  expect_lt(abs(as.numeric(difftime(Sys.time(), elmflex:::iso_time(hb$time), units = "secs"))), 30)
  expect_type(hb$ok, "logical")
})

test_that("health shows a banner while the bridge is down and puts the old one back", {
  w <- health_world()
  httr2::local_mocked_responses(health_handler(w))
  cfg <- test_cfg(flex_host = "simulator")
  dir <- tempfile(); dir.create(dir)
  h <- function() suppressMessages(elmflex_health(cfg, dir = dir, picker_url = "", notify = FALSE))

  beat(cfg, 10)
  r <- h()
  expect_equal(r$overall, "ok")
  expect_equal(w$writes, 0L)
  expect_match(readLines(file.path(dir, "menubar.txt"), encoding = "UTF-8")[1], "Flex ready")

  beat(cfg, 600)
  r <- h()
  expect_equal(r$overall, "down")
  expect_match(w$team$announcement, "^Flex bridge NOT running since .*Flex run\\. \\| Lab meeting Friday$")
  expect_match(extra_fields(w$item$metadata)$Bridge, "^NOT RUNNING since")
  expect_match(readLines(file.path(dir, "menubar.txt"), encoding = "UTF-8")[1], "NOT READY")
  n <- w$writes
  h() # still down: nothing written again
  expect_equal(w$writes, n)

  beat(cfg, 5)
  r <- h()
  expect_equal(r$overall, "ok")
  expect_equal(w$team$announcement, "Lab meeting Friday")
  expect_match(extra_fields(w$item$metadata)$Bridge, "^Running")
})

test_that("only the warning line is removed, whatever else changed meanwhile", {
  w <- health_world()
  httr2::local_mocked_responses(health_handler(w))
  cfg <- test_cfg(flex_host = "simulator")
  dir <- tempfile(); dir.create(dir)
  beat(cfg, 600)
  suppressMessages(elmflex_health(cfg, dir = dir, picker_url = "", notify = FALSE))
  w$team$announcement <- paste0(w$team$announcement, " Robot booked all day Tuesday.")
  beat(cfg, 1)
  suppressMessages(elmflex_health(cfg, dir = dir, picker_url = "", notify = FALSE))
  expect_equal(w$team$announcement, "Lab meeting Friday Robot booked all day Tuesday.")
})

test_that("failed passes, eLabFTW down and old backups are reported", {
  w <- health_world()
  httr2::local_mocked_responses(health_handler(w))
  cfg <- test_cfg(flex_host = "simulator")
  dir <- tempfile(); dir.create(dir)
  beat(cfg, 5, ok = FALSE)
  writeLines(c(paste0("last_success=", as.integer(Sys.time()) - 50 * 3600), "last_result=ok"),
             file.path(dir, "backup-status"))
  r <- suppressMessages(elmflex_health(cfg, dir = dir, picker_url = "", notify = FALSE))
  expect_equal(r$overall, "warn")
  expect_equal(r$checks$level[r$checks$name == "bridge"], "warn")
  expect_match(r$checks$detail[r$checks$name == "backup"], "No backup since 2 days ago")

  writeLines(c("last_result=fail", "last_message=The backup drive is not connected."), file.path(dir, "backup-status"))
  w$elab_up <- FALSE
  r <- suppressMessages(elmflex_health(cfg, dir = dir, picker_url = "", notify = FALSE))
  expect_equal(r$overall, "down")
  expect_equal(r$checks$level[r$checks$name == "eLabFTW"], "down")
  expect_match(r$checks$detail[r$checks$name == "backup"], "drive is not connected")
})

test_that("health copes with a bridge that never ran and a missing setting", {
  w <- health_world()
  httr2::local_mocked_responses(health_handler(w))
  dir <- tempfile(); dir.create(dir)
  cfg <- test_cfg()
  cfg$state_file <- file.path(dir, "bridge_state.rds") # no heartbeat next to it
  r <- suppressMessages(elmflex_health(cfg, dir = dir, picker_url = "", banner = FALSE, notify = FALSE))
  expect_match(r$checks$detail[1], "Has not run yet")
  withr_env <- Sys.getenv("ELABFTW_URL", NA)
  Sys.setenv(ELABFTW_URL = "")
  on.exit(if (is.na(withr_env)) Sys.unsetenv("ELABFTW_URL") else Sys.setenv(ELABFTW_URL = withr_env))
  r <- suppressMessages(elmflex_health(NULL, dir = dir, picker_url = "", notify = FALSE))
  expect_equal(r$overall, "down")
  expect_match(r$checks$detail[1], "ELABFTW_URL")
})

test_that("a heartbeat written in a non-UTC time zone reads as fresh", {
  w <- health_world()
  httr2::local_mocked_responses(health_handler(w))
  cfg <- test_cfg(flex_host = "simulator")
  dir <- tempfile(); dir.create(dir)
  old <- Sys.getenv("TZ"); on.exit(Sys.setenv(TZ = old))
  Sys.setenv(TZ = "America/Edmonton")
  beat(cfg, 5)
  r <- suppressMessages(elmflex_health(cfg, dir = dir, picker_url = "", notify = FALSE))
  expect_equal(r$checks$level[1], "ok")
  expect_match(r$checks$detail[1], "last pass \\d+ s ago")
})

test_that("the banner fits in 255 characters and the full announcement comes back", {
  w <- health_world()
  long <- paste("Flex sample picker (on the robot computer): http://localhost:3838 .",
                strrep("Or attach a plate layout, or scan barcodes. ", 3)) # 200 characters
  w$team$announcement <- long
  httr2::local_mocked_responses(health_handler(w))
  cfg <- test_cfg(flex_host = "simulator")
  dir <- tempfile(); dir.create(dir)
  beat(cfg, 600)
  r <- suppressMessages(elmflex_health(cfg, dir = dir, picker_url = "", notify = FALSE))
  expect_true(r$banner_on)
  expect_lte(nchar(w$team$announcement), 255)
  expect_match(w$team$announcement, "^Flex bridge NOT running")
  expect_lte(nchar(elmflex:::banner_text(format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"))), 100)
  beat(cfg, 1)
  suppressMessages(elmflex_health(cfg, dir = dir, picker_url = "", notify = FALSE))
  expect_equal(w$team$announcement, long)
})

test_that("a refused banner write is logged, not fatal, and retried", {
  w <- health_world()
  w$team$announcement <- strrep("x", 300) # longer than eLabFTW allows: every write fails
  httr2::local_mocked_responses(health_handler(w))
  cfg <- test_cfg(flex_host = "simulator")
  dir <- tempfile(); dir.create(dir)
  beat(cfg, 600)
  local_mocked_bindings(substr = function(x, start, stop) x, .package = "base")
  expect_message(r <- elmflex_health(cfg, dir = dir, picker_url = "", notify = FALSE), "could not change the eLabFTW banner")
  expect_false(r$banner_on)
  expect_equal(r$overall, "down")
  expect_true(file.exists(file.path(dir, "menubar.txt")))
})
