# Pause, resume and stop from eLabFTW; steps and alerts while a run goes.

set_status <- function(w, id, title) {
  w$experiments[[id]]$status_title <- title
}

steps_of <- function(w, id = "100") vapply(w$steps[[id]], `[[`, "", "body")

test_that("practice: pause, resume and stop from eLabFTW reach the robot and are logged", {
  s <- sim_world()
  cfg <- test_cfg(flex_host = "simulator")
  bridge_tick(cfg)
  run_id <- s$sim$runs[[1]]$id

  # Pausing before Play does nothing on the robot
  set_status(s$w, "100", "Pause Flex")
  bridge_tick(cfg)
  expect_match(s$w$experiments[["100"]]$body, "Pause requested from eLabFTW, but the run has not started.", fixed = TRUE)
  expect_equal(s$w$experiments[["100"]]$status_title, "Running on Flex")

  s$at(13) # running
  bridge_tick(cfg)
  expect_true("Run started on the Flex." %in% steps_of(s$w))
  set_status(s$w, "100", "Pause Flex")
  bridge_tick(cfg)
  expect_false(is.na(s$sim$runs[[run_id]]$paused_at))
  expect_true("Pause sent to the Flex from eLabFTW. The robot finishes its current step, then waits." %in% steps_of(s$w))
  expect_equal(s$w$experiments[["100"]]$status_title, "Running on Flex")
  s$at(14)
  bridge_tick(cfg)
  expect_true("Run paused." %in% steps_of(s$w))
  expect_match(s$w$comments[["100"]], "the run is paused. Set the status to Resume Flex", all = FALSE)

  s$at(100) # paused for a long time: no progress
  bridge_tick(cfg)
  expect_equal(s$w$experiments[["100"]]$status_title, "Running on Flex")
  set_status(s$w, "100", "Resume Flex")
  bridge_tick(cfg)
  s$at(101)
  bridge_tick(cfg)
  expect_true(all(c("Resume sent to the Flex from eLabFTW.", "Run resumed.") %in% steps_of(s$w)))

  set_status(s$w, "100", "Stop Flex")
  bridge_tick(cfg)
  s$at(102)
  bridge_tick(cfg)
  exp <- s$w$experiments[["100"]]
  expect_equal(exp$status_title, "Fail")
  expect_match(exp$body, "Stop sent to the Flex", fixed = TRUE)
  expect_match(tail(s$w$comments[["100"]], 1), "was stopped after")
  log <- runs_log(cfg)
  expect_equal(log$outcome, "stopped")
  expect_equal(log$controls, "pause, resume, stop")
})

test_that("a control status on an experiment without a run is handed back", {
  w <- fake_world()
  w$experiments[["100"]]$status_title <- "Stop Flex"
  httr2::local_mocked_responses(fake_handler(w))
  suppressMessages(bridge_tick(test_cfg()))
  expect_equal(w$experiments[["100"]]$status_title, "Need to be redone")
  expect_match(w$experiments[["100"]]$body, "no Flex run")
})

test_that("protocol comments, protocol pauses and failures become steps as they happen, with alerts", {
  w <- fake_world()
  httr2::local_mocked_responses(fake_handler(w))
  cfg <- test_cfg(max_comment_steps = 2)
  bridge_tick(cfg)
  w$flex$status <- "running"
  w$flex$commands <- list(cmd("loadLabware"), cmd("loadPipette"), cmd("home"),
                          list(commandType = "comment", status = "succeeded", params = list(message = "one")))
  bridge_tick(cfg)
  expect_equal(steps_of(w)[-1], c("Run started on the Flex.", "Deck loaded (2 items).", "one"))

  w$flex$status <- "paused"
  w$flex$commands <- c(w$flex$commands, list(
    list(commandType = "comment", status = "succeeded", params = list(message = "two")),
    list(commandType = "comment", status = "succeeded", params = list(message = "three")),
    list(commandType = "waitForResume", status = "succeeded", params = list(message = "Swap the plate"))
  ))
  bridge_tick(cfg)
  expect_equal(tail(steps_of(w), 4), c("two", "More protocol comments follow; see the run log.",
                                        "Protocol paused: Swap the plate", "Run paused."))
  expect_match(w$comments[["100"]], "paused by the protocol: Swap the plate", all = FALSE)

  w$flex$status <- "blocked-by-open-door"
  bridge_tick(cfg)
  expect_match(tail(w$comments[["100"]], 1), "front door is open")
  w$flex$status <- "awaiting-recovery"
  w$flex$commands <- c(w$flex$commands, list(cmd("aspirate", "failed", well = "B1", volume = 20, error = list(detail = "No liquid"))))
  bridge_tick(cfg)
  expect_true("Failed: aspirate well B1 20 uL. No liquid" %in% steps_of(w))
  expect_match(tail(w$comments[["100"]], 1), "needs you at its touchscreen")
})

test_that("with live steps off, the steps are written at the end as before", {
  w <- fake_world()
  httr2::local_mocked_responses(fake_handler(w))
  cfg <- test_cfg(live_steps = FALSE, alerts = FALSE)
  bridge_tick(cfg)
  w$flex$status <- "succeeded"
  w$flex$commands <- list(cmd("loadLabware"), list(commandType = "comment", status = "succeeded", params = list(message = "hi")))
  bridge_tick(cfg)
  expect_equal(steps_of(w), c("Deck loaded (1 items).", "hi", "Run succeeded."))
  expect_null(w$comments)
})
