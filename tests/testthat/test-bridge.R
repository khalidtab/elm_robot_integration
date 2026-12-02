test_that("a ready experiment is sent to the robot and marked running", {
  w <- fake_world()
  httr2::local_mocked_responses(fake_handler(w))
  cfg <- test_cfg()

  state <- bridge_tick(cfg)

  exp <- w$experiments[["100"]]
  expect_equal(exp$status_title, "Running on Flex")
  expect_match(exp$tags, "flex-run:run-1")
  expect_match(exp$body, "Run run-1 created", fixed = TRUE)
  expect_match(exp$body, "press Play")
  # sample sheet reached the robot and the experiment
  csv <- utils::read.csv(text = w$flex$csv, check.names = FALSE)
  expect_equal(csv$name, c("Serum A", "Serum B"))
  expect_equal(csv$Well, c("B1", "A1"))
  expect_equal(w$flex$run_body$data$runTimeParameterFiles$samples, "file-1")
  expect_equal(w$uploads[["100"]][[1]]$comment, "Sample sheet sent to the Flex")
  # not started without the operator
  expect_false(any(grepl("actions", w$flex_log)))
  expect_equal(state[["100"]]$run_id, "run-1")
})

test_that("auto_play presses Play", {
  w <- fake_world()
  httr2::local_mocked_responses(fake_handler(w))
  bridge_tick(test_cfg(auto_play = TRUE))
  expect_true("POST runs/run-1/actions" %in% w$flex_log)
})

test_that("progress, failures and the final log are written back", {
  w <- fake_world()
  httr2::local_mocked_responses(fake_handler(w))
  cfg <- test_cfg()
  bridge_tick(cfg)

  # robot starts; two steps done, a third still running
  w$flex$status <- "running"
  w$flex$commands <- list(cmd("home"), cmd("aspirate", well = "A1", volume = 50), cmd("dispense", "running"))
  st <- bridge_tick(cfg)
  expect_match(w$experiments[["100"]]$body, "Robot status: running.", fixed = TRUE)
  expect_equal(st[["100"]]$seen, 2)

  # running step fails, run fails
  w$flex$status <- "failed"
  w$flex$errors <- list(list(errorType = "TipNotAttachedError", detail = "No tip"))
  w$flex$commands[[3]] <- cmd("dispense", "failed", well = "A1", volume = 50,
                              error = list(detail = "No tip"))
  st <- bridge_tick(cfg)

  exp <- w$experiments[["100"]]
  expect_match(exp$body, "Step failed: dispense well A1 50 uL. No tip", fixed = TRUE)
  expect_match(exp$body, "Run run-1 failed after 3 steps. Errors: No tip", fixed = TRUE)
  expect_equal(exp$status_title, "Fail")
  log <- Filter(function(u) identical(u$name, "flex_run_run-1.json"), w$uploads[["100"]])[[1]]
  expect_length(jsonlite::fromJSON(paste(log$text, collapse = "\n"))$commands$commandType, 3)
  expect_null(st[["100"]])
})

test_that("a successful run ends as Success", {
  w <- fake_world()
  httr2::local_mocked_responses(fake_handler(w))
  cfg <- test_cfg()
  bridge_tick(cfg)
  w$flex$status <- "succeeded"
  w$flex$commands <- list(cmd("home"))
  bridge_tick(cfg)
  expect_equal(w$experiments[["100"]]$status_title, "Success")
})

test_that("polling recovers the run id from the tag after a restart", {
  w <- fake_world()
  httr2::local_mocked_responses(fake_handler(w))
  cfg <- test_cfg()
  bridge_tick(cfg)
  unlink(cfg$state_file)
  w$flex$status <- "running"
  st <- bridge_tick(cfg)
  expect_equal(st[["100"]]$run_id, "run-1")
})

test_that("a broken experiment is marked failed with the reason", {
  w <- fake_world()
  w$experiments[["100"]]$items_links <- list(list(entityid = 11))
  httr2::local_mocked_responses(fake_handler(w))
  expect_message(bridge_tick(test_cfg()), "exactly one")
  exp <- w$experiments[["100"]]
  expect_equal(exp$status_title, "Fail")
  expect_match(exp$body, "Could not send to the Flex")
  expect_false(any(grepl("runs", w$flex_log)))
})

test_that("the picker's helper creates a ready experiment with links", {
  w <- fake_world()
  w$experiments <- list()
  httr2::local_mocked_responses(fake_handler(w))
  id <- elab_prepare_experiment(test_cfg(), "My run", 10, c(11, 12))
  exp <- w$experiments[[as.character(id)]]
  expect_equal(exp$title, "My run")
  expect_equal(exp$status_title, "Ready for Flex")
  expect_equal(elmflex:::elab_linked_item_ids(exp), c(10L, 11L, 12L))
})

test_that("command paging fetches everything", {
  w <- fake_world()
  w$flex$commands <- rep(list(cmd("home")), 450)
  httr2::local_mocked_responses(fake_handler(w))
  expect_length(flex_run_commands(test_cfg(), "run-1"), 450)
  expect_length(flex_run_commands(test_cfg(), "run-1", from = 440), 10)
})
