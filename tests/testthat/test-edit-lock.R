test_that("a ready experiment open in edit mode waits, untouched, until it is closed", {
  w <- fake_world()
  w$locked <- list("100" = "Practice Student")
  httr2::local_mocked_responses(fake_handler(w))
  cfg <- test_cfg()

  msgs <- character()
  withCallingHandlers({
    bridge_tick(cfg)
    bridge_tick(cfg)
  }, message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") })
  expect_equal(sum(grepl("waiting for Practice Student to leave edit mode", msgs)), 1)
  exp <- w$experiments[["100"]]
  expect_equal(exp$status_title, "Ready for Flex")
  expect_null(exp$tags)
  expect_length(w$uploads[["100"]], 0)
  expect_false(any(grepl("runs|dataFiles|protocols", w$flex_log)))

  w$locked <- list()
  bridge_tick(cfg)
  exp <- w$experiments[["100"]]
  expect_equal(exp$status_title, "Running on Flex")
  expect_equal(lengths(regmatches(exp$tags, gregexpr("flex-run:", exp$tags))), 1)
  expect_length(w$uploads[["100"]], 2) # sample sheet and deck setup sheet
})

test_that("the end of a run waits for the lock instead of repeating uploads", {
  w <- fake_world()
  httr2::local_mocked_responses(fake_handler(w))
  cfg <- test_cfg()
  bridge_tick(cfg)
  w$flex$status <- "succeeded"
  w$flex$commands <- list(cmd("home"))
  w$locked <- list("100" = "Practice Student")
  suppressMessages({ bridge_tick(cfg); bridge_tick(cfg) })
  expect_length(w$uploads[["100"]], 2)
  expect_equal(w$experiments[["100"]]$status_title, "Running on Flex")
  w$locked <- list()
  bridge_tick(cfg)
  expect_equal(w$experiments[["100"]]$status_title, "Success")
  expect_equal(sum(vapply(w$uploads[["100"]], function(u) grepl("^flex_run_", u$name), TRUE)), 1)
})

test_that("lock messages are parsed", {
  expect_equal(elmflex:::lock_holder("This entry is being edited by Practice Student."), "Practice Student")
  expect_true(is.na(elmflex:::lock_holder("Incorrect content-type header.")))
})
