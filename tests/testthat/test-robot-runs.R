# Runs started on the robot (touchscreen or Opentrons App) get an experiment.

robot_exps <- function(w) Filter(function(e) grepl("robot-started", e$tags %||% ""), w$experiments)

test_that("a run started on the robot gets an experiment that is followed to the end", {
  s <- sim_world()
  s$w$experiments[["100"]]$status_title <- "Success" # nothing to send
  s$w$items[["10"]]$title <- "eLabFTW sample transfer (example)"
  s$w$categories <- list(list(id = 1, title = "Flex protocol"), list(id = 2, title = "Sample"))
  cfg <- test_cfg(flex_host = "simulator", equipment = FALSE, capture_robot_runs = TRUE)
  # The protocol's template, with the students' how-to.
  s$w$templates <- list("60" = list(
    id = 60, title = "Flex: eLabFTW sample transfer (example)", links = list(list(entityid = 10)),
    body = paste0("<h2>From template</h2>", template_howto_html(cfg), "<p>end</p>"),
    metadata = set_extra_fields(NULL, list("Flex protocol item" = list(type = "number", value = "10")))
  ))

  # A run that was on the robot before the bridge looked is left alone.
  old <- sim_touchscreen_run(s$sim, data.frame(name = "Old", Well = "A1"))
  suppressMessages(bridge_tick(cfg))
  expect_length(robot_exps(s$w), 0)

  rid <- sim_touchscreen_run(s$sim, data.frame(elab_id = c(11L, 12L), name = c("Serum A", "Serum B"),
                                              Well = c("A1", "A2"), "Volume (uL)" = "20", check.names = FALSE))
  s$at(2)
  suppressMessages(bridge_tick(cfg))
  ex <- robot_exps(s$w)
  expect_length(ex, 1)
  e <- ex[[1]]
  expect_match(e$title, "^Robot run: eLabFTW sample transfer \\(example\\)")
  expect_match(e$tags, paste0("flex-run:", rid), fixed = TRUE)
  expect_equal(e$status_title, "Running on Flex")
  linked <- vapply(e$items_links, function(l) as.integer(l$entityid), 1L)
  expect_setequal(linked, c(10L, 11L, 12L))
  expect_match(e$body, "started on the robot", fixed = TRUE)
  expect_false(grepl("How to run this on the Flex", e$body, fixed = TRUE))
  expect_match(e$body, "<h2>From template</h2>", fixed = TRUE)
  ups <- vapply(s$w$uploads[[as.character(e$id)]], `[[`, "", "name")
  expect_true("samples_from_touchscreen.csv" %in% ups)

  # Not made twice.
  s$at(4)
  suppressMessages(bridge_tick(cfg))
  expect_length(robot_exps(s$w), 1)

  s$at(500)
  suppressMessages(bridge_tick(cfg))
  e <- s$w$experiments[[as.character(e$id)]]
  expect_equal(e$status_title, "Success")
  expect_match(e$body, "succeeded after", fixed = TRUE)
  expect_true(any(grepl("^flex_run_", vapply(s$w$uploads[[as.character(e$id)]], `[[`, "", "name"))))
  expect_length(robot_exps(s$w), 1)
})

test_that("runs the bridge started itself are never taken for robot-started ones", {
  s <- sim_world()
  cfg <- test_cfg(flex_host = "simulator", equipment = FALSE, capture_robot_runs = TRUE)
  for (t in c(0, 15, 30, 500, 600)) {
    s$at(t)
    suppressMessages(bridge_tick(cfg))
  }
  expect_equal(s$w$experiments[["100"]]$status_title, "Success")
  expect_length(robot_exps(s$w), 0)
})

test_that("an idle run (not started yet) is not recorded until it starts", {
  s <- sim_world()
  s$w$experiments[["100"]]$status_title <- "Success"
  cfg <- test_cfg(flex_host = "simulator", equipment = FALSE, capture_robot_runs = TRUE)
  suppressMessages(bridge_tick(cfg))
  rid <- sim_touchscreen_run(s$sim, data.frame(name = "X", Well = "A1"))
  s$sim$runs[[rid]]$play_at <- 1e6 + 100
  suppressMessages(bridge_tick(cfg))
  expect_length(robot_exps(s$w), 0)
  s$at(101)
  suppressMessages(bridge_tick(cfg))
  expect_length(robot_exps(s$w), 1)
  # On by default for the bridge.
  expect_true(bridge_config(elab_url = "https://x", elab_key = "k", flex_host = "simulator")$capture_robot_runs)
})

test_that("practice_robot_run asks the practice robot for a touchscreen run", {
  w <- fake_world()
  w$items[["11"]]$metadata <- '{"extra_fields":{"Barcode":{"type":"text","value":"PRACTICE-001"}}}'
  w$items[["12"]]$metadata <- '{"extra_fields":{"Barcode":{"type":"text","value":"PRACTICE-002"}}}'
  cfg <- test_cfg(flex_host = "simulator")
  sim <- flex_simulator(state_file = simulator_state_file(cfg))
  fake <- fake_handler(w)
  httr2::local_mocked_responses(function(req) sim$handler(req) %||% fake(req))
  samples <- suppressMessages(practice_robot_run(cfg, n = 2))
  expect_equal(samples$elab_id, c(11L, 12L))
  expect_true(file.exists(touchscreen_request_file(simulator_state_file(cfg))))
  runs <- flex_runs(cfg)
  expect_length(runs, 1)
  expect_false(file.exists(touchscreen_request_file(simulator_state_file(cfg))))
  expect_error(suppressMessages(practice_robot_run(cfg, n = 3)), "PRACTICE-003")
})
