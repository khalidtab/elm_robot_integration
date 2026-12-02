# The simulated Flex answers the bridge's robot calls; eLabFTW is the fake.

sim_world <- function(...) {
  w <- fake_world()
  w$experiments[["100"]]$items_links <- list(list(entityid = 10), list(entityid = 11), list(entityid = 12))
  sim <- flex_simulator(play_after = 10, step_seconds = 1, ...)
  t <- 1e6
  sim$clock <- function() t
  fake <- fake_handler(w)
  httr2::local_mocked_responses(function(req) sim$handler(req) %||% fake(req), env = parent.frame())
  list(w = w, sim = sim, at = function(x) t <<- 1e6 + x)
}

test_that("a practice run goes from Ready to Success with progress written back", {
  s <- sim_world()
  cfg <- test_cfg(flex_host = "simulator")
  expect_true(is_simulated(cfg))

  bridge_tick(cfg)
  exp <- s$w$experiments[["100"]]
  expect_equal(exp$status_title, "Running on Flex")
  expect_match(exp$tags, "flex-run:sim-run-")
  run <- s$sim$runs[[1]]
  expect_equal(sum(vapply(run$steps, function(x) x$commandType == "aspirate", TRUE)), 2)

  expect_match(exp$body, "PRACTICE MODE", fixed = TRUE)
  s$at(5) # waiting for Play
  bridge_tick(cfg)
  expect_false(grepl("Robot status", s$w$experiments[["100"]]$body))

  s$at(15) # simulated operator pressed Play at 10 s
  bridge_tick(cfg)
  expect_match(s$w$experiments[["100"]]$body, "Robot status: running.", fixed = TRUE)

  s$at(500)
  bridge_tick(cfg)
  exp <- s$w$experiments[["100"]]
  expect_equal(exp$status_title, "Success")
  expect_match(exp$body, "succeeded after 14 steps", fixed = TRUE)
  # run record used the simulated instruments and the protocol's deck
  log <- jsonlite::fromJSON(paste(s$w$uploads[["100"]][[2]]$text, collapse = "\n"))
  expect_equal(log$run$status, "succeeded")
  expect_true("dispense" %in% log$commands$commandType)
})

test_that("a sample called FAIL makes the practice run fail", {
  s <- sim_world()
  s$w$items[["12"]]$title <- "Serum FAIL"
  cfg <- test_cfg(flex_host = "simulator")
  bridge_tick(cfg)
  s$at(500)
  bridge_tick(cfg)
  exp <- s$w$experiments[["100"]]
  expect_equal(exp$status_title, "Fail")
  expect_match(exp$body, "Simulated error: no liquid detected in well A1.", fixed = TRUE)
})

test_that("auto_play starts at once and Play is accepted", {
  s <- sim_world()
  s$sim$play_after <- NA
  cfg <- test_cfg(flex_host = "simulator", auto_play = TRUE)
  bridge_tick(cfg)
  s$at(1.5)
  expect_equal(with_flex_simulator(flex_run(cfg, s$sim$runs[[1]]$id)$status, s$sim), "running")
})

test_that("the simulator reads the deck from the protocol source", {
  src <- readLines(system.file("protocols/sample_transfer.py", package = "elmflex"))
  d <- elmflex:::sim_deck(src)
  expect_equal(vapply(d$labware, function(l) l$location$slotName, ""), c("B2", "C2", "D2"))
  expect_equal(d$labware[[2]]$displayName, "Samples")
  expect_equal(d$pipettes[[1]]$mount, "left")
})

test_that("simulated runs survive a bridge restart", {
  f <- tempfile(fileext = ".rds")
  a <- flex_simulator(state_file = f)
  a$clock <- function() 0
  cfg <- test_cfg(flex_host = "simulator")
  httr2::local_mocked_responses(a$handler)
  p <- tempfile(fileext = ".py"); writeLines("load_labware('x', 'C2')", p)
  csv <- tempfile(fileext = ".csv"); writeLines(c("elab_id,name,Well", "1,a,A1"), csv)
  fid <- flex_upload_csv(cfg, csv)
  run <- flex_create_run(cfg, flex_upload_protocol(cfg, p, fid), fid)
  b <- flex_simulator(state_file = f)
  expect_true(run %in% names(b$runs))
})

test_that("health and robot status work in practice mode", {
  cfg <- test_cfg(flex_host = "simulator")
  with_flex_simulator({
    expect_equal(flex_health(cfg)$name, "Simulated Flex")
    expect_length(flex_instruments(cfg), 1)
  })
})
