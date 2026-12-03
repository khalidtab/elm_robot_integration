# Lock and timestamp, consumables, plate reader results and the run log.

finish_practice_run <- function(s, cfg) {
  bridge_tick(cfg)
  s$at(500)
  suppressMessages(bridge_tick(cfg))
  s$w$experiments[["100"]]
}

test_that("a finished experiment is timestamped, then locked, and takes no more changes", {
  s <- sim_world()
  cfg <- test_cfg(flex_host = "simulator")
  exp <- finish_practice_run(s, cfg)
  expect_equal(exp$status_title, "Success")
  expect_equal(s$w$actions, c("100 timestamp", "100 lock"))
  expect_equal(exp$locked, 1L)
  # eLabFTW would let the bridge (the locker) write; the bridge refuses itself
  expect_error(elab_append_body(cfg, 100, "<p>late</p>"), "locked")
  s$w$experiments[["100"]]$status_title <- "Stop Flex"
  suppressMessages(bridge_tick(cfg))
  expect_null(s$w$locked_writes)
  f <- extra_fields(exp$metadata)
  expect_equal(f[["Outcome"]], "succeeded")
  expect_equal(f[["Tips used"]], "2")
})

test_that("a failed timestamp is noted and the experiment is still locked", {
  s <- sim_world()
  s$w$no_tsa <- TRUE
  exp <- finish_practice_run(s, test_cfg(flex_host = "simulator"))
  expect_match(exp$body, "No trusted timestamp: No timestamp authority configured.", fixed = TRUE)
  expect_equal(exp$locked, 1L)
})

test_that("lock and timestamp can be turned off", {
  s <- sim_world()
  exp <- finish_practice_run(s, test_cfg(flex_host = "simulator", lock_after = FALSE, timestamp_after = FALSE))
  expect_null(s$w$actions)
  expect_null(exp$locked)
})

consumable <- function(w, id, title, load_name, stock, by = NULL, reorder = NULL) {
  f <- list("Load name" = list(type = "text", value = load_name), "In stock" = list(type = "number", value = stock))
  if (!is.null(by)) f[["Count by"]] <- list(type = "select", value = by)
  if (!is.null(reorder)) f[["Reorder at"]] <- list(type = "number", value = reorder)
  w$items[[id]] <- list(id = as.integer(id), title = title, category_title = "Consumables",
                        metadata = set_extra_fields(NULL, f), body = "")
}

test_that("practice runs count down practice tips and plates, and warn when stock is low", {
  s <- sim_world()
  consumable(s$w, "50", "Practice tips 200 uL", "opentrons_flex_96_tiprack_200ul", "193", "tip", "192")
  consumable(s$w, "51", "Practice 96-well plates", "nest_96_wellplate_200ul_flat", "20", "labware", "5")
  consumable(s$w, "52", "Tips 200 uL", "opentrons_flex_96_tiprack_200ul", "960")
  exp <- finish_practice_run(s, test_cfg(flex_host = "simulator"))
  stock <- function(id) extra_fields(s$w$items[[id]]$metadata)[["In stock"]]
  expect_equal(stock("50"), "191")
  expect_equal(stock("51"), "18") # source and destination plate
  expect_equal(stock("52"), "960") # real stock is left alone by practice runs
  expect_match(exp$body, "<h3>Consumables used</h3>", fixed = TRUE)
  expect_match(tail(s$w$comments[["100"]], 1), "Running low: Practice tips 200 uL (191 left)", fixed = TRUE)
})

test_that("consumables_used counts tips per rack and labware only when the run did something", {
  run <- list(labware = list(list(id = "t", loadName = "tiprack_200ul"), list(id = "p", loadName = "plate_96")))
  cmds <- list(cmd("loadLabware"), list(commandType = "pickUpTip", status = "succeeded", params = list(labwareId = "t")))
  u <- consumables_used(run, cmds)
  expect_equal(u$tips, c(1L, 0L))
  expect_equal(u$labware, c(1L, 1L))
  expect_equal(consumables_used(run, cmds[1])$labware, c(0L, 0L))
})

test_that("plate reader files are read as grids or as tables", {
  f <- tempfile(fileext = ".csv")
  writeLines(c("Plate 1", "Wavelength 450 nm", ",1,2,3", "A,0.1,0.2,", "B,,0.4,0.5", "", "Wavelength 600 nm",
               ",1,2,3", "A,1,2,3", "B,4,5,6"), f)
  d <- read_plate_file(f)
  expect_equal(unique(d$Measure), c("Wavelength 450 nm", "Wavelength 600 nm"))
  expect_equal(d$Value[d$Well == "B3" & d$Measure == "Wavelength 450 nm"], 0.5)
  expect_equal(nrow(d), 10)
  g <- tempfile(fileext = ".txt")
  writeLines(c("Reader export", "Well\tOD600\tNote", "A01\t0,51\tok", "H12\t1.2\t"), g)
  d <- read_plate_file(g)
  expect_equal(d$Well, c("A1", "H12"))
  expect_equal(d$Value, c(0.51, 1.2))
})

test_that("practice: the simulated plate reader's values go back to each sample", {
  s <- sim_world()
  exp <- finish_practice_run(s, test_cfg(flex_host = "simulator"))
  expect_match(exp$body, "<h3>Plate reader results</h3>", fixed = TRUE)
  f <- extra_fields(s$w$items[["11"]]$metadata)
  expect_true(is.numeric(as.numeric(f[["Absorbance 450 nm"]])))
  expect_match(f[["Results from"]], "^Experiment 100 ")
  expect_match(s$w$items[["12"]]$body, "Experiment 100 (Plate 1), well A1: Absorbance 450 nm = ", fixed = TRUE)
  expect_match(tail(s$w$comments[["100"]], 1), "Plate reader results were added")
  # The robot's output file is attached once, not again by the import.
  names <- vapply(s$w$uploads[["100"]], `[[`, "", "name")
  expect_equal(sum(grepl("plate_reader", names)), 1)
})

test_that("results arriving after the lock go into a linked results experiment", {
  s <- sim_world(plate_reader = FALSE)
  cfg <- test_cfg(flex_host = "simulator", results_dir = tempfile("reader-"))
  exp <- finish_practice_run(s, cfg)
  expect_equal(exp$locked, 1L)
  path <- practice_results_file(cfg, 100)
  expect_match(basename(path), "experiment_100_plate_reader.csv")
  st <- suppressMessages(results_watch(cfg, list()))
  new <- s$w$experiments[[length(s$w$experiments)]]
  expect_match(new$title, "Results: Plate 1")
  expect_match(new$body, "Plate reader results")
  expect_equal(new$experiments_links[[1]]$entityid, 100L)
  expect_equal(new$locked, 1L)
  expect_match(tail(s$w$comments[["100"]], 1), sprintf("results are in experiment %s", new$id))
  # each file once: moved to imported/, and even with the state lost and
  # the file put back, no second results experiment is made
  expect_false(file.exists(path))
  expect_true(file.exists(file.path(cfg$results_dir, "imported", basename(path))))
  n <- length(s$w$experiments)
  suppressMessages(results_watch(cfg, st))
  file.copy(file.path(cfg$results_dir, "imported", basename(path)), path)
  suppressMessages(results_watch(cfg, list()))
  expect_length(s$w$experiments, n)
})

test_that("a reader file named with a plate barcode finds its experiment", {
  w <- fake_world()
  w$experiments[["100"]]$metadata <- set_extra_fields(NULL, list("Plate barcode" = list(type = "text", value = "PL0042")))
  httr2::local_mocked_responses(fake_handler(w))
  expect_equal(elmflex:::results_match(test_cfg(), "/x/2026-12-02_PL0042_abs.csv"), 100L)
  expect_true(is.na(elmflex:::results_match(test_cfg(), "/x/unrelated.csv")))
})

test_that("finished runs are logged and summarised for the dashboard", {
  s <- sim_world()
  s$w$items[["12"]]$title <- "Serum FAIL"
  cfg <- test_cfg(flex_host = "simulator")
  finish_practice_run(s, cfg)
  runs <- runs_log(cfg)
  expect_equal(nrow(runs), 1)
  expect_equal(runs$outcome, "failed")
  expect_true(runs$practice)
  expect_equal(runs$protocol, "Transfer protocol")
  sm <- runs_summary(runs, "protocol")
  expect_equal(sm$failure_rate, 100)
  # stopped runs are not failures
  runs <- rbind(runs, transform(runs, outcome = "stopped"), transform(runs, outcome = "succeeded"))
  sm <- runs_summary(runs, "protocol")
  expect_equal(c(sm$failure_rate, sm$stop_rate), c(50, 33.3))
  expect_equal(nrow(runs_summary(runs_log(path = tempfile()), "owner")), 0)
})

test_that("only current uploads are used although latest_upload_id names the newest of all", {
  w <- fake_world()
  httr2::local_mocked_responses(fake_handler(w))
  cfg <- test_cfg()
  suppressMessages(bridge_tick(cfg)) # sample sheet, then deck sheet
  expect_equal(nrow(elmflex:::sample_sheet_of(cfg, 100)), 2)
  ups <- elab_uploads(cfg, "experiments", 100, current = TRUE)
  expect_length(ups, 2)
})

test_that("barcode searches quote field names with spaces", {
  expect_equal(elmflex:::extrafield_query("Plate barcode", "P1"), 'extrafield:"Plate barcode":P1')
})

test_that("writing run fields keeps the field's own description", {
  w <- fake_world()
  w$experiments[["100"]]$metadata <- set_extra_fields(NULL, list(
    "Plate barcode" = list(type = "text", value = "", description = "Scan the plate")))
  httr2::local_mocked_responses(fake_handler(w))
  elab_set_experiment_fields(test_cfg(), 100, list("Plate barcode" = list(type = "text", value = "PL1")))
  f <- elmflex:::parse_metadata(w$experiments[["100"]]$metadata)$extra_fields[["Plate barcode"]]
  expect_equal(f$value, "PL1")
  expect_equal(f$description, "Scan the plate")
})
