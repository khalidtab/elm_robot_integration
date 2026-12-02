# Pre-run checks, deck setup sheet and the custom labware library.

sheet <- function(wells, names = paste("S", seq_along(wells)), volume = NULL) {
  d <- data.frame(elab_id = seq_along(wells), name = names, Well = wells, stringsAsFactors = FALSE)
  if (!is.null(volume)) d[["Volume (uL)"]] <- volume
  d
}

test_that("the sample sheet check finds duplicate and impossible wells and bad volumes", {
  d <- sheet(c("A1", "A1", "Z9", "B2"), c("a", "b", "c", "d"), volume = c("20", "x", "", "-5"))
  attr(d, "auto_wells") <- "B2"
  ch <- check_sample_sheet(d)
  expect_equal(ch$Result[ch$Check == "Duplicate wells"], "problem")
  expect_match(ch$Detail[ch$Check == "Duplicate wells"], "A1 (a, b)", fixed = TRUE)
  expect_match(ch$Detail[ch$Check == "Well names"], "Z9")
  expect_equal(ch$Result[ch$Check == "Missing wells"], "warning")
  expect_match(ch$Detail[ch$Check == "Volume (uL)" & ch$Result == "problem"], "b, d")
  expect_match(ch$Detail[ch$Check == "Volume (uL)" & ch$Result == "warning"], "c")
  expect_false(attr(prerun_checks(d), "ok"))
  expect_true(attr(prerun_checks(sheet(c("A1", "B1"))), "ok"))
})

test_that("the analysis check catches pipette, tip, well and tip-count limits", {
  def96 <- elmflex:::sim_definition("nest_96_wellplate_200ul_flat")
  an <- list(
    errors = list(),
    pipettes = list(list(id = "p", pipetteName = "flex_1channel_50", mount = "left")),
    labware = list(
      list(id = "t", loadName = "opentrons_flex_96_tiprack_50ul", location = list(slotName = "B2")),
      list(id = "s", loadName = "nest_96_wellplate_200ul_flat", displayName = "Samples", location = list(slotName = "C2")),
      list(id = "d", loadName = "nest_96_wellplate_200ul_flat", displayName = "Dest", location = list(slotName = "D2"))
    ),
    commands = c(
      list(list(commandType = "loadLabware", result = list(labwareId = "s", definition = def96))),
      list(list(commandType = "pickUpTip", params = list(pipetteId = "p", labwareId = "t", wellName = "A1"))),
      list(list(commandType = "aspirate", params = list(pipetteId = "p", labwareId = "s", wellName = "A1", volume = 60))),
      list(list(commandType = "aspirate", params = list(pipetteId = "p", labwareId = "s", wellName = "A1", volume = 0.5))),
      rep(list(list(commandType = "dispense", params = list(pipetteId = "p", labwareId = "d", wellName = "B1", volume = 45))), 5)
    )
  )
  ch <- check_analysis(an, sheet(c("A1", "Q30")))
  expect_match(ch$Detail[ch$Check == "Volumes" & ch$Result == "problem"], "60 uL from A1: more than the flex_1channel_50's 50 uL")
  expect_match(ch$Detail[ch$Check == "Volumes" & ch$Result == "warning"], "0.5 uL from A1: below")
  expect_match(ch$Detail[ch$Check == "Well volumes"], "B1 of Dest (holds 200 uL)", fixed = TRUE)
  expect_match(ch$Detail[ch$Check == "Wells on the plate"], "Q30")
  expect_equal(ch$Result[ch$Check == "Tips"], "ok")

  an$commands <- c(an$commands, rep(list(list(commandType = "pickUpTip", params = list(pipetteId = "p", labwareId = "t"))), 96))
  an$errors <- list(list(errorType = "OutOfTipsError", detail = "No more tips"))
  ch <- check_analysis(an, sheet("A1"))
  expect_equal(ch$Result[ch$Check == "Tips"], "problem")
  expect_match(ch$Detail[ch$Check == "Robot analysis"], "OutOfTipsError: No more tips")

  ch <- check_analysis(NULL, sheet("A1"))
  expect_equal(ch$Result, "warning")
})

test_that("pipette and labware volumes are read from names", {
  expect_equal(elmflex:::pipette_limits("flex_8channel_1000")[["max"]], 1000)
  expect_equal(elmflex:::pipette_limits("flex_1channel_50")[["min"]], 1)
  expect_equal(elmflex:::pipette_limits("p300_single_gen2")[["min"]], 20)
  expect_equal(elmflex:::volume_from_name("nest_12_reservoir_15ml"), 15000)
  expect_equal(elmflex:::volume_from_name("opentrons_24_tuberack_eppendorf_1.5ml_safelock_snapcap"), 1500)
})

test_that("an experiment with two samples in one well goes back to the student", {
  w <- fake_world()
  w$items[["11"]]$metadata <- '{"extra_fields":{"Well":{"type":"text","value":"A1"}}}'
  httr2::local_mocked_responses(fake_handler(w))
  cfg <- test_cfg()
  suppressMessages(bridge_tick(cfg))
  exp <- w$experiments[["100"]]
  expect_equal(exp$status_title, "Need to be redone")
  expect_match(exp$body, "Two samples share a well: A1 (Serum A, Serum B)", fixed = TRUE)
  expect_match(w$comments[["100"]], "was not sent to the Flex")
  expect_false(any(grepl("runs|dataFiles|protocols", w$flex_log)))
})

test_that("practice: too much liquid is stopped by the robot analysis, before a run is made", {
  s <- sim_world()
  s$w$items[["11"]]$metadata <- '{"extra_fields":{"Volume (uL)":{"type":"number","value":"500"}}}'
  cfg <- test_cfg(flex_host = "simulator")
  suppressMessages(bridge_tick(cfg))
  exp <- s$w$experiments[["100"]]
  expect_equal(exp$status_title, "Need to be redone")
  expect_match(exp$body, "Too much liquid for well B1 of Destination (holds 200 uL)", fixed = TRUE)
  expect_length(s$sim$runs, 0)
  expect_length(s$sim$protocols, 1)
})

test_that("a deck setup sheet and plate map are attached before Play", {
  s <- sim_world()
  cfg <- test_cfg(flex_host = "simulator")
  bridge_tick(cfg)
  exp <- s$w$experiments[["100"]]
  expect_match(exp$body, "<h3>Deck setup</h3>", fixed = TRUE)
  expect_match(exp$body, "<th>C</th><td></td><td>Samples (nest_96_wellplate_200ul_flat)</td>", fixed = TRUE)
  expect_match(exp$body, "<th>A</th><td>Serum B</td>", fixed = TRUE)
  sheet <- Filter(function(u) grepl("deck_setup.html$", u$name), s$w$uploads[["100"]])[[1]]
  html <- paste(sheet$text, collapse = "\n")
  expect_match(html, "Before you press Play")
  expect_match(html, "opentrons_flex_96_tiprack_200ul")
  expect_equal(s$w$steps[["100"]][[1]]$finished, FALSE)
})

test_that("deck_layout reads the protocol code when there is no analysis", {
  src <- readLines(system.file("protocols/sample_transfer.py", package = "elmflex"))
  l <- deck_layout(NULL, src)
  expect_equal(l$labware$Slot, c("B2", "C2", "D2"))
  expect_equal(l$from, "protocol code")
  expect_equal(l$pipettes$Pipette, "flex_1channel_1000")
})

custom_def <- function(load_name = "lab_rack_24_tube_1500ul") {
  wells <- paste0(rep(LETTERS[1:4], 6), rep(1:6, each = 4))
  list(namespace = "custom_beta", version = 1, brand = list(brand = "Lab"),
       metadata = list(displayName = "Lab 24 tube rack"), parameters = list(loadName = load_name, isTiprack = FALSE),
       wells = stats::setNames(lapply(wells, function(x) list(totalLiquidVolume = 1500)), wells))
}

test_that("custom labware is imported once, versioned, and sent with protocols that use it", {
  w <- fake_world()
  httr2::local_mocked_responses(fake_handler(w))
  dir <- tempfile("labware-"); dir.create(dir)
  f <- file.path(dir, "lab_rack.json")
  jsonlite::write_json(custom_def(), f, auto_unbox = TRUE)
  cfg <- test_cfg(labware_dir = dir)
  done <- suppressMessages(labware_sync(cfg))
  expect_equal(done$action, "created")
  it <- Filter(function(i) identical(i$category_title, "Flex labware"), w$items)[[1]]
  expect_equal(extra_fields(it$metadata)[["Well volume (uL)"]], "1500")
  expect_length(suppressMessages(labware_sync(cfg)), 4)
  expect_equal(nrow(suppressMessages(labware_sync(cfg))), 0)
  d <- custom_def(); d$version <- 2
  jsonlite::write_json(d, f, auto_unbox = TRUE)
  expect_equal(suppressMessages(labware_sync(cfg))$version, 2L)

  # the protocol item's file mentions the load name
  w$item_uploads[["10"]] <- list(list(id = 7, real_name = "transfer.py",
                                      text = "rack = protocol.load_labware('lab_rack_24_tube_1500ul', 'C1')"))
  suppressMessages(bridge_tick(cfg))
  expect_equal(unname(w$flex$protocol_files), c("transfer.py", "lab_rack.json"))
  expect_equal(jsonlite::fromJSON(w$flex$protocol_rtp), list(samples = "file-1"))
  expect_match(w$experiments[["100"]]$body, "Custom labware sent with the protocol: lab_rack.json")
})
