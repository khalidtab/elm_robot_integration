fake_analysis <- function() {
  list(
    status = "completed", robotType = "OT-3 Standard",
    metadata = list(protocolName = "Serum transfer", author = "Khaled", apiLevel = "2.20"),
    pipettes = list(list(id = "p1", mount = "left", pipetteName = "flex_1channel_1000")),
    labware = list(
      list(id = "l1", loadName = "nest_96_wellplate_200ul_flat", displayName = "Samples", location = list(slotName = "C2")),
      list(id = "l2", loadName = "opentrons_flex_96_tiprack_200ul", location = list(slotName = "B2"))
    ),
    modules = list(),
    runTimeParameters = list(
      list(displayName = "Sample volume", variableName = "volume", type = "float", default = 50, min = 1, max = 200),
      list(displayName = "Mix after", variableName = "mix", type = "bool", default = TRUE),
      list(displayName = "Plate type", variableName = "plate", type = "str", default = "flat",
           choices = list(list(displayName = "Flat", value = "flat"), list(displayName = "Round", value = "round"))),
      list(displayName = "Sample sheet", variableName = "samples", type = "csv_file")
    )
  )
}

app_folder <- function(analysis = fake_analysis()) {
  dir <- tempfile("protocols-")
  dir.create(file.path(dir, "key-1", "src"), recursive = TRUE)
  dir.create(file.path(dir, "key-1", "analysis"))
  writeLines("metadata = {'protocolName': 'Serum transfer'}\n# v1", file.path(dir, "key-1", "src", "serum.py"))
  if (!is.null(analysis)) jsonlite::write_json(analysis, file.path(dir, "key-1", "analysis", "1.json"), auto_unbox = TRUE)
  dir
}

protocol_item <- function(w) {
  hit <- Filter(function(i) identical(extra_fields(i$metadata)[["Protocol file"]], "serum.py"), w$items)
  hit[[1]]
}

test_that("a protocol in the App folder becomes a Resource with parameter fields and a template", {
  w <- fake_world()
  httr2::local_mocked_responses(fake_handler(w))
  dir <- app_folder()
  cfg <- test_cfg(protocols_dir = dir)

  res <- protocol_sync(cfg)
  expect_equal(res$action, "created")
  it <- protocol_item(w)
  expect_equal(it$title, "Serum transfer")
  expect_equal(it$category_title, "Flex protocol")
  ef <- extra_fields(it$metadata)
  expect_equal(ef[["Version"]], "1")
  expect_equal(ef[["Sample volume"]], "50")
  expect_equal(ef[["Mix after"]], "on")
  expect_equal(ef[["Plate type"]], "flat")
  expect_null(ef[["Sample sheet"]]) # the CSV parameter is the bridge's job
  expect_match(it$body, "flex_1channel_1000")
  expect_match(it$body, "Version 1 imported")
  expect_equal(w$item_uploads[[as.character(it$id)]][[1]]$real_name, "serum.py")
  expect_false(grepl("<!--", it$body, fixed = TRUE))

  tpl <- w$templates[[1]]
  expect_equal(tpl$title, "Flex: Serum transfer")
  expect_equal(tpl$links[[1]]$entityid, as.integer(it$id))
  expect_equal(fields_to_params(tpl$metadata), list(volume = 50, mix = TRUE, plate = "flat"))

  # unchanged file: nothing happens
  expect_equal(nrow(protocol_sync(cfg)), 0)

  # edited file: new version, attachment replaced, history kept
  writeLines("metadata = {'protocolName': 'Serum transfer'}\n# v2", file.path(dir, "key-1", "src", "serum.py"))
  res <- protocol_sync(cfg)
  expect_equal(res$action, "updated")
  expect_equal(res$version, 2L)
  it <- protocol_item(w)
  expect_equal(extra_fields(it$metadata)[["Version"]], "2")
  expect_match(it$body, "Version 1 imported.*Version 2 imported")
  ups <- w$item_uploads[[as.character(it$id)]]
  expect_length(ups, 2) # eLabFTW keeps the replaced file
  expect_equal(current_uploads(ups)[[1]]$text[2], "# v2")
  expect_equal(ups[[1]]$text[2], "# v1")
  expect_length(w$templates, 1)

  # a third version still keeps the whole history and replaces the current file
  writeLines("metadata = {'protocolName': 'Serum transfer'}\n# v3", file.path(dir, "key-1", "src", "serum.py"))
  protocol_sync(cfg)
  it <- protocol_item(w)
  expect_match(it$body, "Version 1 imported.*Version 2 imported.*Version 3 imported")
  ups <- w$item_uploads[[as.character(it$id)]]
  expect_length(current_uploads(ups), 1)
  expect_equal(current_uploads(ups)[[1]]$text[2], "# v3")
  expect_length(w$templates, 1)

  # the bridge downloads the current version, not the first one
  path <- elab_download_item_file(cfg, it$id, "\\.py$", tempdir())
  expect_equal(readLines(path, warn = FALSE)[2], "# v3")
})

test_that("without an App analysis the robot's analysis is used", {
  w <- fake_world()
  w$flex$protocols <- list(list(id = "proto-9", files = list(list(name = "serum.py", role = "main"))))
  w$flex$analysis <- fake_analysis()
  httr2::local_mocked_responses(fake_handler(w))
  protocol_sync(test_cfg(protocols_dir = app_folder(analysis = NULL), make_templates = FALSE))
  expect_equal(extra_fields(protocol_item(w)$metadata)[["Sample volume"]], "50")
  expect_true("GET protocols/proto-9/analyses" %in% w$flex_log)
})

test_that("parameter fields are read back with the robot's types", {
  md <- set_extra_fields(NULL, params_to_fields(fake_analysis()$runTimeParameters))
  md <- jsonlite::fromJSON(md, simplifyVector = FALSE)
  md$extra_fields[["Sample volume"]]$value <- "12.5"
  md$extra_fields[["Mix after"]]$value <- ""
  md$extra_fields[["Plate type"]]$value <- "round"
  expect_equal(fields_to_params(md), list(volume = 12.5, mix = FALSE, plate = "round"))
})

test_that("set_extra_fields keeps other fields and groups parameters", {
  md <- '{"extra_fields":{"Owner":{"type":"text","value":"K"},"Old":{"type":"number","value":"1","description":"Flex runtime parameter `old` (int, default 1)."}}}'
  out <- set_extra_fields(md, list(New = list(type = "text", value = "x")), group = "Flex parameters", drop = elmflex:::is_param_field)
  out <- jsonlite::fromJSON(out, simplifyVector = FALSE)
  expect_setequal(names(out$extra_fields), c("Owner", "New"))
  expect_equal(out$elabftw$extra_fields_groups[[1]]$name, "Flex parameters")
  expect_equal(out$extra_fields$New$group_id, 1)
})

full_run_commands <- function() {
  list(
    list(commandType = "loadLabware", status = "succeeded", completedAt = "2026-12-02T10:00:05Z",
         params = list(loadName = "nest_96_wellplate_200ul_flat", displayName = "Samples", location = list(slotName = "C2")),
         result = list(labwareId = "src")),
    list(commandType = "comment", status = "succeeded", completedAt = "2026-12-02T10:01:00Z", params = list(message = "Start transfer")),
    list(commandType = "pickUpTip", status = "succeeded", params = list()),
    list(commandType = "aspirate", status = "succeeded", params = list(labwareId = "src", wellName = "A1", volume = 30)),
    list(commandType = "dispense", status = "succeeded", params = list(labwareId = "dst", wellName = "A1", volume = 30)),
    list(commandType = "aspirate", status = "succeeded", params = list(labwareId = "src", wellName = "B1", volume = 20)),
    list(commandType = "waitForResume", status = "succeeded", completedAt = "2026-12-02T10:05:00Z", params = list(message = "Add lid")),
    list(commandType = "absorbanceReader/read", status = "succeeded", params = list(), result = list(fileIds = list("df-1")))
  )
}

test_that("a run from a template carries parameters, books the robot and writes a full record", {
  w <- fake_world()
  w$flex$instruments <- list(list(mount = "left", instrumentType = "pipette", instrumentModel = "p1000_single_v3.5",
                                  serialNumber = "P1KS123", data = list(calibratedOffset = list(last_modified = "2026-11-30T09:00:00Z"))))
  w$containers <- list("11" = list(list(id = 5, qty_stored = 1, qty_unit = "mL")),
                       "12" = list(list(id = 6, qty_stored = 100, qty_unit = "\u00b5L")))
  httr2::local_mocked_responses(fake_handler(w))
  w$experiments[["100"]]$status_title <- "Done earlier"
  cfg <- test_cfg(protocols_dir = app_folder(), update_inventory = TRUE)

  bridge_tick(cfg) # imports the protocol, sets up the Flex item, nothing ready yet
  pid <- as.integer(protocol_item(w)$id)
  eq <- Filter(function(i) identical(i$title, "Opentrons Flex"), w$items)[[1]]
  expect_equal(eq$category_title, "Equipment")
  expect_equal(eq$is_bookable, 1)
  expect_match(eq$body, "P1KS123")
  expect_equal(extra_fields(eq$metadata)[["Left pipette"]], "p1000_single_v3.5 P1KS123")

  id <- elab_prepare_experiment(cfg, "Serum plate", pid, c(11, 12))
  exp <- w$experiments[[as.character(id)]]
  expect_equal(exp$title, "Serum plate")
  md <- jsonlite::fromJSON(exp$metadata, simplifyVector = FALSE)
  md$extra_fields[["Sample volume"]]$value <- "30"
  md$extra_fields[["Plate barcode"]]$value <- "PLATE-0001"
  w$experiments[[as.character(id)]]$metadata <- as.character(jsonlite::toJSON(md, auto_unbox = TRUE))

  bridge_tick(cfg)
  exp <- w$experiments[[as.character(id)]]
  expect_equal(exp$status_title, "Running on Flex")
  expect_equal(w$flex$run_body$data$runTimeParameterValues, list(volume = 30, mix = TRUE, plate = "flat"))
  expect_match(exp$body, "PLATE-0001")
  expect_true(as.integer(eq$id) %in% elmflex:::elab_linked_item_ids(exp))
  expect_length(w$events, 1)
  expect_equal(w$events[[1]]$item, as.integer(eq$id))

  w$flex$status <- "succeeded"
  w$flex$commands <- full_run_commands()
  w$flex$run_extra <- list(
    startedAt = "2026-12-02T10:00:00Z", completedAt = "2026-12-02T10:12:00Z",
    pipettes = list(list(id = "p1", mount = "left", pipetteName = "flex_1channel_1000")),
    labwareOffsets = list(list(definitionUri = "opentrons/nest_96_wellplate_200ul_flat/2",
                               location = list(slotName = "C2"), vector = list(x = 0.1, y = -0.2, z = 0.3))),
    runTimeParameters = list(list(displayName = "Sample volume", variableName = "volume", type = "float", value = 30))
  )
  w$flex$command_errors <- list(list(id = "e1", errorType = "OverpressureError", detail = "Recovered by retry",
                                     createdAt = "2026-12-02T10:03:00Z"))
  bridge_tick(cfg)

  exp <- w$experiments[[as.character(id)]]
  expect_equal(exp$status_title, "Success")
  expect_match(exp$body, "Run time: 12 min")
  expect_match(exp$body, "1 tips used, 50 uL aspirated")
  expect_match(exp$body, "P1KS123")
  expect_match(exp$body, "0.10.*-0.20.*0.30")
  expect_match(exp$body, "Recovered by retry")
  # steps were written while the run went; the first is the student's own
  steps <- vapply(w$steps[[as.character(id)]], `[[`, "", "body")
  expect_equal(steps, c("Deck checked against the setup sheet, then Play pressed on the robot.",
                        "Run started on the Flex.", "Deck loaded (1 items).", "Start transfer",
                        "Protocol paused: Add lid", "Run succeeded."))
  expect_equal(vapply(w$steps[[as.character(id)]], `[[`, TRUE, "finished"), c(FALSE, rep(TRUE, 5)))
  ups <- vapply(w$uploads[[as.character(id)]], `[[`, "", "name")
  expect_true("absorbance.csv" %in% ups)

  # inventory: Serum A (B1, 1 mL) lost 20 uL; Serum B (A1, 100 uL) lost 30 uL
  expect_equal(w$containers[["11"]][[1]]$qty_stored, 0.98)
  expect_equal(w$containers[["12"]][[1]]$qty_stored, 70)
  expect_match(exp$body, "Inventory updated")

  expect_equal(w$events[[1]]$patch$target, "datetime")
  expect_equal(w$events[[1]]$patch$start, w$events[[1]]$start)
  expect_match(w$events[[1]]$start, "^\\d{4}-\\d\\d-\\d\\d \\d\\d:\\d\\d:\\d\\d$") # wall time eLabFTW accepts
  eq <- w$items[[as.character(eq$id)]]
  expect_match(eq$body, sprintf("Experiment %s, run run-1: succeeded", id))
})

test_that("the robot snapshot attaches only new warning and error lines", {
  w <- fake_world()
  w$flex$instruments <- list(list(mount = "extension", instrumentType = "gripper", instrumentModel = "gripperV1.3",
                                  serialNumber = "GRPV1", data = list()))
  w$flex$log_lines <- c("2026-12-01 08:00:00,000 ERROR old problem",
                        "2026-12-02 09:00:00,000 INFO fine",
                        "2026-12-02 09:30:00,000 ERROR gripper jam")
  httr2::local_mocked_responses(fake_handler(w))
  cfg <- test_cfg()
  eq <- flex_equipment_item(cfg)
  n <- equipment_snapshot(cfg, eq, since = as.POSIXct("2026-12-02 00:00:00"))
  expect_equal(n, 1)
  it <- w$items[[as.character(eq)]]
  expect_equal(extra_fields(it$metadata)[["Uncalibrated instruments"]], "gripperV1.3")
  expect_equal(w$item_uploads[[as.character(eq)]][[1]]$text, "2026-12-02 09:30:00,000 ERROR gripper jam")
  # a second snapshot replaces the status block instead of stacking another,
  # and the run history survives
  equipment_log(cfg, eq, "Experiment 1, run r1: succeeded")
  equipment_snapshot(cfg, eq)
  equipment_log(cfg, eq, "Experiment 2, run r2: failed")
  body <- w$items[[as.character(eq)]]$body
  count <- function(p) lengths(regmatches(body, gregexpr(p, body, fixed = TRUE)))
  expect_equal(count("Robot <strong>"), 1)
  expect_equal(count("<h3>Run history</h3>"), 1)
  expect_equal(count("<h3>Robot status</h3>"), 1)
  expect_match(body, "run r1: succeeded.*run r2: failed")
})

test_that("barcodes find samples by custom id, Barcode field or title", {
  w <- fake_world()
  w$items[["11"]]$custom_id <- "TUBE-11"
  w$items[["12"]]$metadata <- '{"extra_fields":{"Barcode":{"type":"text","value":"QR-12"}}}'
  httr2::local_mocked_responses(fake_handler(w))
  ids <- elab_find_by_barcode(test_cfg(), c("TUBE-11", "QR-12 ", "Transfer protocol", "nope", ""))
  expect_equal(unname(ids), c(11L, 12L, 10L, NA))
})

test_that("aspirated volumes are summed per sample well", {
  out <- aspirated_by_well(c(full_run_commands(), list(
    list(commandType = "aspirate", status = "succeeded", params = list(labwareId = "src", wellName = "A1", volume = 5)),
    list(commandType = "aspirate", status = "failed", params = list(labwareId = "src", wellName = "A1", volume = 99))
  )), "Samples")
  expect_equal(out$used_ul[out$Well == "A1"], 35)
  expect_equal(out$used_ul[out$Well == "B1"], 20)
  expect_equal(nrow(aspirated_by_well(full_run_commands(), "D1")), 0)
})

test_that("the bridge keeps working when the scheduler or robot status calls fail", {
  w <- fake_world()
  httr2::local_mocked_responses(function(req) {
    if (grepl("/events/|/instruments", req$url)) return(json_resp(list(description = "nope"), 400L))
    fake_handler(w)(req)
  })
  expect_message(bridge_tick(test_cfg()), "booking skipped")
  expect_equal(w$experiments[["100"]]$status_title, "Running on Flex")
})
