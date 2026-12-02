# Layout and analysis shapes seen with Opentrons App 10.1 on macOS.

test_that("the App 9.1+ protocol folder wins over the legacy one", {
  base <- tempfile("Opentrons-")
  dir.create(file.path(base, "protocols"), recursive = TRUE)
  expect_equal(elmflex:::pick_protocols_dir(base), file.path(base, "protocols"))
  dir.create(file.path(base, "protocols-9.1-plus"))
  expect_equal(elmflex:::pick_protocols_dir(base), file.path(base, "protocols-9.1-plus"))
})

app10_analysis <- function(result = "ok", errors = list()) {
  list(
    result = result, errors = errors, robotType = "OT-3 Standard",
    config = list(protocolType = "python", apiVersion = list(2, 20)),
    metadata = list(protocolName = "PCR setup", author = "Khaled"),
    files = list(list(name = "z_main.py", role = "main"), list(name = "a_helpers.py", role = "data")),
    modules = list(list(id = "mod1", model = "temperatureModuleV2", location = list(slotName = "C1"))),
    labware = list(
      list(id = "adp", loadName = "opentrons_96_well_aluminum_block", location = list(moduleId = "mod1")),
      list(id = "pcr", loadName = "nest_96_wellplate_100ul_pcr_full_skirt", displayName = "PCR plate",
           location = list(labwareId = "adp")),
      list(id = "pcr", loadName = "nest_96_wellplate_100ul_pcr_full_skirt", displayName = "PCR plate",
           location = list(labwareId = "adp")),
      list(id = "tips", loadName = "opentrons_flex_96_tiprack_50ul", location = list(slotName = "B2")),
      list(id = "chute", loadName = "waste_chute", location = "wasteChuteLocation")
    ),
    pipettes = list(list(mount = "left", pipetteName = "flex_8channel_50")),
    runTimeParameters = list()
  )
}

make_app_protocol <- function(dir) {
  p <- file.path(dir, "6f1c0a2e-uuid")
  dir.create(file.path(p, "src"), recursive = TRUE)
  dir.create(file.path(p, "analysis"))
  writeLines("# helpers", file.path(p, "src", "a_helpers.py"))
  writeLines("metadata = {'protocolName': 'PCR setup'}", file.path(p, "src", "z_main.py"))
  good <- file.path(p, "analysis", "1764700000000.json")
  bad <- file.path(p, "analysis", "1764700100000.json")
  jsonlite::write_json(app10_analysis(), good, auto_unbox = TRUE)
  jsonlite::write_json(app10_analysis("not-ok", list(list(errorType = "SyntaxError"))), bad, auto_unbox = TRUE)
  Sys.setFileTime(good, Sys.time() - 60)
  Sys.setFileTime(bad, Sys.time())
  p
}

test_that("the main file comes from the analysis, and failed analyses are skipped", {
  dir <- tempfile("protocols-9.1-plus-")
  make_app_protocol(dir)
  lp <- local_protocols(dir)
  expect_equal(lp$name, "z_main.py")
  an <- read_app_analysis(lp$analysis)
  expect_equal(an$result, "ok")
})

test_that("API level, slots through modules and adapters, and duplicate labware are handled", {
  dir <- tempfile("protocols-9.1-plus-")
  make_app_protocol(dir)
  lp <- local_protocols(dir)
  info <- protocol_info(lp$file, read_app_analysis(lp$analysis))
  expect_equal(info$api_level, "2.20")
  expect_equal(info$labware$slot, c("C1", "C1", "B2", "wasteChuteLocation"))
  expect_equal(info$labware$loadName[2], "nest_96_wellplate_100ul_pcr_full_skirt")
  expect_equal(info$modules$slot, "C1")
})

test_that("a failed analysis is not used for the protocol summary", {
  f <- tempfile(fileext = ".py")
  writeLines("metadata = {'protocolName': 'Broken'}", f)
  info <- protocol_info(f, app10_analysis("not-ok"))
  expect_equal(info$name, "Broken")
  expect_equal(nrow(info$labware), 0)
})

needs_params_analysis <- function() {
  list(
    result = "parameter-value-required", robotType = "OT-3 Standard",
    config = list(protocolType = "python", apiVersion = list(2, 20)),
    metadata = list(protocolName = "Serum transfer"),
    errors = list(list(errorType = "RuntimeParameterRequired", errorCode = "4010")),
    labware = list(), pipettes = list(), modules = list(),
    runTimeParameters = list(
      list(displayName = "Sample sheet", variableName = "samples", type = "csv_file"),
      list(displayName = "Sample volume", variableName = "volume", type = "float", default = 50, min = 1, max = 200)
    )
  )
}

test_that("an analysis waiting for the sample sheet still gives the parameters", {
  dir <- tempfile("protocols-9.1-plus-")
  p <- file.path(dir, "uuid-2")
  dir.create(file.path(p, "src"), recursive = TRUE)
  dir.create(file.path(p, "analysis"))
  writeLines("metadata = {'protocolName': 'Serum transfer'}", file.path(p, "src", "serum.py"))
  jsonlite::write_json(needs_params_analysis(), file.path(p, "analysis", "1.json"), auto_unbox = TRUE)

  lp <- local_protocols(dir)
  an <- read_app_analysis(lp$analysis)
  expect_equal(an$result, "parameter-value-required")
  info <- protocol_info(lp$file, an)
  expect_true(info$deck_pending)
  expect_named(params_to_fields(info$params), "Sample volume")
  expect_match(elmflex:::protocol_body(info), "filled in after the first run")
})

test_that("the first run fills in the protocol's deck", {
  w <- fake_world()
  info <- protocol_info(local({
    f <- tempfile(fileext = ".py"); writeLines("x", f); f
  }), needs_params_analysis())
  w$items[["10"]]$body <- elmflex:::protocol_body(info, "<p>v1</p>")
  w$experiments[["100"]]$items_links <- list(list(entityid = 10), list(entityid = 11), list(entityid = 12))
  httr2::local_mocked_responses(fake_handler(w))
  cfg <- test_cfg()
  bridge_tick(cfg)
  w$flex$status <- "succeeded"
  w$flex$commands <- list(cmd("home"))
  w$flex$run_extra <- list(
    pipettes = list(list(id = "p1", mount = "left", pipetteName = "flex_1channel_1000")),
    modules = list(list(id = "m1", model = "heaterShakerModuleV1", location = list(slotName = "D1"))),
    labware = list(
      list(id = "a", loadName = "opentrons_96_flat_bottom_adapter", location = list(moduleId = "m1")),
      list(id = "s", loadName = "nest_96_wellplate_200ul_flat", displayName = "Samples", location = list(labwareId = "a"))
    )
  )
  bridge_tick(cfg)
  body <- w$items[["10"]]$body
  expect_false(grepl("filled in after the first run", body, fixed = TRUE))
  expect_match(body, "flex_1channel_1000")
  expect_match(body, "<td>D1</td><td>nest_96_wellplate_200ul_flat</td><td>Samples</td>", fixed = TRUE)
  expect_match(body, "heaterShakerModuleV1")
  expect_match(body, "Sample volume.*Versions.*v1")
  # a second run leaves it alone
  expect_false(protocol_backfill_deck(cfg, 10, list(id = "run-2")))
})

test_that("re-imports keep the newest copy, and an older copy is not re-imported", {
  w <- fake_world()
  httr2::local_mocked_responses(fake_handler(w))
  dir <- tempfile("protocols-9.1-plus-")
  put <- function(uuid, text, age) {
    p <- file.path(dir, uuid, "src")
    dir.create(p, recursive = TRUE)
    f <- file.path(p, "serum.py")
    writeLines(c("metadata = {'protocolName': 'Serum transfer'}", text), f)
    Sys.setFileTime(f, Sys.time() - age)
    f
  }
  put("uuid-1", "# v1", 120)
  cfg <- test_cfg(protocols_dir = dir, make_templates = FALSE)
  protocol_sync(cfg)
  v2 <- put("uuid-2", "# v2", 60)
  expect_equal(protocol_sync(cfg)$version, 2L)
  # the newest copy is deleted in the App: v1 shows again but is old news
  unlink(dirname(dirname(v2)), recursive = TRUE)
  expect_message(res <- protocol_sync(cfg), "earlier version")
  expect_equal(nrow(res), 0)
})

test_that("two different protocols with one file name are flagged", {
  dir <- tempfile("protocols-9.1-plus-")
  for (u in c("a", "b")) {
    dir.create(file.path(dir, u, "src"), recursive = TRUE)
    writeLines(sprintf("metadata = {'protocolName': 'Protocol %s'}", u), file.path(dir, u, "src", "run.py"))
  }
  Sys.setFileTime(file.path(dir, "a", "src", "run.py"), Sys.time() - 60)
  expect_message(lp <- local_protocols(dir), "share the file name run.py")
  expect_equal(lp$protocol_name, "Protocol b")
})
