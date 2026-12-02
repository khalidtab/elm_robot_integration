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
