test_that("elab_setup creates what is missing and nothing twice", {
  w <- fake_world()
  w$statuses <- list(list(id = 2, title = "Success"), list(id = 3, title = "Fail"))
  w$categories <- list(list(id = 2, title = "Sample"))
  w$items <- list()
  sim <- flex_simulator()
  fake <- fake_handler(w)
  httr2::local_mocked_responses(function(req) sim$handler(req) %||% fake(req))
  cfg <- test_cfg(flex_host = "simulator")

  log <- suppressMessages(elab_setup(cfg))
  st <- vapply(w$statuses, `[[`, "", "title")
  expect_setequal(st, c("Success", "Fail", "Ready for Flex", "Running on Flex", "Need to be redone",
                        "Pause Flex", "Resume Flex", "Stop Flex"))
  expect_setequal(vapply(w$categories, `[[`, "", "title"), c("Sample", "Flex protocol", "Equipment", "Flex labware", "Consumables"))
  titles <- vapply(w$items, `[[`, "", "title")
  expect_true("Opentrons Flex" %in% titles)
  expect_true("eLabFTW sample transfer (example)" %in% titles)
  expect_equal(sum(grepl("^Practice sample", titles)), 5)
  expect_setequal(titles[grepl("^Practice (tips|96)", titles)], c("Practice tips 200 uL", "Practice 96-well plates"))
  fail <- Filter(function(i) identical(i$title, "Practice sample FAIL"), w$items)[[1]]
  expect_equal(extra_fields(fail$metadata)[["Barcode"]], "PRACTICE-004")
  expect_equal(extra_fields(fail$metadata)[["Well"]], "D1")
  big <- Filter(function(i) identical(i$title, "Practice sample TOO MUCH"), w$items)[[1]]
  expect_equal(extra_fields(big$metadata)[["Volume (uL)"]], "500")
  expect_true(any(log$what == "template" & log$action == "created"))
  expect_length(w$templates, 1)

  n_items <- length(w$items)
  log2 <- suppressMessages(elab_setup(cfg))
  expect_true(all(log2$action == "exists"))
  expect_length(w$items, n_items)
  expect_length(w$statuses, 8)
  expect_length(w$templates, 1)
})

test_that("a practice run can be prepared from the setup's protocol and samples", {
  w <- fake_world()
  w$items <- list(); w$experiments <- list()
  sim <- flex_simulator()
  fake <- fake_handler(w)
  httr2::local_mocked_responses(function(req) sim$handler(req) %||% fake(req))
  cfg <- test_cfg(flex_host = "simulator")
  suppressMessages(elab_setup(cfg))
  prot <- Filter(function(i) identical(i$category_title, "Flex protocol"), w$items)[[1]]$id
  smp <- elab_find_by_barcode(cfg, c("PRACTICE-001", "PRACTICE-002"))
  id <- elab_prepare_experiment(cfg, "Practice", prot, smp)
  expect_equal(w$experiments[[as.character(id)]]$status_title, "Ready for Flex")
  # template linked the protocol and the equipment item
  expect_true(prot %in% elmflex:::elab_linked_item_ids(w$experiments[[as.character(id)]]))
})

test_that("the practice plate layout runs in practice mode and creates its new sample", {
  w <- fake_world()
  w$items <- list(); w$experiments <- list()
  sim <- flex_simulator()
  fake <- fake_handler(w)
  httr2::local_mocked_responses(function(req) sim$handler(req) %||% fake(req))
  cfg <- test_cfg(flex_host = "simulator")
  suppressMessages(elab_setup(cfg))
  prot <- Filter(function(i) identical(i$category_title, "Flex protocol"), w$items)[[1]]$id
  lay <- Filter(function(u) identical(u$real_name, "practice_plate_layout.csv"), w$item_uploads[[as.character(prot)]])
  expect_length(lay, 1)
  tpl <- w$templates[[1]]
  expect_false(is.null(extra_fields(tpl$metadata)[["Sample barcodes"]]))
  expect_match(tpl$body, "sample picker", fixed = TRUE)
  expect_match(w$team$announcement, "http://localhost:3838", fixed = TRUE)

  # A student makes an experiment from the template with no samples and
  # attaches the downloaded layout.
  id <- elab_prepare_experiment(cfg, "Practice layout", prot, integer(), ready = TRUE)
  path <- file.path(tempfile("dl"), "practice_plate_layout.csv")
  dir.create(dirname(path))
  writeLines(lay[[1]]$text, path)
  w$uploads[[as.character(id)]] <- list(list(name = basename(path), text = lay[[1]]$text,
                                             raw = readBin(path, "raw", file.size(path))))
  suppressMessages(bridge_tick(cfg))
  exp <- w$experiments[[as.character(id)]]
  expect_equal(exp$status_title, "Running on Flex")
  expect_length(Filter(function(i) identical(i$title, "Practice sample NEW"), w$items), 1)
  sheet <- Filter(function(u) grepl("_samples.csv$", u$name), w$uploads[[as.character(id)]])[[1]]
  csv <- utils::read.csv(text = sheet$text, check.names = FALSE, colClasses = "character")
  expect_equal(csv$name, c("Practice sample 1", "Practice sample 2", "Practice sample 3", "Practice sample NEW"))
  expect_equal(csv$Well, c("B2", "B3", "B4", "B5"))
  expect_equal(csv[["Volume (uL)"]], c("30", "35", "25", "40"))
  expect_match(exp$body, "4 samples from the attached file practice_plate_layout.csv", fixed = TRUE)
})
