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
