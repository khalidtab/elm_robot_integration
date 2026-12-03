layout_file <- function(lines, ext = "csv") {
  f <- tempfile("layout-", fileext = paste0(".", ext))
  writeLines(enc2utf8(lines), f, useBytes = TRUE)
  f
}

attach_layout <- function(w, path, e = "100") {
  w$uploads[[e]] <- c(w$uploads[[e]], list(list(
    name = basename(path), comment = "", text = readLines(path, warn = FALSE),
    raw = readBin(path, "raw", file.size(path))
  )))
}

sent_sheet <- function(w) utils::read.csv(text = w$flex$csv, check.names = FALSE, colClasses = "character")

test_that("read_plate_layout reads CSV, TSV and Excel, with mL and unknown columns", {
  lay <- read_plate_layout(layout_file(c("﻿Sample name,Position,Volume (mL),Dilution",
                                         "S1,a01,0.02,1:10", "S2,B2,0.035,1:5", ",,,")))
  expect_equal(lay$name, c("S1", "S2"))
  expect_equal(lay$Well, c("A1", "B2"))
  expect_equal(lay[["Volume (uL)"]], c("20", "35"))
  expect_equal(lay$Dilution, c("1:10", "1:5"))

  tsv <- read_plate_layout(layout_file(c("Barcode\tWell\tVol (µL)", "BC-1\tC3\t12"), "tsv"))
  expect_equal(tsv$Barcode, "BC-1")
  expect_equal(tsv$name, "")
  expect_equal(tsv[["Volume (uL)"]], "12")

  skip_if_not_installed("writexl")
  skip_if_not_installed("readxl")
  x <- tempfile(fileext = ".xlsx")
  writexl::write_xlsx(data.frame(Sample = c("X1", "X2"), Well = c("H12", "G1"), `Volume (uL)` = c(5, 7.5),
                                 check.names = FALSE), x)
  xl <- read_plate_layout(x)
  expect_equal(xl$Well, c("H12", "G1"))
  expect_equal(xl[["Volume (uL)"]], c("5", "7.5"))

  expect_error(read_plate_layout(data.frame(Sample = "a", Volume = 1)), "Well column")
})

test_that("tables pasted into the body are found; the bridge's own tables are not", {
  body <- paste0(
    "<table><tr><td>elab_id</td><td>name</td><td>Well</td></tr><tr><td>11</td><td>Serum A</td><td>A1</td></tr></table>",
    "<p>My plate:</p><table><tbody><tr><th>Sample</th><th>Well</th><th>Volume</th></tr>",
    "<tr><td>Serum A&nbsp;</td><td>c4</td><td>15</td></tr></tbody></table>"
  )
  tabs <- body_tables(body)
  expect_length(tabs, 2)
  expect_false(is_layout_header(names(tabs[[1]])))
  expect_true(is_layout_header(names(tabs[[2]])))

  w <- fake_world()
  w$experiments[["100"]]$body <- body
  httr2::local_mocked_responses(fake_handler(w))
  lay <- find_plate_layout(test_cfg(), w$experiments[["100"]])
  expect_equal(attr(lay, "source"), "table in the experiment")
  expect_equal(lay$name, "Serum A")
  expect_equal(lay$Well, "C4")
})

test_that("an attached plate layout links and creates samples and sets wells and volumes", {
  w <- fake_world()
  # The experiment links only the protocol and Serum A.
  w$experiments[["100"]]$items_links <- list(list(entityid = 10), list(entityid = 11))
  w$items[["12"]]$metadata <- '{"extra_fields":{"Barcode":{"type":"text","value":"SB-12"}}}'
  attach_layout(w, layout_file(c("Sample,Well,Volume (uL),Barcode,Dilution",
                                 "Serum A,B1,30,,1:2",
                                 ",B2,40,SB-12,1:4",
                                 "Serum C,B3,25,SC-1,1:8")))
  httr2::local_mocked_responses(fake_handler(w))
  state <- suppressMessages(bridge_tick(test_cfg()))

  exp <- w$experiments[["100"]]
  expect_equal(exp$status_title, "Running on Flex")
  new <- Filter(function(i) identical(i$title, "Serum C"), w$items)
  expect_length(new, 1)
  expect_equal(new[[1]]$category_title, "Sample")
  expect_equal(extra_fields(new[[1]]$metadata)[["Barcode"]], "SC-1")
  linked <- vapply(exp$items_links, function(l) as.integer(l$entityid), 1L)
  expect_true(all(c(11L, 12L, as.integer(new[[1]]$id)) %in% linked))

  csv <- sent_sheet(w)
  expect_equal(csv$name, c("Serum A", "Serum B", "Serum C"))
  expect_equal(csv$Well, c("B1", "B2", "B3"))
  expect_equal(csv[["Volume (uL)"]], c("30", "40", "25"))
  expect_equal(csv$Dilution, c("1:2", "1:4", "1:8"))
  expect_match(exp$body, "Plate layout read from the attached file", fixed = TRUE)
  expect_match(exp$body, "New sample created", fixed = TRUE)
  expect_match(exp$body, "Plate layout")

  # Sent again (say after a fix): no second "Serum C".
  w$experiments[["100"]]$status_title <- "Ready for Flex"
  suppressMessages(bridge_tick(test_cfg()))
  expect_length(Filter(function(i) identical(i$title, "Serum C"), w$items), 1)
})

test_that("an Excel plate layout works too", {
  skip_if_not_installed("writexl")
  skip_if_not_installed("readxl")
  w <- fake_world()
  x <- file.path(tempfile("x"), "my plate.xlsx")
  dir.create(dirname(x))
  writexl::write_xlsx(data.frame(Sample = c("Serum A", "Serum B"), Well = c("D5", "D6"), Volume = c(11, 12)), x)
  attach_layout(w, x)
  httr2::local_mocked_responses(fake_handler(w))
  suppressMessages(bridge_tick(test_cfg()))
  csv <- sent_sheet(w)
  expect_equal(csv$Well, c("D5", "D6"))
  expect_equal(csv[["Volume (uL)"]], c("11", "12"))
})

test_that("the pre-run checks still apply to the layout's wells and volumes", {
  w <- fake_world()
  attach_layout(w, layout_file(c("Sample,Well,Volume (uL)", "Serum A,A1,20", "Serum B,A1,abc")))
  httr2::local_mocked_responses(fake_handler(w))
  suppressMessages(bridge_tick(test_cfg()))
  exp <- w$experiments[["100"]]
  expect_equal(exp$status_title, "Need to be redone")
  expect_null(w$flex$run_body)
  expect_match(exp$body, "Two samples share a well", fixed = TRUE)
  expect_match(exp$body, "Not a positive number", fixed = TRUE)
  expect_match(w$comments[["100"]], "pre-run checks")
})

test_that("linked samples left out of the layout get free wells and a warning", {
  w <- fake_world()
  # Serum B has Well A1 on its Resource; the layout puts Serum A in A1 and
  # leaves Serum B out.
  attach_layout(w, layout_file(c("Sample,Well", "Serum A,A1")))
  httr2::local_mocked_responses(fake_handler(w))
  suppressMessages(bridge_tick(test_cfg()))
  exp <- w$experiments[["100"]]
  # Serum B keeps its Resource's Well, so the checks catch the clash.
  expect_equal(exp$status_title, "Need to be redone")
  expect_match(exp$body, "A1 (Serum A, Serum B)", fixed = TRUE)
  expect_match(exp$body, "Linked but not in the plate layout", fixed = TRUE)
  w2 <- fake_world()
  w2$items[["12"]]$metadata <- NULL
  attach_layout(w2, layout_file(c("Sample,Well", "Serum A,B1")))
  httr2::local_mocked_responses(fake_handler(w2))
  suppressMessages(bridge_tick(test_cfg()))
  csv <- sent_sheet(w2)
  expect_equal(csv$Well, c("B1", "A1"))
  expect_match(w2$experiments[["100"]]$body, "not in the plate layout, so placed in free wells: Serum B", fixed = TRUE)
})

test_that("barcodes in the Sample barcodes field link the samples", {
  w <- fake_world()
  w$items[["13"]] <- list(id = 13, title = "Plasma 7", category_title = "Sample",
                          metadata = '{"extra_fields":{"Barcode":{"type":"text","value":"PL-7"},"Well":{"type":"text","value":"C1"}}}')
  w$experiments[["100"]]$items_links <- list(list(entityid = 10))
  w$experiments[["100"]]$metadata <- '{"extra_fields":{"Sample barcodes":{"type":"text","value":"PL-7,\\nSerum A  ; "}}}'
  httr2::local_mocked_responses(fake_handler(w))
  cfg <- test_cfg()
  expect_equal(experiment_barcodes(cfg, w$experiments[["100"]]), c("PL-7", "Serum", "A"))
  # Titles with spaces are not barcodes; use real codes.
  w$experiments[["100"]]$metadata <- '{"extra_fields":{"Sample barcodes":{"type":"text","value":"PL-7\\nSB-12"}}}'
  w$items[["12"]]$metadata <- '{"extra_fields":{"Barcode":{"type":"text","value":"SB-12"}}}'
  suppressMessages(bridge_tick(cfg))
  exp <- w$experiments[["100"]]
  expect_equal(exp$status_title, "Running on Flex")
  expect_setequal(sent_sheet(w)$name, c("Plasma 7", "Serum B"))
  expect_match(exp$body, "2 samples linked", fixed = TRUE)
})

test_that("an unknown barcode stops the run before anything is sent", {
  w <- fake_world()
  w$experiments[["100"]]$metadata <- '{"extra_fields":{"Sample barcodes":{"type":"text","value":"NOPE-1, NOPE-2"}}}'
  httr2::local_mocked_responses(fake_handler(w))
  suppressMessages(bridge_tick(test_cfg()))
  exp <- w$experiments[["100"]]
  expect_equal(exp$status_title, "Need to be redone")
  expect_null(w$flex$run_body)
  expect_match(exp$body, "No sample has the barcode NOPE-1, NOPE-2", fixed = TRUE)
  expect_match(w$comments[["100"]], "Sample barcodes", fixed = TRUE)
})

test_that("old Flex templates get the barcode field and picker link; the announcement is added once", {
  w <- fake_world()
  w$templates <- list("50" = list(
    id = 50, title = "Flex: Old", body = paste0("<h2>Old</h2>", old_samples_step, "<li>Check</li></ol>"),
    metadata = set_extra_fields(NULL, list("Flex protocol item" = list(type = "number", value = "10")))
  ))
  httr2::local_mocked_responses(fake_handler(w))
  cfg <- test_cfg()
  expect_equal(templates_upgrade(cfg), 50L)
  t <- w$templates[["50"]]
  expect_false(is.null(extra_fields(t$metadata)[["Sample barcodes"]]))
  expect_equal(extra_fields(t$metadata)[["Flex protocol item"]], "10")
  expect_match(t$body, "attach a plate layout", fixed = TRUE)
  expect_match(t$body, "http://localhost:3838", fixed = TRUE)
  expect_match(t$body, "<h2>Old</h2><h3>How to run this on the Flex</h3><ol><li>Add your samples", fixed = TRUE)
  expect_false(grepl("<li>Check</li>", t$body, fixed = TRUE))
  expect_equal(lengths(regmatches(t$body, gregexpr("<ol>", t$body))), 1L)
  expect_length(templates_upgrade(cfg), 0)

  w$team$announcement <- "Lab meeting on Friday."
  expect_equal(elab_team_announcement(cfg, "Picker: http://localhost:3838", "localhost:3838"), "created")
  expect_equal(w$team$announcement, "Lab meeting on Friday.\nPicker: http://localhost:3838")
  expect_equal(elab_team_announcement(cfg, "Picker: http://localhost:3838", "localhost:3838"), "exists")
  w$team <- NULL
  expect_equal(suppressMessages(elab_team_announcement(cfg, "x")), "skipped")

  expect_false(grepl("picker", template_howto_html(test_cfg(picker_url = ""))))
  expect_match(template_howto_html(test_cfg()), "view mode", fixed = TRUE)
})
