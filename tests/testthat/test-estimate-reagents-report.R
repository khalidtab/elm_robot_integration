# Run time estimate and progress, reagent prep sheet, class report.

reagent_protocol <- c(
  "# REAGENT: Buffer | 8 uL | | Master mix",
  "# REAGENT: Enzyme | volume * 0.1 uL | | Master mix",
  "# REAGENT: Wash | 50 uL | 1 mL",
  "metadata = {'protocolName': 'Transfer protocol'}"
)

fields_of <- function(w, e = "100") extra_fields(w$experiments[[e]]$metadata)

test_that("estimate_run uses typical step times, then earlier runs", {
  cmds <- list(list(commandType = "loadLabware"), list(commandType = "pickUpTip"), list(commandType = "aspirate"),
               list(commandType = "dispense"), list(commandType = "dropTip"), list(commandType = "comment"),
               list(commandType = "waitForDuration", params = list(seconds = 60)))
  e <- estimate_run(cmds)
  expect_equal(e$method, "steps")
  expect_equal(e$steps, 7)
  expect_equal(e$seconds, 8 + 6 + 6 + 7 + 60)
  runs <- tidy_runs(data.frame(protocol = c("P", "P", "Q"), outcome = "succeeded", minutes = c("10", "20", "1"),
                               steps = c("100", "100", "10"), started = "", owner = "", stringsAsFactors = FALSE))
  h <- estimate_run(cmds, "P", runs)
  expect_equal(h$method, "history")
  expect_equal(h$n_runs, 2L)
  expect_equal(h$seconds, 9 * 7) # median 9 s per step
  expect_equal(estimate_run(cmds, "Q", runs)$method, "steps") # one earlier run is not enough

  expect_equal(progress_text(0, 100, 600), "0% done, about 10 min left")
  expect_equal(progress_text(50, 100, 600, elapsed = 120), "50% done, about 2 min left")
  expect_equal(progress_text(100, 100, 600, elapsed = 600), "99% done, less than a minute left")
  expect_equal(about_minutes(30), "less than a minute")
  expect_equal(about_minutes(600), "about 10 min")
  expect_true(is.na(progress_text(1, 0, 10)))
})

test_that("reagent volumes: units, parameters, mixes and overage", {
  r <- read_reagents(reagent_protocol)
  expect_equal(r$reagent, c("Buffer", "Enzyme", "Wash"))
  p <- reagent_plan(r, 10, list(volume = 50), overage = 0.1)
  expect_equal(p$total_ul, c(88, 55, 1650))
  expect_equal(p$Total, c("88 uL", "55 uL", "1.65 mL"))
  html <- reagent_html(p)
  expect_match(html, "For 10 samples plus 10% extra.", fixed = TRUE)
  expect_match(html, "<strong>Master mix</strong>: 143 uL in total (88 uL Buffer + 55 uL Enzyme)", fixed = TRUE)

  bad <- reagent_plan(r, 10, list(), overage = 0)
  expect_equal(bad$Total[2], "?")
  expect_match(attr(bad, "problems"), "volume, which is not a parameter", fixed = TRUE)
  expect_error(reagent_volume("system('echo hi') uL"), "not a parameter")
  expect_equal(reagent_volume("0.5 mL"), 500)
  expect_equal(nrow(read_reagents("metadata = {}")), 0)
})

test_that("a practice run gets a reagent prep sheet, an expected time and live progress", {
  s <- sim_world()
  s$w$item_uploads <- list("10" = list(list(id = 7, real_name = "transfer.py",
                                            text = readLines(system.file("protocols", "sample_transfer.py", package = "elmflex")))))
  s$w$experiments[["100"]]$metadata <- set_extra_fields(NULL, list(
    "Volume" = list(type = "number", value = "40", description = "Flex runtime parameter `volume` (float, default 50). ")
  ))
  cfg <- test_cfg(flex_host = "simulator")
  suppressMessages(bridge_tick(cfg))
  w <- s$w
  exp <- w$experiments[["100"]]
  expect_equal(exp$status_title, "Running on Flex")
  expect_match(exp$body, "<h3>Reagent prep</h3>", fixed = TRUE)
  expect_match(exp$body, "Master mix</strong>: 22 uL in total", fixed = TRUE) # (8 + 2 uL) x 2 samples + 10%
  ups <- vapply(w$uploads[["100"]], `[[`, "", "name")
  expect_true("experiment_100_reagent_prep.html" %in% ups)
  sheet <- Filter(function(u) u$name == "experiment_100_reagent_prep.html", w$uploads[["100"]])[[1]]
  expect_match(paste(sheet$text, collapse = ""), "4.4 uL of Detection reagent", fixed = TRUE)
  expect_true("Reagents prepared (see the reagent prep sheet)." %in% vapply(w$steps[["100"]], `[[`, "", "body"))
  expect_match(exp$body, "Expected run time: about", fixed = TRUE)
  f <- fields_of(w)
  expect_false(is.null(f[["Expected run time (min)"]]))
  expect_match(f[["Progress"]], "^Waiting for Play")

  s$at(15)
  suppressMessages(bridge_tick(cfg))
  expect_match(fields_of(w)[["Progress"]], "^\\d+% done, (about .*|less than a minute) left$")
  s$at(500)
  suppressMessages(bridge_tick(cfg))
  expect_equal(w$experiments[["100"]]$status_title, "Success")
  expect_equal(fields_of(w)[["Progress"]], "Done")
  log <- runs_log(cfg)
  expect_true(is.finite(log$expected_minutes))
})

test_that("a reagent volume that can't be worked out is a warning, not a stop", {
  s <- sim_world()
  s$w$item_uploads <- list("10" = list(list(id = 7, real_name = "transfer.py", text = reagent_protocol)))
  suppressMessages(bridge_tick(test_cfg(flex_host = "simulator")))
  exp <- s$w$experiments[["100"]]
  expect_equal(exp$status_title, "Running on Flex")
  expect_match(exp$body, "Some reagent volumes could not be worked out", fixed = TRUE)
})

report_runs <- function() {
  tidy_runs(data.frame(
    finished = "", experiment = c("1", "2", "3", "4"), title = c("A", "B", "C", "D"),
    owner = c("Ann", "Ann", "Bob", "Cy"), protocol = c("P", "P", "Q", "P"),
    run_id = "r", outcome = c("succeeded", "failed", "succeeded", "succeeded"),
    started = c("2026-11-23 10:00:00", "2026-11-24 10:00:00", "2026-11-25 10:00:00", "2026-11-10 10:00:00"),
    ended = "", minutes = c("10", "5", "20", "3"), steps = "10", tips = c("2", "1", "3", "1"),
    aspirated_ul = "", samples = c("2", "1", "3", "1"), errors = c("", "Tip not found", "", ""), controls = "",
    practice = c("FALSE", "FALSE", "FALSE", "TRUE"),
    consumables = c("Tips 200 uL: 2 tips; Plates: 1 items", "Tips 200 uL: 1 tips", "Tips 200 uL: 3 tips", ""),
    expected_minutes = "", stringsAsFactors = FALSE
  ))
}

test_that("class report: per student and protocol, consumables, class list, period", {
  cfg <- test_cfg()
  f <- class_report(cfg, "2026-11-23", "2026-11-29", students = c("Ann", "Bob", "Dee"), title = "BIOL 301 week 3",
                    practice = FALSE, runs = report_runs())
  expect_true(file.exists(f))
  expect_equal(dirname(f), cfg$report_dir)
  html <- paste(readLines(f), collapse = "")
  expect_match(html, "<h1>BIOL 301 week 3</h1>", fixed = TRUE)
  expect_match(html, "<td>Ann</td><td>2</td><td>1</td><td>1</td><td>0</td><td>50%</td>", fixed = TRUE)
  expect_match(html, "<td>Dee</td><td>0</td>", fixed = TRUE) # on the list, no runs
  expect_false(grepl(">Cy<", html, fixed = TRUE)) # practice, other week, not on the list
  expect_match(html, "<td>Tips 200 uL</td><td>6 tips</td>", fixed = TRUE)
  expect_match(html, "<td>Plates</td><td>1 items</td>", fixed = TRUE)
  expect_match(html, "Tip not found", fixed = TRUE)

  empty <- class_report(cfg, "2025-01-01", "2025-01-07", runs = report_runs(), practice = FALSE)
  expect_match(paste(readLines(empty), collapse = ""), "No runs in this period.", fixed = TRUE)
})

test_that("the weekly report is written once a week, for last week", {
  cfg <- test_cfg()
  dir.create(dirname(cfg$run_log), showWarnings = FALSE)
  st <- suppressMessages(weekly_report(cfg, list(), as.POSIXct("2026-11-30 07:00:00"))) # a Monday
  expect_equal(st$.meta$last_report, "2026-11-30")
  expect_true(file.exists(file.path(cfg$report_dir, "flex_report_2026-11-23_to_2026-11-29.html")))
  unlink(cfg$report_dir, recursive = TRUE)
  st <- suppressMessages(weekly_report(cfg, st, as.POSIXct("2026-12-03 07:00:00")))
  expect_false(dir.exists(cfg$report_dir))
  st <- suppressMessages(weekly_report(cfg, st, as.POSIXct("2026-12-07 05:00:00"))) # Monday before 6
  expect_false(dir.exists(cfg$report_dir))
  expect_equal(weekly_report(test_cfg(report_dir = ""), list())$.meta, NULL)
  expect_equal(default_report_dir("bridge_state.rds"), path.expand("~/elmflex-reports"))
  expect_equal(default_report_dir("~/x/bridge_state.rds"), path.expand("~/elmflex-reports"))
  expect_equal(default_report_dir("/srv/flex/bridge_state.rds"), "/srv/flex/reports")
})

test_that("a run log from an older version gets the new columns", {
  path <- tempfile(fileext = ".csv")
  writeLines(c("finished,experiment,title,owner,protocol,run_id,outcome,started,ended,minutes,steps,tips,aspirated_ul,samples,errors,controls,practice",
               "2026-11-01 10:00:00,5,Old,Ann,P,r1,succeeded,2026-11-01 09:50:00,,10,20,2,40,2,,,FALSE"), path)
  cfg <- test_cfg()
  cfg$run_log <- path
  row <- report_runs()[1, ]
  row$started <- "2026-11-02 10:00:00"
  row$experiment <- 6
  suppressMessages(record_run(cfg, 6, as.data.frame(lapply(row, as.character), stringsAsFactors = FALSE)))
  r <- runs_log(cfg)
  expect_equal(r$experiment, c(5L, 6L))
  expect_equal(r$consumables, c("", "Tips 200 uL: 2 tips; Plates: 1 items"))
})
