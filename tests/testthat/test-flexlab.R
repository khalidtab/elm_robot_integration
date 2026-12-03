# open-flex-lab.sh with stand-in curl, open, pgrep and osascript.
flexlab_env <- function(up = c("https://localhost", "http://localhost:3838"), picker = TRUE,
                        tabs = "", down_for = 0) {
  root <- tempfile("flexlab-"); dir.create(root)
  bin <- file.path(root, "bin"); dir.create(bin)
  home <- file.path(root, "home"); dir.create(file.path(home, "Library", "LaunchAgents"), recursive = TRUE)
  if (picker) file.create(file.path(home, "Library", "LaunchAgents", "org.elmflex.picker.plist"))
  wd <- file.path(root, "wd"); dir.create(wd)
  writeLines(up, file.path(root, "up"))
  writeLines(tabs, file.path(root, "tabs"))
  stub <- function(name, body) {
    writeLines(c("#!/bin/bash", body), file.path(bin, name))
    Sys.chmod(file.path(bin, name), "755")
  }
  # curl: answers for addresses listed in "up", after `down_for` tries.
  stub("curl", c(sprintf("R=%s", shQuote(root)), "url=\"${@: -1}\"",
                 "n=$(cat \"$R/tries\" 2>/dev/null || echo 0); n=$((n + 1)); echo $n > \"$R/tries\"",
                 sprintf("[ \"$n\" -le %d ] && exit 7", down_for),
                 "grep -qxF \"${url%/login.php}\" \"$R/up\" && exit 0; exit 7"))
  stub("open", sprintf("echo \"$1\" >> %s", shQuote(file.path(root, "opened"))))
  stub("pgrep", "[ \"$2\" = \"${RUNNING:-Safari}\" ]")
  stub("osascript", c(sprintf("echo \"$*\" >> %s", shQuote(file.path(root, "asked"))),
                      "[ -n \"${HANG:-}\" ] && exec sleep 60",
                      sprintf("paste -sd, %s", shQuote(file.path(root, "tabs")))))
  list(root = root, bin = bin, home = home, wd = wd)
}

run_opener <- function(env, args = character(), extra = character(), script = "open-flex-lab.sh") {
  vars <- c(paste0("PATH=", env$bin, ":", Sys.getenv("PATH")), paste0("HOME=", env$home),
            paste0("ELMFLEX_DIR=", env$wd), "ELMFLEX_OPEN_POLL=0", extra)
  out <- suppressWarnings(system2("env", c(shQuote(vars), "bash", shQuote(backup_script(script)), args),
                                  stdout = TRUE, stderr = TRUE))
  opened <- file.path(env$root, "opened")
  list(out = out, status = attr(out, "status") %||% 0L,
       opened = if (file.exists(opened)) readLines(opened) else character())
}

test_that("eLabFTW and the picker open once they answer", {
  skip_if_no_bash()
  env <- flexlab_env(down_for = 3)
  r <- run_opener(env)
  expect_equal(r$opened, c("https://localhost", "http://localhost:3838"), info = paste(r$out, collapse = "\n"))
  expect_gt(as.integer(readLines(file.path(env$root, "tries"))), 3)
})

test_that("a page the browser already shows is not opened again", {
  skip_if_no_bash()
  env <- flexlab_env(tabs = c("https://localhost/experiments.php?mode=view&id=4", "https://www.example.org/"))
  r <- run_opener(env)
  expect_equal(r$opened, "http://localhost:3838")
  expect_match(paste(r$out, collapse = "\n"), "Already open: https://localhost")
})

test_that("no picker service, no picker tab; settings come from .Renviron and flexlab.conf", {
  skip_if_no_bash()
  env <- flexlab_env(up = "https://localhost:8443", picker = FALSE)
  writeLines(c("ELABFTW_URL=https://localhost:8443/", "ELABFTW_API_KEY=secret"), file.path(env$home, ".Renviron"))
  writeLines('EXTRA_URLS="https://localhost:8443/team.php"', file.path(env$wd, "flexlab.conf"))
  r <- run_opener(env)
  expect_equal(r$opened, c("https://localhost:8443", "https://localhost:8443/team.php"))
})

test_that("at login it can be turned off, and a page that never answers still opens", {
  skip_if_no_bash()
  env <- flexlab_env()
  writeLines("OPEN_AT_LOGIN=no", file.path(env$wd, "flexlab.conf"))
  r <- run_opener(env, "--login")
  expect_length(r$opened, 0)
  expect_match(paste(r$out, collapse = "\n"), "turned off")
  r <- run_opener(env) # the shortcut still works
  expect_length(r$opened, 2)

  env2 <- flexlab_env(up = character())
  r <- run_opener(env2, "--login", extra = "ELMFLEX_OPEN_WAIT=0")
  expect_equal(r$opened, c("https://localhost", "http://localhost:3838"))
  expect_match(paste(r$out, collapse = "\n"), "not answering")
})

test_that("elmflex-service.sh open-at-login switches the setting", {
  skip_if_no_bash()
  env <- flexlab_env()
  conf <- file.path(env$home, "Library", "Application Support", "elmflex", "flexlab.conf")
  dir.create(dirname(conf), recursive = TRUE)
  writeLines(c("OPEN_AT_LOGIN=yes", 'EXTRA_URLS="x"'), conf)
  r <- run_opener(env, c("open-at-login", "off"), script = "elmflex-service.sh")
  expect_equal(r$status, 0L, info = paste(r$out, collapse = "\n"))
  expect_setequal(readLines(conf), c("OPEN_AT_LOGIN=no", 'EXTRA_URLS="x"'))
  run_opener(env, c("open-at-login", "on"), script = "elmflex-service.sh")
  expect_true("OPEN_AT_LOGIN=yes" %in% readLines(conf))
  expect_false(run_opener(env, c("open-at-login", "maybe"), script = "elmflex-service.sh")$status == 0L)
})

test_that("Orion (and other scriptable browsers) are asked too", {
  skip_if_no_bash()
  env <- flexlab_env(tabs = c("https://localhost/login.php", "http://localhost:3838/"))
  r <- run_opener(env, extra = "RUNNING=Orion")
  expect_length(r$opened, 0)
  expect_match(readLines(file.path(env$root, "asked")), 'tell application "Orion"', fixed = TRUE)
})

test_that("a browser that never answers does not hold up the opening", {
  skip_if_no_bash()
  env <- flexlab_env(tabs = "https://localhost/")
  t0 <- Sys.time()
  r <- run_opener(env, extra = "HANG=1")
  expect_lt(as.numeric(difftime(Sys.time(), t0, units = "secs")), 30)
  expect_equal(r$opened, c("https://localhost", "http://localhost:3838"))
})
