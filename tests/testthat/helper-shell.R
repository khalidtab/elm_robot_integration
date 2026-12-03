# For tests of the shell scripts in inst/macos.
backup_script <- function(name) {
  p <- system.file("macos", name, package = "elmflex")
  if (!nzchar(p)) p <- testthat::test_path("..", "..", "inst", "macos", name)
  p
}

skip_if_no_bash <- function() {
  testthat::skip_on_os("windows")
  testthat::skip_if(Sys.which("bash") == "" || Sys.which("gzip") == "", "needs bash and gzip")
}

