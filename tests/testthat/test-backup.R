# The backup scripts, run against a stand-in `docker` command. The real
# thing (mysqldump, restore into a throwaway MySQL, full restore) was run
# against eLabFTW 6.1.1 in Docker; see the tutorial.
backup_script <- function(name) {
  p <- system.file("macos", name, package = "elmflex")
  if (!nzchar(p)) p <- testthat::test_path("..", "..", "inst", "macos", name)
  p
}

fake_docker_env <- function(up = TRUE) {
  root <- tempfile("bk-"); dir.create(root)
  bin <- file.path(root, "bin"); dir.create(bin)
  writeLines(c("#!/bin/bash",
               if (up) "" else "[ \"$1\" = info ] && exit 1",
               "case \"$1\" in",
               "  info) exit 0 ;;",
               "  inspect) echo true ;;",
               "  exec) case \"$*\" in",
               "      *mysqldump*) printf -- '-- MySQL dump\\nCREATE TABLE t (id int);\\n-- Dump completed on 2026-12-03\\n' ;;",
               "      *COUNT*) echo 3 ;;",
               "    esac ;;",
               "esac"), file.path(bin, "docker"))
  Sys.chmod(file.path(bin, "docker"), "755")
  el <- file.path(root, "elabftw"); dir.create(file.path(el, "data", "uploads", "ab"), recursive = TRUE)
  writeLines("plate data", file.path(el, "data", "uploads", "ab", "abc.txt"))
  writeLines("SECRET_KEY=s3cret", file.path(el, ".env"))
  wd <- file.path(root, "wd"); dir.create(wd)
  writeLines("exp,status", file.path(wd, "runs_log.csv"))
  writeLines("ELABFTW_API_KEY=secret", file.path(root, ".Renviron"))
  list(root = root, bin = bin, el = el, wd = wd, dest = file.path(root, "backups"))
}

run_sh <- function(env, script, args = character(), extra = character()) {
  vars <- c(paste0("PATH=", env$bin, ":", Sys.getenv("PATH")), paste0("ELMFLEX_DIR=", env$wd),
            paste0("ELABFTW_DIR=", env$el), paste0("BACKUP_DEST=", env$dest), "TEST_WEEKDAY=0",
            paste0("HOME=", env$root), extra)
  out <- suppressWarnings(system2("env", c(shQuote(vars), "bash", shQuote(backup_script(script)), args),
                                  stdout = TRUE, stderr = TRUE))
  list(out = out, status = attr(out, "status") %||% 0L)
}

skip_if_no_bash <- function() {
  testthat::skip_on_os("windows")
  testthat::skip_if(Sys.which("bash") == "" || Sys.which("gzip") == "", "needs bash and gzip")
}

test_that("a backup holds the database, uploads, settings and checksums", {
  skip_if_no_bash()
  env <- fake_docker_env()
  r <- run_sh(env, "backup-elabftw.sh")
  expect_equal(r$status, 0L, info = paste(r$out, collapse = "\n"))
  b <- list.files(env$dest, pattern = "^elabftw-", full.names = TRUE)
  expect_length(b, 1)
  expect_true(all(file.exists(file.path(b, c("db.sql.gz", "counts.txt", "SHA256SUMS", "uploads/ab/abc.txt",
                                             "config/.env", "elmflex/runs_log.csv")))))
  expect_match(readLines(gzfile(file.path(b, "db.sql.gz")))[3], "Dump completed")
  expect_equal(readLines(file.path(b, "counts.txt")), paste0(c("experiments", "items", "users", "uploads"), "=3"))
  st <- elmflex:::read_kv(file.path(env$wd, "backup-status"))
  expect_equal(st$last_result, "ok")
  expect_equal(st$last_backup, b)
  expect_equal(as.character(file.mode(b)), "700")
  expect_equal(as.character(file.mode(env$dest)), "700")
  expect_equal(as.character(file.mode(file.path(b, "db.sql.gz"))), "600")
  expect_false(file.exists(file.path(b, "elmflex", "Renviron"))) # API key left out by default

  # The restore script checks the checksums before anything else.
  expect_equal(run_sh(env, "restore-elabftw.sh", "--list")$status, 0L)
  cat("changed\n", file = file.path(b, "uploads", "ab", "abc.txt"), append = TRUE)
  r <- run_sh(env, "restore-elabftw.sh", c("--test", shQuote(b)))
  expect_false(r$status == 0L)
  expect_match(paste(r$out, collapse = "\n"), "Checksums do not match")
})

test_that("old backups are deleted, keeping the newest few", {
  skip_if_no_bash()
  testthat::skip_if(Sys.which("touch") == "")
  env <- fake_docker_env()
  dir.create(env$dest)
  old <- file.path(env$dest, sprintf("elabftw-2026-01-0%d_020000", 1:4))
  for (d in old) dir.create(d)
  system2("touch", c("-t", "202601010200", shQuote(old)))
  r <- run_sh(env, "backup-elabftw.sh", extra = c("KEEP_DAYS=30", "KEEP_MIN=3"))
  expect_equal(r$status, 0L, info = paste(r$out, collapse = "\n"))
  left <- basename(list.files(env$dest, pattern = "^elabftw-"))
  expect_length(left, 3)
  expect_true(all(c("elabftw-2026-01-04_020000", "elabftw-2026-01-03_020000") %in% left))
})

test_that("a failed backup is recorded for the health check", {
  skip_if_no_bash()
  env <- fake_docker_env(up = FALSE)
  r <- run_sh(env, "backup-elabftw.sh")
  expect_false(r$status == 0L)
  st <- elmflex:::read_kv(file.path(env$wd, "backup-status"))
  expect_equal(st$last_result, "fail")
  expect_match(st$last_message, "Docker is not running")
  expect_length(list.files(env$dest, all.files = TRUE, no.. = TRUE), 0) # no half-written backup

  env2 <- fake_docker_env()
  r <- run_sh(env2, "backup-elabftw.sh", extra = "BACKUP_DEST=/Volumes/No Such Drive/backups")
  expect_false(r$status == 0L)
  expect_match(elmflex:::read_kv(file.path(env2$wd, "backup-status"))$last_message, "is not connected")
})
