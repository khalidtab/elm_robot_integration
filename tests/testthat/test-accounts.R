# A minimal eLabFTW users/teams API, shaped like eLabFTW 6.1.1's answers.
fake_users_world <- function() {
  w <- new.env()
  w$users <- list(list(userid = 1L, email = "lab.admin@example.test", is_sysadmin = 1L, teams = list(list(id = 1L))),
                  list(userid = 2L, email = "ada@example.test", is_sysadmin = 0L, teams = list(list(id = 2L))))
  w$teams <- list(list(id = 1L, name = "Default team"), list(id = 2L, name = "BIOL 301"))
  w$calls <- character()
  w
}
users_handler <- function(w) {
  function(req) {
    u <- httr2::url_parse(req$url)
    p <- strsplit(sub("^/api/v2/", "", u$path), "/")[[1]]
    verb <- req$method %||% if (!is.null(req$body)) "POST" else "GET"
    body <- req$body$data
    w$calls <- c(w$calls, paste(verb, paste(p, collapse = "/")))
    if (identical(p, c("users", "me"))) return(json_resp(w$users[[1]]))
    if (identical(p, c("teams", "current"))) return(json_resp(w$teams[[1]]))
    if (identical(p, "teams")) return(json_resp(w$teams))
    if (identical(p, "users") && verb == "GET") {
      q <- u$query$q
      return(json_resp(Filter(function(x) grepl(q, x$email, fixed = TRUE), w$users)))
    }
    if (identical(p, "users") && verb == "POST") {
      if (any(vapply(w$users, function(x) x$email == tolower(body$email), TRUE))) {
        return(json_resp(list(code = 400L, message = "An active account already exists with this email.", description = ""), 400L))
      }
      id <- length(w$users) + 1L
      w$users[[id]] <- c(list(userid = id, email = tolower(body$email), teams = list(list(id = body$team))), body)
      return(json_resp(list(), 201L, list(Location = paste0("https://elab.test/api/v2/users/", id))))
    }
    if (p[1] == "users" && length(p) == 2) {
      id <- as.integer(p[2])
      if (verb == "GET") return(json_resp(w$users[[id]]))
      if (identical(body$action, "add")) w$users[[id]]$teams <- c(w$users[[id]]$teams, list(list(id = body$team)))
      if (identical(body$action, "updatepassword")) w$users[[id]]$password <- body$password
      return(json_resp(w$users[[id]]))
    }
    stop("unhandled ", verb, " ", req$url)
  }
}

class_csv <- function() {
  f <- tempfile(fileext = ".csv")
  writeLines(c("﻿First Name,Surname,E-mail,Student ID",
               "Grace,Hopper,Grace.Hopper@Example.test,1",
               "Ada,Student,ada@example.test,2",
               "Rosalind,Franklin,not-an-email,3",
               "Barbara,,barbara@example.test,4",
               "Marie,Curie,marie@example.test,5",
               "Marie,Curie,MARIE@example.test,6",
               ",,,"), f, useBytes = TRUE)
  f
}

test_that("read_class_list matches columns loosely and flags bad rows", {
  d <- read_class_list(class_csv())
  expect_equal(nrow(d), 6)
  expect_equal(d$email[1], "grace.hopper@example.test")
  expect_equal(d$problem, c("", "", "email missing or not valid", "first or last name missing", "",
                            "same email as an earlier row"))
  f <- tempfile(fileext = ".csv")
  writeLines(c("name,mail", "A,a@b.c"), f)
  expect_error(read_class_list(f), "no first name column")
})

test_that("a dry run reads but changes nothing", {
  w <- fake_users_world()
  httr2::local_mocked_responses(users_handler(w))
  capture.output(res <- class_accounts(class_csv(), cfg = test_cfg()))
  expect_equal(res$action[1:2], c("would create", "would add to team"))
  expect_false(any(grepl("^(POST|PATCH)", w$calls)))
  expect_length(w$users, 2)
})

test_that("accounts are created as users with passwords, existing ones added to the team", {
  w <- fake_users_world()
  httr2::local_mocked_responses(users_handler(w))
  out <- tempfile(fileext = ".csv")
  capture.output(res <- class_accounts(class_csv(), cfg = test_cfg(), dry_run = FALSE,
                                       valid_until = as.Date("2027-04-30"), out = out))
  expect_equal(res$action, c("created", "added to team", "skipped: email missing or not valid",
                             "skipped: first or last name missing", "created", "skipped: same email as an earlier row"))
  grace <- w$users[[3]]
  expect_equal(grace$usergroup, 4L)
  expect_equal(grace$team, 1L)
  expect_equal(grace$valid_until, "2027-04-30")
  expect_equal(grace$password, res$password[1])
  expect_match(res$password[1], "^[A-Za-z2-9]{4}-[A-Za-z2-9]{4}-[a-z]{3}[2-9]$")
  expect_null(w$users[[2]]$password) # existing account: password untouched
  expect_true(file.exists(out))
  expect_true(file.exists(sub("\\.csv$", ".html", out)))
  if (.Platform$OS.type == "unix") expect_equal(as.character(file.mode(out)), "600")
  expect_match(paste(readLines(sub("\\.csv$", ".html", out)), collapse = ""), "Grace Hopper", fixed = FALSE)

  # Again: nothing new.
  capture.output(res2 <- class_accounts(class_csv(), cfg = test_cfg(), dry_run = FALSE, out = out))
  expect_equal(res2$action[c(1, 2, 5)], rep("exists", 3))
})

test_that("a team can be named, and an unknown team is an error", {
  w <- fake_users_world()
  httr2::local_mocked_responses(users_handler(w))
  capture.output(res <- class_accounts(class_csv(), team = "biol 301", cfg = test_cfg()))
  expect_equal(res$action[2], "exists")
  expect_error(class_accounts(class_csv(), team = "Nope", cfg = test_cfg()), "No eLabFTW team called 'Nope'")
})

test_that("temporary passwords are long and varied", {
  pw <- replicate(50, elmflex:::temp_password())
  expect_true(all(nchar(pw) == 14))
  expect_true(all(grepl("[A-Z]", pw) & grepl("[a-z]", pw) & grepl("[0-9]", pw)))
  expect_false(any(grepl("[01lIO]", pw)))
  expect_gt(length(unique(pw)), 45)
})
