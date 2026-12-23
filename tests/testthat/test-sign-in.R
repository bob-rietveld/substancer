test_that("a session is kept for its own address, and only for this user", {
  withr::local_envvar(
    SUBSTANCER_HOME = withr::local_tempdir(),
    SUBSTANCE_URL = "https://one.example/", SUBSTANCE_API_KEY = NA
  )
  expect_null(current_token())
  token <- list(access_token = "abc", expires_at = as.numeric(Sys.time()) + 3600)
  save_session(as_session(token, list(id = "me")))
  expect_equal(current_token(), "abc")
  if (.Platform$OS.type == "unix") expect_equal(format(file.mode(session_file())), "600")
  withr::local_envvar(SUBSTANCE_URL = "https://two.example")
  expect_null(current_token())
})

test_that("an API key goes first", {
  withr::local_envvar(SUBSTANCE_API_KEY = "key")
  expect_equal(require_token(), "key")
})

test_that("send() asks for a file it can read", {
  expect_error(send("nowhere.qmd"), "Can't find")
  file <- withr::local_tempfile(fileext = ".txt", lines = "x")
  expect_error(send(file), "takes a")
})
