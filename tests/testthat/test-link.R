test_that("the document of a file is remembered next to it", {
  withr::local_envvar(SUBSTANCE_URL = NA)
  dir <- withr::local_tempdir()
  file <- file.path(dir, "a.qmd")
  expect_null(linked_document(file))
  save_link(file, list(documentId = "one", url = "https://x/doc/one"))
  save_link(file.path(dir, "b.qmd"), list(documentId = "two", url = "https://x/doc/two"))
  expect_equal(linked_document(file), "one")
  expect_equal(linked_document(file.path(dir, "b.qmd")), "two")
  expect_match(readLines(links_file(file))[[1]], "^# The documents")

  # A document on another server is another document.
  withr::local_envvar(SUBSTANCE_URL = "http://127.0.0.1:3211")
  expect_null(linked_document(file))
  save_link(file, list(documentId = "three", url = "http://x/doc/three"))
  expect_equal(linked_document(file), "three")

  writeLines("a: [", links_file(file))
  expect_error(linked_document(file), "valid YAML")
})

test_that("a repository on GitHub is recognised by its address", {
  name <- list(owner = "me", repo = "my.site")
  expect_equal(github_name("https://github.com/me/my.site.git"), name)
  expect_equal(github_name("https://user@github.com/me/my.site"), name)
  expect_equal(github_name("git@github.com:me/my.site.git"), name)
  expect_equal(github_name("ssh://git@github.com/me/my.site/"), name)
  expect_null(github_name("https://gitlab.com/me/my.site.git"))
  expect_null(github_name(NULL))
})

test_that("a file's place in its repository is found", {
  skip_if(Sys.which("git") == "")
  dir <- withr::local_tempdir()
  posts <- file.path(dir, "my posts")
  dir.create(posts)
  file <- file.path(posts, "a.qmd")
  file.create(file)
  expect_null(repository_of(file))
  git <- function(...) system2("git", c("-C", shQuote(dir), ...), stdout = FALSE, stderr = FALSE)
  git("init")
  expect_null(repository_of(file))
  git("remote", "add", "origin", "https://github.com/me/site.git")
  expect_equal(repository_of(file), list(owner = "me", repo = "site", path = "my posts/a.qmd"))
})

test_that("send() stops before the code runs when it can't end well", {
  target <- function(...) {
    local_mocked_bindings(post = function(path, body, token) list(...), .env = parent.frame())
  }
  check <- function(...) check_target("a.qmd", list(), publish = TRUE, ..., token = "t")
  target(state = "update")
  expect_equal(check(overwrite = FALSE), "t")
  target(state = "edited", title = "Fuel", url = "https://x")
  expect_error(check(overwrite = FALSE), "Fuel.*was changed in Substance")
  expect_equal(check(overwrite = TRUE), "t")
  target(state = "missing")
  expect_error(check(overwrite = TRUE), "is gone")
  target(state = "new", problem = list(problem = "Set up your {publication} first.", signIn = FALSE))
  expect_error(check(overwrite = FALSE), "Set up your {publication} first.", fixed = TRUE)
})
