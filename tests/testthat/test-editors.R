test_that("the menu items name functions that others can call", {
  items <- read.dcf(system.file("rstudio", "addins.dcf", package = "substancer"))
  expect_equal(ncol(items), 4)
  expect_true(all(items[, "Binding"] %in% getNamespaceExports("substancer")))
})

# An editor with this file open. `did` tells what was asked of it.
editor <- function(path, sure = TRUE, env = parent.frame()) {
  did <- new.env()
  did$all <- character()
  note <- function(...) did$all <- c(did$all, paste(...))
  local_mocked_bindings(
    isAvailable = function(...) TRUE,
    hasFun = function(...) TRUE,
    getSourceEditorContext = function(...) list(path = path),
    documentSave = function(id = NULL) note("save"),
    showQuestion = function(title, message, ...) {
      note("ask")
      sure
    },
    .package = "rstudioapi", .env = env
  )
  local_mocked_bindings(
    send = function(file, publish = FALSE, ...) {
      force(file) # The menu item reads the editor here.
      note("send", basename(file), publish)
    },
    .env = env
  )
  did
}

test_that("the open file is saved and sent", {
  file <- withr::local_tempfile(fileext = ".qmd", lines = "Hi")
  did <- editor(file)
  send_draft_addin()
  expect_equal(did$all, c("save", paste("send", basename(file), "FALSE")))
})

test_that("publishing asks first", {
  file <- withr::local_tempfile(fileext = ".qmd", lines = "Hi")
  did <- editor(file)
  publish_addin()
  expect_equal(did$all, c("save", "ask", paste("send", basename(file), "TRUE")))
  did <- editor(file, sure = FALSE)
  expect_null(publish_addin())
  expect_equal(did$all, c("save", "ask"))
})

test_that("a file that was never saved is not sent", {
  did <- editor("")
  expect_error(send_draft_addin(), "save it once")
  expect_equal(did$all, character())
})
