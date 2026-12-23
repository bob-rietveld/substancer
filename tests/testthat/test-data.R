folder <- function(...) {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  dir.create(file.path(dir, "data"))
  for (name in c(...)) writeLines("x\n1", file.path(dir, name))
  file.path(normalizePath(dir), "report.qmd")
}

test_that("files that the code names are found", {
  file <- folder("data/a.csv", "b.csv", "c.csv", "d.csv", "unused.csv", "report.qmd")
  writeLines("read.csv('d.csv')", file.path(dirname(file), "helpers.R"))
  source <- paste(c(
    "Text about unused.csv", "```{r}", "#| label: x", "a <- read.csv(file.path('data', 'a.csv'))",
    "b <- read.csv(\"b.csv\"); source('helpers.R'); 'data'; read.csv('https://x.org/a.csv')", "```",
    "It has `r nrow(read.csv('c.csv'))` rows.", "```{python}", "open('unused.csv')", "```"
  ), collapse = "\n")
  expect_equal(named_files(file, source), c("data/a.csv", "b.csv", "helpers.R", "d.csv", "c.csv"))
})

test_that("nothing goes public without a question", {
  file <- folder("b.csv", "it's.csv")
  source <- "```{r}\nread.csv('b.csv')\n```\n"
  local_mocked_bindings(interactive = function() FALSE, .package = "base")
  expect_error(reader_files(TRUE, file, source), 'data = c("b.csv")', fixed = TRUE)
  expect_equal(names(reader_files("b.csv", file, source)), "b.csv")
  expect_equal(names(reader_files(TRUE, file, "```{r}\n1\n```\n")), character())
  expect_error(reader_files("no.csv", file, source), "Can't find")
  expect_error(send(file, data = TRUE), "Can't find|publish = TRUE")
})

test_that("paths that only work here are refused", {
  file <- folder("b.csv")
  place <- file.path(dirname(file), "b.csv")
  source <- sprintf("```{r}\nread.csv('%s')\n```\n", place)
  expect_error(reader_files(TRUE, file, source), "can't have a file at")
  expect_equal(
    is_far(c("a/b.csv", "../b.csv", "../../../../../b.csv", "~/b.csv", "C:/b.csv", "a\\b.csv")),
    c(FALSE, FALSE, TRUE, TRUE, TRUE, TRUE)
  )
})

test_that("too much data is refused", {
  file <- folder("b.csv")
  local_mocked_bindings(MAX_DATA = 2)
  expect_error(reader_files("b.csv", file, ""), "too much data")
})

test_that("packages in the code are found", {
  expect_setequal(
    packages_in(c("library(dplyr); if (x) stats::sd(y)", "require('sf')", "library(p, character.only = TRUE)")),
    c("dplyr", "stats", "sf")
  )
})
