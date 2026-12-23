run <- function(text, files = list()) {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  for (name in names(files)) writeLines(files[[name]], file.path(dir, name))
  file <- file.path(dir, "report.qmd")
  writeLines(text, file)
  run_file(file, read_text(file), file.path(dir, "out"))
}

test_that("each chunk keeps its own output, messages, plots and errors", {
  skip_on_cran()
  got <- run(c(
    "---", "params:", "  n: 2", "  k: {value: 3, input: slider}", "---",
    "```{r}", "#| label: one", "x <- read.csv('d.csv')", "message('hello')", "x", "print(1:2)", "```",
    "", "Sum `r sum(x$a)`, `{r} params$n` and `r params$k`.", "",
    "```{r}", "#| eval: false", "never()", "```",
    "```{r, error=TRUE}", "plot(1)", "stop('on purpose')", "```",
    "```{python}", "1 + 1", "```"
  ), list(d.csv = c("a", "1", "2")))
  expect_length(got$chunks, 2)
  one <- got$chunks[[1]]
  # Without the chunk's options, which Substance reads from the file.
  expect_equal(one$code, "x <- read.csv('d.csv')\nmessage('hello')\nx\nprint(1:2)")
  lines <- strsplit(one$output, "\n")[[1]]
  expect_equal(lines[c(1, 3)], c("! hello", "[1] 1 2"))
  table <- jsonlite::fromJSON(sub("^\035", "", lines[[2]]), simplifyVector = FALSE)
  expect_equal(table$rows[[2]]$c, list("2"))
  expect_false(one$failed)
  two <- got$chunks[[2]]
  expect_true(two$failed)
  expect_equal(two$output, "! Error: on purpose")
  expect_length(two$plots, 1)
  expect_equal(
    vapply(got$values, function(v) paste(v$code, v$value), ""),
    c("sum(x$a) 3", "params$n 2", "params$k 3")
  )
})

test_that("printing into a string stays plain text", {
  skip_on_cran()
  got <- run(c("```{r}", "x <- capture.output(print(data.frame(a = 1)))", "cat(x, sep = '\\n')", "```"))
  expect_equal(got$chunks[[1]]$output, "  a\n1 1")
})

test_that("an error stops the file and says where", {
  skip_on_cran()
  expect_error(run(c("```{r}", "#| label: broken", "stop('no data')", "```")), "chunk broken.*no data")
})

test_that("defaults come from the front matter", {
  meta <- front_matter("---\nfig-width: 5\nexecute:\n  echo: false\n  output: false\nformat:\n  html:\n    fig-width: 6\n---\n")
  expect_equal(chunk_defaults(meta), list(fig.width = 6, echo = FALSE))
})

test_that("only true and false are logical in the front matter", {
  meta <- front_matter("---\nparams:\n  n: yes\n  on: true\n  d: !r 1 + 1\n---\n")
  expect_equal(meta$params, list(n = "yes", on = TRUE, d = 2))
})

test_that("values are written as in Substance", {
  expect_equal(format_value(NULL), "")
  expect_equal(format_value(c(1.5, 2)), "1.5, 2")
  expect_equal(format_value(factor("a")), "a")
  expect_equal(format_value(as.Date("2026-01-02")), "2026-01-02")
  expect_equal(format_value(list(1)), "<list>")
})

test_that("a file with Windows line ends runs the same", {
  skip_on_cran()
  dir <- withr::local_tempdir()
  source <- "---\r\nparams:\r\n  n: 2\r\n---\r\n```{r}\r\nparams$n\r\n```\r\n"
  got <- run_file(file.path(dir, "x.qmd"), source, file.path(dir, "out"))
  expect_equal(got$chunks[[1]]$output, "[1] 2")
})
