slider <- function(name, values, value = values[[1]]) {
  list(name = name, type = "number", value = as.character(value), values = as.character(values))
}
run_all <- function(text, controls, files = list()) {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  for (name in names(files)) writeLines(files[[name]], file.path(dir, name))
  file <- file.path(dir, "report.qmd")
  writeLines(text, file)
  run_file(file, read_text(file), file.path(dir, "out"), controls, all = TRUE)
}
at <- function(got, ...) {
  Filter(function(v) identical(unclass(v$values), c(...)), got$variants)[[1]]
}
output <- function(variant, index) {
  Filter(function(c) c$index == index, variant$chunks)[[1]]$output
}

test_that("only what depends on a control runs again, with the variables it had", {
  skip_on_cran()
  got <- run_all(c(
    "```{r}", "cat('once\\n', file = 'log', append = TRUE)", "x <- 10", "```",
    "```{r}", "y <- x + params$n", "```",
    "```{r}", "print(y)", "```",
    "Now `r y` and `r x`.", "",
    "```{r}", "x <- 0; y <- 5", "```",
    "```{r}", "print(y)", "```",
    "```{r}", "readLines('log')", "```"
  ), list(slider("n", 1:3, 2)))
  expect_length(got$variants, 3)
  one <- at(got, "1")
  expect_equal(vapply(one$chunks, `[[`, 1L, "index"), 1:2)
  expect_equal(output(one, 2), "[1] 11")
  expect_equal(one$inline, list(list(index = 0L, value = "11")))
  expect_equal(output(at(got, "3"), 2), "[1] 13")
  expect_equal(got$chunks[[3]]$output, "[1] 12")
  expect_equal(got$chunks[[6]]$output, '[1] "once"')
  expect_equal(got$skipped, character())
})

test_that("controls are apart unless they change the same results", {
  skip_on_cran()
  text <- c(
    "```{r}", "params$a", "```", "```{r}", "params[['b']]", "```",
    "```{r}", "f <- y ~ poly(x, params$c)", "f2 <- function() params$b", "```", "```{r}", "f2()", "```"
  )
  controls <- list(slider("a", 1:4), slider("b", 1:3), slider("c", 1:2), slider("d", 1:9))
  got <- run_all(text, controls)
  expect_length(got$variants, 4 + 3 * 2)
  expect_equal(unclass(got$variants[[5]]$controls), c("b", "c"))
  expect_match(got$skipped, "No code reads params$d", fixed = TRUE)
  expect_error(
    run_all("`r params$a + params$b`", list(slider("a", 1:20), slider("b", 1:20))),
    "params$a and params$b can be at 400 positions", fixed = TRUE
  )
})

test_that("random numbers stay the same, unless a control sets the seed", {
  skip_on_cran()
  got <- run_all(c(
    "```{r}", "set.seed(1)", "```",
    "```{r}", "params$n + round(runif(1), 6) * 0", "invisible(rnorm(params$n))", "```",
    "```{r}", "z <- runif(1)", "cat(params$n * 0 + z)", "```"
  ), list(slider("n", 1:3)))
  expect_equal(output(at(got, "3"), 2), got$chunks[[3]]$output)
  seeds <- run_all(c("```{r}", "set.seed(params$s)", "```", "```{r}", "runif(1)", "```"), list(slider("s", 1:3)))
  told <- vapply(seeds$variants, output, "", index = 1)
  expect_equal(length(unique(told)), 3)
  set.seed(2)
  expect_equal(output(at(seeds, "2"), 1), paste(utils::capture.output(runif(1)), collapse = "\n"))
})

test_that("scripts, glue and choices are followed", {
  skip_on_cran()
  region <- list(name = "region", type = "text", value = "North", values = c("North", "South"))
  got <- run_all(c(
    "```{r}", "source('helpers.R')", "```", "```{r}", "say()", "```",
    "```{r}", "cat(gsub('{params$region}', 'x', '{params$region}', fixed = TRUE))", "```"
  ), list(region), list(helpers.R = "say <- function() params$region"))
  expect_equal(output(at(got, "South"), 1), '[1] "South"')
  expect_length(got$variants[[1]]$chunks, 3)
})

test_that("problems at one position say which", {
  skip_on_cran()
  expect_error(
    run_all(c("```{r}", "if (params$n > 2) stop('too big')", "```"), list(slider("n", 1:3))),
    "With n at 3: .*too big"
  )
  expect_error(
    run_all(c("```{r, eval=params$n > 1}", "1", "```", "`r params$n`"), list(slider("n", 1:3))),
    "can't decide which chunks run"
  )
  got <- run_all(c("```{r}", "e <- new.env(); e$n <- 0", "```", "```{r}", "e$n <- e$n + params$n; e$n", "```"),
    list(slider("n", 1:3)))
  expect_match(got$skipped, "in place")
})

test_that("each position has its own plots", {
  skip_on_cran()
  dir <- withr::local_tempdir()
  file <- file.path(dir, "p.qmd")
  text <- "```{r}\nplot(seq_len(params$n))\n```\n"
  got <- run_file(file, text, file.path(dir, "out"), list(slider("n", 2:4)), all = TRUE)
  plots <- unlist(lapply(got$variants, function(v) v$chunks[[1]]$plots))
  expect_length(unique(tools::md5sum(plots)), 3)
  expect_equal(got$skipped, character())
  sent <- document_body(file, text, list(texts = character(), images = character()), got)
  expect_length(sent$files, 4)
  expect_equal(sent$body$chunks[[1]]$plots, list(0L))
  expect_setequal(vapply(sent$body$variants, function(v) v$chunks[[1]]$plots[[1]], 1L), 1:3)
})
