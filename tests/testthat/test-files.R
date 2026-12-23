test_that("includes are put in, also in each other", {
  texts <- c("a.qmd" = "---\ntitle: x\n---\nA\n\n{{< include b.qmd >}}", "b.qmd" = "B")
  expect_equal(
    expand_includes("One\r\n{{< include a.qmd >}}\n{{< include c.qmd >}}", texts),
    "One\nA\n\nB\n{{< include c.qmd >}}"
  )
})

test_that("a file is found from the document, and only if the document names it", {
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "posts"))
  file.create(file.path(dir, c("_quarto.yml", "top.png")), file.path(dir, "posts", "a b.png"))
  file <- file.path(dir, "posts", "x.qmd")
  text <- "![](a%20b.png) ![](/top.png)"
  expect_match(place_of("a%20b.png", file, text), "a b.png$")
  expect_match(place_of("/top.png", file, text), "top.png$")
  expect_null(place_of("../_quarto.yml", file, text))
  expect_null(place_of("https://example.com/a.png", file, "https://example.com/a.png"))
})

test_that("R code is recognised", {
  expect_true(has_r("Text\n```{r}\n1\n```"))
  expect_true(has_r("``` {r, echo=FALSE}\n1\n```"))
  expect_true(has_r("It is `r 1 + 1`."))
  expect_false(has_r("```{python}\n1\n```\n`rnorm`"))
})

test_that("each image is sent once", {
  dir <- withr::local_tempdir()
  image <- file.path(dir, "a.png")
  writeBin(as.raw(1:3), image)
  used <- list(texts = character(), images = c("a.png" = image, "./a.png" = image))
  results <- list(chunks = list(list(code = "x", output = "", plots = image, failed = FALSE)), values = list())
  body <- document_body(file.path(dir, "x.qmd"), "text", used, results)
  expect_length(body$files, 1)
  expect_equal(body$files[[1]], list(type = "image/png", data = "AQID"))
  expect_equal(body$images, list(list("a.png", 0L), list("./a.png", 0L)))
  expect_equal(body$chunks[[1]]$plots, list(0L))
})
