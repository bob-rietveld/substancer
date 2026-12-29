test_that("a package's DESCRIPTION is read as a reader needs it", {
  about <- about_package(small_package())
  expect_equal(about$title, "Small Things to Count")
  expect_equal(about$source, "https://github.com/someone/small")
  # Not their address.
  expect_equal(about$authors, list("Ann Other"))
  expect_false(about$dev)
  expect_false(about$compiled)
  expect_true(about_package(small_package("1.2.0.9000"))$dev)
  expect_error(about_package(withr::local_tempdir()), "no R package")
})

test_that("the way is asked once and kept in the package", {
  dir <- small_package()
  expect_equal(chosen_way(dir, NULL, NULL), "converted")
  expect_equal(chosen_way(dir, NULL, "docs"), "hosted")
  save_way(dir, "hosted")
  expect_equal(chosen_way(dir, NULL, NULL), "hosted")
  expect_equal(chosen_way(dir, "converted", NULL), "converted")
  expect_true("^_substance\\.yml$" %in% readLines(file.path(dir, ".Rbuildignore")))
  expect_error(chosen_way(dir, "other", NULL), "converted")
})

test_that("help pages become Markdown, with links and their stage", {
  help <- read_help(small_package())
  count <- help$count_it
  expect_equal(count$path, "reference/count_it")
  # A badge of one argument isn't about the function.
  expect_null(count$lifecycle)
  expect_equal(help$old_one$lifecycle, "deprecated")
  text <- paste(unlist(reference_page(count, about_package(small_package()), find_topic(help, "small", "small"))), collapse = "\n")
  expect_match(text, "[`old_one`](https://package.invalid/reference/old_one)", fixed = TRUE)
  expect_match(text, "[`vignette(\"small\")`](https://package.invalid/articles/small)", fixed = TRUE)
  expect_match(text, "A *vector*, 100% yours.", fixed = TRUE)
  files <- example_files(count$rd, "small")
  expect_match(files$shown, "library(small)\n# First\nx <- 1:3\ncount_it(x)\n```", fixed = TRUE)
  expect_match(files$shown, "count_it(web())", fixed = TRUE)
  expect_no_match(files$run, "count_it(web())", fixed = TRUE)
})

test_that("examples are split under what shows something", {
  expect_equal(split_steps("a <- 1\na\nf(a,\n  b)\n# last\nb <- 2"), c("a <- 1\na", "f(a,\n  b)", "# last\nb <- 2"))
  # What is added to a plot has to stay with it.
  expect_equal(split_steps("plot(1)\n\nlines(2)\nplot(3)"), c("plot(1)\n\nlines(2)", "plot(3)"))
  expect_length(split_steps("par(mfrow = c(1, 2))\nplot(1)\n\nplot(2)"), 1)
  # Code that isn't R stays as it is.
  expect_equal(split_steps("a b c"), "a b c")
})

test_that("the groups come from _pkgdown.yml, and nothing gets lost", {
  about <- about_package(small_package())
  groups <- reference_groups(read_help(about$dir), about$config$reference)
  expect_equal(groups[[1]]$title, "Functions")
  expect_length(groups[[1]]$pages, 2)
  about <- about_package(small_package(config = c(
    "reference:", "- title: Counting", "  contents: starts_with(\"count\")"
  )))
  groups <- reference_groups(read_help(about$dir), about$config$reference)
  expect_equal(vapply(groups, function(g) g$title, ""), c("Counting", "Other"))
  expect_equal(unlist(groups[[1]]$pages), "reference/count_it")
})

test_that("the groups go along, for updates from CRAN", {
  config <- pkgdown_config(small_package(config = c(
    "url: https://example.com", "reference:", "- title: Counting", "  desc: \"It's: all\"", "  contents: [starts_with(\"count\"), old_one]"
  )))
  again <- yaml::yaml.load(groups_of(config))
  expect_equal(names(again), "reference")
  expect_equal(again$reference, config$reference)
  expect_null(groups_of(pkgdown_config(small_package())))
  withr::local_envvar(GITHUB_ACTIONS = "true")
  expect_equal(sent_by(), "github")
})

test_that("README and NEWS get links and lose the title and logo", {
  about <- about_package(small_package())
  find <- find_topic(read_help(about$dir), about$name)
  home <- home_page(about, find)
  expect_no_match(home$text, "logo|# small")
  expect_match(home$text, "[`count_it()`](https://package.invalid/reference/count_it)", fixed = TRUE)
  expect_match(news_page(about, find)$text, "https://github.com/someone/small/issues/12", fixed = TRUE)
})

test_that("a long changelog keeps its newest versions", {
  text <- "# 1.1\n\n* New.\n\n# 1.0\n\n* Old.\n\n# 0.9\n\n* First."
  expect_equal(newest_news(text, 1000), text)
  expect_equal(newest_news(text, 32), "# 1.1\n\n* New.\n\n# 1.0\n\n* Old.")
  expect_equal(newest_news("no headings at all", 5), "no he")
})

test_that("a package is sent in parts, and goes online last", {
  skip_on_cran()
  # A page in two groups is sent once.
  dir <- small_package(config = c(
    "reference:", "- title: Counting", "  contents: count_it", "- title: All", "  contents: matches(\".*\")"
  ))
  asked <- list()
  local_mocked_bindings(
    require_token = function() "token",
    upload = function(paths, token) as.list(paste0("id-", seq_along(unname(paths)))),
    post = function(path, body, token) {
      asked[[length(asked) + 1]] <<- list(path = path, body = body)
      switch(path,
        "/r/package/target" = list(site = NULL),
        "/r/package/start" = list(site = "site-1"),
        "/r/package/finish" = list(url = "https://a.substance.page/small"),
        list()
      )
    }
  )
  suppressMessages(expect_equal(send_package(dir, open = FALSE), "https://a.substance.page/small"))
  paths <- vapply(asked, function(x) x$path, "")
  expect_equal(paths[[1]], "/r/package/target")
  expect_lt(match("/r/package/start", paths), match("/r/package/pages", paths))
  expect_equal(paths[[length(paths)]], "/r/package/finish")
  pages <- unlist(lapply(asked[paths == "/r/package/pages"], function(x) x$body$pages), recursive = FALSE)
  names(pages) <- vapply(pages, function(p) p$path, "")
  expect_setequal(names(pages), c("", "reference/count_it", "reference/old_one", "articles/small", "news"))
  outputs <- vapply(pages[["reference/count_it"]]$chunks, function(chunk) chunk$output, "")
  expect_equal(trimws(outputs), c("[1] 3", "[1] 3"))
  expect_equal(trimws(pages[["articles/small"]]$chunks[[1]]$output), "[1] 4")
})

test_that("a finished website is sent as one file", {
  dir <- small_package()
  site <- withr::local_tempdir()
  sent <- NULL
  local_mocked_bindings(
    require_token = function() "token",
    upload = function(paths, token) {
      sent <<- utils::unzip(paths, list = TRUE)$Name
      list("id-1")
    },
    post = function(path, body, token) if (path == "/r/package/hosted") list(url = "https://a.substance.page/small/") else list()
  )
  suppressMessages(expect_error(send_package(dir, site = site, open = FALSE), "index.html"))
  writeLines("<p>Hi", file.path(site, "index.html"))
  dir.create(file.path(site, "reference"))
  writeLines("<p>Hi", file.path(site, "reference", "a.html"))
  suppressMessages(send_package(dir, site = site, open = FALSE))
  expect_true(all(c("index.html", "reference/a.html") %in% sent))
})

test_that("the workflow is valid, and another one isn't replaced", {
  dir <- small_package()
  file <- suppressMessages(use_package_action(dir, "hosted"))
  workflow <- yaml::read_yaml(file)
  # So one run that hangs doesn't hold up the pushes after it.
  expect_true(workflow$concurrency$`cancel-in-progress`)
  expect_equal(workflow$jobs$website$`timeout-minutes`, 60)
  steps <- workflow$jobs$website$steps
  last <- steps[[length(steps)]]
  expect_equal(last$run, "substancer::send_package(how = \"hosted\")")
  expect_equal(last$env$SUBSTANCE_API_KEY, "${{ secrets.SUBSTANCE_API_KEY }}")
  expect_match(read_text(file), "any::pkgdown", fixed = TRUE)
  suppressMessages(use_package_action(dir, "converted"))
  expect_no_match(read_text(file), "pkgdown", fixed = TRUE)
  writeLines("name: mine", file)
  expect_error(use_package_action(dir), "another")
})
