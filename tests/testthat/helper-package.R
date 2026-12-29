# A small package with what matters for its website.
small_package <- function(version = "1.2.0", config = NULL, env = parent.frame()) {
  dir <- file.path(withr::local_tempdir(.local_envir = env), "small")
  for (folder in c("R", "man/figures", "vignettes")) dir.create(file.path(dir, folder), recursive = TRUE)
  put <- function(path, ...) write_utf8(c(...), file.path(dir, path))
  put("DESCRIPTION",
      "Package: small", paste("Version:", version), "Title: Small 'Things' to Count",
      "Description: Counts.", "License: MIT + file LICENSE", "Encoding: UTF-8",
      "Authors@R: person('Ann', 'Other', email = 'ann@example.com', role = c('aut', 'cre'))",
      "URL: https://github.com/someone/small, https://example.com")
  put("NAMESPACE", "export(count_it)", "export(old_one)")
  put("R/count.R", "count_it <- function(x, sort = FALSE) length(x)", "old_one <- function() 1")
  put("man/count_it.Rd",
      "% Please edit documentation in R/count.R",
      "\\name{count_it}", "\\alias{count_it}", "\\title{Count it}",
      "\\usage{count_it(x, sort = FALSE)}",
      "\\arguments{\\item{x}{A \\emph{vector}, 100\\% yours.}",
      "\\item{sort}{\\figure{lifecycle-deprecated.svg} Not used.}}",
      "\\description{Counts like \\code{\\link{old_one}} and \\code{\\link[base]{length}}, see \\code{vignette(\"small\")}.}",
      "\\examples{", "# First ----------------------", "x <- 1:3", "count_it(x)", "count_it(x, TRUE)",
      "\\dontrun{", "count_it(web())", "}", "}")
  put("man/old_one.Rd",
      "\\name{old_one}", "\\alias{old_one}", "\\title{Old}", "\\usage{old_one()}",
      "\\description{", "\\ifelse{html}{\\figure{lifecycle-deprecated.svg}}{\\strong{[Deprecated]}}", "", "It is old.}")
  put("vignettes/small.Rmd", "---", "title: Start here", "output: html_document", "---", "",
      "Use `count_it()`.", "", "```{r}", "small::count_it(1:4)", "```")
  put("README.md", "# small <img src=\"man/figures/logo.svg\" align=\"right\" />", "",
      "It counts with `count_it()`.")
  put("NEWS.md", "# small 1.2.0", "", "* `count_it()` counts (#12).")
  put("man/figures/logo.svg", "<svg xmlns=\"http://www.w3.org/2000/svg\"/>")
  if (!is.null(config)) put("_pkgdown.yml", config)
  dir
}
