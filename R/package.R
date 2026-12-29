#' Put the website of an R package on Substance
#'
#' Makes a website of a package on your publication on Substance, or updates it: a
#' page for each help page with the results of its examples, the vignettes, the
#' README and the news. It looks like the rest of your publication, and readers can
#' change the examples and run them in their own browser.
#'
#' # Converted or hosted
#'
#' - `how = "converted"` makes pages of Substance from the package itself. They take
#'   the theme of your publication, and your logo if the package has one in
#'   `man/figures/logo.svg` or `logo.png`. This needs no pkgdown.
#' - `how = "hosted"` puts a finished website online as it is: the one that pkgdown
#'   builds, or the folder you name in `site`. Choose it for a site with a design or
#'   extensions of its own.
#'
#' You can go from one to the other whenever you want: the address stays the same.
#' The choice is kept in `_substance.yml` in the package, so you make it once.
#'
#' # Released and in development
#'
#' As with pkgdown, a version such as 1.2.0 is a release, and one with a fourth part,
#' such as 1.2.0.9000, is in development. The release is at the address of the
#' site, and the version in development under `/dev`, so readers of the release
#' don't see what isn't out yet. Until there is a release, the version in development
#' is at both. A hosted site has one version: the last one you sent.
#'
#' # What it takes from the package
#'
#' The groups of functions and articles come from `_pkgdown.yml`, if there is one.
#' Without it, the functions are grouped by their `@family`. The package is installed in
#' a temporary library, and its examples and vignettes run on your computer. An
#' example that stops with an error shows the error. Examples in `\dontrun{}` are
#' shown and don't run.
#'
#' Vignettes in Quarto and R Markdown become articles; those in Sweave are left out.
#' Interactive tables, maps and charts work for readers: DT, reactable, leaflet, plotly
#' and other htmlwidgets of up to 6 MB each.
#'
#' @param path The folder of the package.
#' @param how `"converted"` or `"hosted"`. Without it, what the package had before, or
#'   else `"converted"`.
#' @param site For a hosted site, the folder with the finished website. Without it,
#'   pkgdown builds one.
#' @param examples Whether to run the examples. Without that, readers see only their
#'   code.
#' @param articles Whether to run the vignettes and send them.
#' @param open Whether to open the website in your browser.
#' @return The address of the website, invisibly.
#' @seealso [use_package_action()] to do this on GitHub with each push and release.
#' @export
#' @examples
#' \dontrun{
#' send_package()
#' send_package(how = "hosted")
#' }
send_package <- function(path = ".", how = NULL, site = NULL, examples = TRUE,
                         articles = TRUE, open = interactive()) {
  about <- about_package(path)
  how <- chosen_way(about$dir, how, site)
  token <- require_token()
  asked <- post("/r/package/target", list(name = about$name, how = how), token)
  if (!is.null(asked$problem)) token <- allow_publishing(asked$problem)
  url <- if (how == "hosted") {
    send_hosted(about, site, token)
  } else {
    send_converted(about, examples, articles, asked$site)
  }
  save_way(about$dir, how)
  cli::cli_inform(c("v" = "{.pkg {about$name}} {about$version} is at {.url {url}}"))
  if (open) utils::browseURL(url)
  invisible(url)
}

# Asks someone at the keyboard to allow publishing. Returns a token that may do it.
allow_publishing <- function(problem) {
  if (!isTRUE(problem$signIn)) cli::cli_abort("{problem$problem}", call = NULL)
  if (!interactive()) {
    cli::cli_abort(c("{problem$problem}", "i" = "Run {.run substancer::sign_in()} to sign in again."), call = NULL)
  }
  cli::cli_inform("Sign in again to allow publishing from R.")
  sign_in()
  current_token()
}

# --- The package ----------------------------------------------------------------

about_package <- function(path) {
  file <- file.path(path, "DESCRIPTION")
  if (!file.exists(file)) {
    cli::cli_abort("There is no R package in {.file {path}}: it has no {.file DESCRIPTION}.", call = NULL)
  }
  dir <- normalizePath(path)
  # In the encoding that the file says.
  field <- as.list(read.dcf(file)[1, ])
  encoding <- if (is.null(field$Encoding)) "UTF-8" else field$Encoding
  field <- lapply(field, function(x) gsub("\\s+", " ", trimws(iconv(x, encoding, "UTF-8", sub = "?"))))
  links <- if (is.null(field$URL)) character() else strsplit(field$URL, "[, ]+")[[1]]
  source <- grep("^https?://(github|gitlab|codeberg)\\.[a-z]+/", links, value = TRUE)
  source <- if (length(source)) sub("/+$", "", source[[1]])
  list(
    dir = dir,
    name = field$Package,
    version = field$Version,
    # As pkgdown has it: the fourth part of a version is for development.
    dev = length(unclass(package_version(field$Version))[[1]]) > 3,
    title = plain_quotes(field$Title),
    text = plain_quotes(field$Description),
    license = field$License,
    authors = package_authors(field),
    links = links,
    source = source,
    bugs = field$BugReports,
    compiled = dir.exists(file.path(dir, "src")),
    config = pkgdown_config(dir)
  )
}

# CRAN wants quotes around the names of software; a website doesn't.
plain_quotes <- function(x) {
  if (is.null(x)) "" else gsub("(?<![[:alnum:]])'([^']+)'(?![[:alnum:]])", "\\1", x, perl = TRUE)
}

package_authors <- function(field) {
  if (is.null(field[["Authors@R"]])) {
    return(as.list(trimws(sub("<.*", "", if (is.null(field$Maintainer)) character() else field$Maintainer))))
  }
  people <- tryCatch(eval(parse(text = field[["Authors@R"]])), error = function(e) NULL)
  # Not their addresses: a website is no place for those.
  as.list(unname(vapply(Filter(function(p) any(p$role %in% c("aut", "cre")), people),
                        function(p) trimws(paste(c(p$given, p$family), collapse = " ")), "")))
}

pkgdown_config <- function(dir) {
  files <- file.path(dir, c("_pkgdown.yml", "_pkgdown.yaml", "pkgdown/_pkgdown.yml", "inst/_pkgdown.yml"))
  file <- files[file.exists(files)]
  if (!length(file)) return(list())
  config <- tryCatch(yaml::read_yaml(file[[1]]), error = function(e) {
    cli::cli_abort("Can't read {.file {file[[1]]}}: it isn't valid YAML.", parent = e, call = NULL)
  })
  if (is.list(config)) config else list()
}

# --- The choice, in _substance.yml ----------------------------------------------

chosen_way <- function(dir, how, site) {
  before <- read_links(file.path(dir, "DESCRIPTION"))$package$how
  how <- if (!is.null(how)) how else if (!is.null(site)) "hosted" else if (!is.null(before)) before else "converted"
  if (!is.character(how) || length(how) != 1 || !how %in% c("converted", "hosted")) {
    cli::cli_abort("{.arg how} is {.val converted} or {.val hosted}.", call = NULL)
  }
  if (!is.null(site) && how != "hosted") {
    cli::cli_abort("{.arg site} is for {.code how = \"hosted\"}.", call = NULL)
  }
  how
}

save_way <- function(dir, how) {
  links <- read_links(file.path(dir, "DESCRIPTION"))
  if (identical(links$package$how, how)) return(invisible())
  links$package <- list(how = how)
  tryCatch({
    write_utf8(c(
      "# How this package goes to Substance (substancer::send_package()), and the documents of its files.",
      strsplit(yaml::as.yaml(links), "\n", fixed = TRUE)[[1]]
    ), file.path(dir, LINKS))
    ignore_in_build(dir, "^_substance\\.yml$")
  }, error = function(e) cli::cli_warn("Couldn't write {.file {LINKS}} in the package.", call = NULL))
  invisible()
}

ignore_in_build <- function(dir, pattern) {
  file <- file.path(dir, ".Rbuildignore")
  lines <- if (file.exists(file)) readLines(file, warn = FALSE) else character()
  if (!pattern %in% lines) write_utf8(c(lines, pattern), file)
}

# --- A finished website -----------------------------------------------------------

send_hosted <- function(about, site, token) {
  if (is.null(site)) site <- build_pkgdown(about$dir)
  if (!file.exists(file.path(site, "index.html"))) {
    cli::cli_abort("The website in {.file {site}} has no {.file index.html}.", call = NULL)
  }
  cli::cli_progress_step("Sending the website")
  file <- tempfile(fileext = ".zip")
  on.exit(unlink(file))
  zip_folder(site, file)
  if (file.size(file) > MAX_REQUEST) {
    size <- round(file.size(file) / 1e6)
    cli::cli_abort(c(
      "The website is {size} MB as a ZIP file, and Substance takes {MAX_REQUEST / 1e6} MB.",
      "i" = "A converted site has room for more: use {.code how = \"converted\"}."
    ), call = NULL)
  }
  # Building can take longer than a token lasts.
  token <- require_token()
  id <- upload(file, token)[[1]]
  made <- post("/r/package/hosted", list(name = about$name, version = about$version, title = about$title, file = id), token)
  if (length(made$skipped)) {
    cli::cli_inform(c("i" = "Left out, because a hosted website can't have {?it/them}: {.file {unlist(made$skipped)}}."))
  }
  made$url
}

build_pkgdown <- function(dir) {
  if (!requireNamespace("pkgdown", quietly = TRUE)) {
    cli::cli_abort(c(
      "A hosted site needs pkgdown to build it.",
      "i" = "Install it with {.run install.packages(\"pkgdown\")}, or name the folder of a finished site in {.arg site}."
    ), call = NULL)
  }
  cli::cli_inform("Building the website with pkgdown.")
  out <- tempfile("pkgdown-")
  pkgdown::build_site(dir, override = list(destination = out), preview = FALSE, install = TRUE)
  # In development pkgdown can put everything one folder down.
  if (!file.exists(file.path(out, "index.html")) && file.exists(file.path(out, "dev", "index.html"))) {
    return(file.path(out, "dev"))
  }
  out
}

zip_folder <- function(folder, file) {
  files <- list.files(folder, recursive = TRUE)
  if (requireNamespace("zip", quietly = TRUE)) return(zip::zip(file, files, root = folder))
  old <- setwd(folder)
  on.exit(setwd(old))
  if (utils::zip(file, files, flags = "-qX") != 0 || !file.exists(file)) {
    cli::cli_abort("Can't make a ZIP file. Install the {.pkg zip} package first.", call = NULL)
  }
}

# --- Pages of Substance --------------------------------------------------------------

send_converted <- function(about, examples, articles, readers) {
  lib <- tempfile("library-")
  dir.create(lib)
  on.exit(unlink(lib, recursive = TRUE), add = TRUE)
  cli::cli_progress_step("Installing {.pkg {about$name}} in a temporary library")
  install_package(about$dir, lib)

  cli::cli_progress_step("Reading the help pages")
  help <- read_help(about$dir, lib)
  reference <- reference_groups(help, about$config$reference)
  # A page can be in more than one group.
  topics <- unique(unlist(lapply(reference, function(group) unlist(group$pages))))
  find <- find_topic(help, about$name, if (articles) sub("\\.[^.]+$", "", article_files(about$dir)))
  notes <- character()

  pages <- lapply(help[sub("^reference/", "", topics)], function(topic) reference_page(topic, about, find))
  if (examples && length(pages)) {
    at <- ""
    here <- environment()
    cli::cli_progress_step("Running the examples{at}")
    for (i in seq_along(pages)) {
      at <- sprintf(" (%d of %d)", i, length(pages))
      cli::cli_progress_update(.envir = here)
      pages[[i]] <- run_examples(pages[[i]], lib)
      notes <- c(notes, attr(pages[[i]], "notes"))
    }
  }
  outline <- list()
  if (articles) {
    found <- read_articles(about, find, lib)
    pages <- c(pages, found$pages)
    outline <- found$groups
    notes <- c(notes, found$notes)
  }
  home <- home_page(about, find)
  news <- news_page(about, find)
  pages <- c(list(home), unname(pages), if (!is.null(news)) list(news))

  cli::cli_progress_step("Sending {length(pages)} page{?s} to Substance")
  token <- require_token()
  logo <- package_logo(about$dir)
  binary <- if (!about$compiled) installed_package(lib, about$name)
  files <- upload(c(logo, binary), token)
  begun <- post("/r/package/start", list(
    name = about$name, version = about$version, dev = about$dev, title = about$title,
    text = about$text, license = about$license, authors = about$authors,
    source = about$source, bugs = about$bugs,
    logo = if (!is.null(logo)) files[[1]],
    binary = if (!is.null(binary)) files[[length(files)]],
    needs = as.list(package_needs(lib, about$name)),
    by = sent_by(), groups = groups_of(about$config),
    reference = lapply(unname(reference), `[`, c("title", "text", "pages")),
    articles = unname(outline)
  ), token)
  for (batch in batches(pages)) {
    # Each batch, because many plots take a while.
    token <- require_token()
    post("/r/package/pages", list(site = begun$site, pages = lapply(batch, upload_page, token = token)), token)
  }
  made <- post("/r/package/finish", list(site = begun$site), token)
  cli::cli_progress_done()
  for (note in unique(notes)) cli::cli_inform(c("i" = "{note}"))
  made$url
}

install_package <- function(dir, lib) {
  # Substance's own computer has the version from CRAN already.
  if (Sys.getenv("SUBSTANCER_UPDATE_FROM") == "cran") {
    about <- read.dcf(file.path(dir, "DESCRIPTION"), c("Package", "Version"))[1, ]
    have <- system.file(package = about[["Package"]])
    if (nzchar(have) && read.dcf(file.path(have, "DESCRIPTION"), "Version")[[1]] == about[["Version"]] &&
        file.copy(have, lib, recursive = TRUE)) return(invisible())
  }
  done <- callr::rcmd("INSTALL", c("--no-multiarch", "--no-test-load", paste0("--library=", lib), dir),
                      libpath = .libPaths(), fail_on_status = FALSE)
  if (done$status != 0) {
    said <- utils::tail(strsplit(done$stderr, "\n")[[1]], 5)
    cli::cli_abort(c("The package can't be installed, so nothing was sent.", stats::setNames(gsub("([{}])", "\\1\\1", said), rep(" ", length(said)))), call = NULL)
  }
}

# Who sends it, or NULL for a person: when GitHub does, Substance needn't look at CRAN.
sent_by <- function() if (identical(Sys.getenv("GITHUB_ACTIONS"), "true")) "github"

# The groups of _pkgdown.yml, as YAML. The version on CRAN comes without that file,
# and Substance needs them when it updates the website from there.
groups_of <- function(config) {
  groups <- config[intersect(c("reference", "articles"), names(config))]
  if (length(groups)) yaml::as.yaml(groups)
}

# The installed package in one file, for R in the browser of readers.
installed_package <- function(lib, name) {
  file <- file.path(lib, paste0(name, ".tgz"))
  old <- setwd(lib)
  on.exit(setwd(old))
  utils::tar(file, name, compression = "gzip", tar = "internal")
  if (file.size(file) < 15e6) file
}

package_needs <- function(lib, name) {
  fields <- utils::packageDescription(name, lib.loc = lib)[c("Depends", "Imports", "LinkingTo")]
  names <- trimws(sub("\\(.*", "", unlist(strsplit(as.character(unlist(fields)), ","))))
  base <- rownames(utils::installed.packages(.Library, priority = "base"))
  setdiff(names[nzchar(names)], c("R", base))
}

package_logo <- function(dir) {
  files <- file.path(dir, c("logo.svg", "man/figures/logo.svg", "logo.png", "man/figures/logo.png"))
  files <- files[file.exists(files)]
  if (length(files)) files[[1]]
}

# Pages together in one request, but not too many.
batches <- function(pages) {
  size <- vapply(pages, function(page) as.numeric(utils::object.size(page)), 0)
  split(pages, pmax(cumsum(size) %/% 4e6, (seq_along(pages) - 1) %/% 8))
}

# Sends the plots and images of a page, which it then names by their ids.
upload_page <- function(page, token) {
  files <- unique(c(unlist(page$images), unlist(lapply(page$chunks, function(chunk) chunk$plots))))
  ids <- upload(files, token)
  names(ids) <- files
  page$images <- unname(Map(function(path, file) list(path, ids[[file]]), names(page$images), page$images))
  page$chunks <- lapply(page$chunks, function(chunk) {
    chunk$plots <- unname(lapply(chunk$plots, function(file) ids[[file]]))
    chunk
  })
  page
}

# A page as it goes to Substance; what is NULL stays out.
new_page <- function(path, kind, title, ...) {
  page <- list(path = path, kind = kind, title = title, ...)
  page <- Filter(Negate(is.null), page)
  for (name in c("images", "chunks", "values")) if (is.null(page[[name]])) page[[name]] <- list()
  page
}

# --- Help pages -----------------------------------------------------------------------

# Where the help on a topic is. Of other packages, at rdrr.io, which has those of CRAN.
find_topic <- function(help, package, articles = character()) {
  own <- unlist(lapply(help, function(topic) {
    stats::setNames(rep(topic$path, length(topic$aliases) + 1), c(topic$file, topic$aliases))
  }), use.names = FALSE)
  names(own) <- unlist(lapply(help, function(topic) c(topic$file, topic$aliases)))
  function(topic, from = NULL, article = FALSE) {
    if (article) return(if (topic %in% articles) paste0(SITE, "articles/", topic))
    if (is.null(from) || identical(from, package)) {
      if (topic %in% names(own)) return(paste0(SITE, own[[topic]]))
      return(NULL)
    }
    if (from %in% BASE_PACKAGES) return(sprintf("https://rdrr.io/r/%s/%s.html", from, utils::URLencode(topic, TRUE)))
    sprintf("https://rdrr.io/pkg/%s/man/%s.html", from, utils::URLencode(topic, TRUE))
  }
}

BASE_PACKAGES <- c("base", "stats", "utils", "graphics", "grDevices", "methods", "datasets", "tools", "parallel", "grid", "splines", "stats4")

reference_page <- function(topic, about, find) {
  rd <- topic$rd
  code <- example_files(rd, about$name)
  source <- if (!is.null(topic$source) && !is.null(about$source)) {
    paste0(about$source, "/blob/HEAD/", topic$source)
  }
  figures <- topic_figures(rd, about$dir)
  page <- new_page(
    topic$path, "reference", topic$title,
    # What people call: a page can be about several functions.
    names = as.list(shown_names(topic)),
    aliases = as.list(topic$aliases),
    lifecycle = topic$lifecycle,
    source = source,
    lead = rd_md(rd_parts(rd, "\\description"), find),
    usage = usage_code(rd),
    arguments = argument_texts(rd, find),
    text = body_md(rd, find),
    examples = code$shown,
    images = figures
  )
  attr(page, "run") <- code$run
  page
}

# The functions that the usage calls; for a data set or a class, its first name.
shown_names <- function(topic) {
  parsed <- tryCatch(parse(text = usage_code(topic$rd), keep.source = FALSE), error = function(e) NULL)
  called <- unlist(lapply(as.list(parsed), function(x) {
    if (is.call(x) && as.character(x[[1]])[[1]] %in% c("<-", "=")) x <- x[[2]]
    if (is.call(x) && is.name(x[[1]])) paste0(as.character(x[[1]]), "()")
  }))
  called <- unique(called[sub("\\(\\)$", "", called) %in% topic$aliases])
  if (length(called)) called else topic$file
}

topic_figures <- function(rd, dir) {
  found <- character()
  walk <- function(x) {
    if (rd_tag(x) == "\\figure") found <<- c(found, trimws(paste(unlist(x[[1]]), collapse = "")))
    if (is.list(x)) for (y in unclass(x)) walk(y)
  }
  walk(rd)
  as_images(paste0("man/figures/", unique(found)), dir)
}

# Paths as the text has them, with the file of each that is there.
as_images <- function(paths, dir) {
  files <- file.path(dir, vapply(paths, utils::URLdecode, ""))
  fine <- file.exists(files) & !vapply(paths, function(p) is.null(image_type(p)), NA)
  # Never a file outside the package.
  files <- normalizePath(files[fine])
  inside <- startsWith(files, paste0(normalizePath(dir), .Platform$file.sep))
  stats::setNames(as.list(files[inside]), paths[fine][inside])
}

run_examples <- function(page, lib) {
  code <- attr(page, "run")
  if (is.null(code)) return(page)
  dir <- tempfile("examples-")
  dir.create(dir)
  out <- tempfile("substancer-")
  got <- tryCatch(
    run_file(file.path(dir, "examples.qmd"), code, out, lib = lib),
    error = function(e) {
      list(chunks = list(), skipped = sprintf("The examples of %s didn't run: %s", page$names[[1]], first_line(conditionMessage(e))))
    }
  )
  page$chunks <- got$chunks
  attr(page, "notes") <- got$skipped
  page
}

# --- The groups of the reference --------------------------------------------------------

# list(title, text, pages) for each group: those of _pkgdown.yml, or the families.
reference_groups <- function(help, config) {
  shown <- Filter(function(topic) !"internal" %in% topic$keywords, help)
  # The page about the package itself says what the home page does.
  shown <- Filter(function(topic) !any(grepl("-package$", topic$aliases)), shown)
  if (!length(shown)) return(list())
  if (length(config)) {
    groups <- configured_groups(help, config, function(topic) topic$path)
    missed <- setdiff(names(shown), unlist(lapply(groups, function(g) sub("^reference/", "", unlist(g$pages)))))
    if (length(missed)) groups <- c(groups, list(group_of("Other", shown[missed])))
    return(groups)
  }
  families <- vapply(shown, function(topic) if (length(topic$concepts)) topic$concepts[[1]] else "", "")
  sizes <- table(families[nzchar(families)])
  big <- names(sizes)[sizes > 1]
  data <- vapply(shown, function(topic) "datasets" %in% topic$keywords, NA) & !families %in% big
  rest <- !families %in% big & !data
  c(
    lapply(big, function(family) group_of(sentence(family), shown[families == family])),
    if (any(rest)) list(group_of(if (length(big)) "Other functions" else "Functions", shown[rest])),
    if (any(data)) list(group_of("Data", shown[data]))
  )
}

group_of <- function(title, topics, text = "") {
  list(title = title, text = text, pages = as.list(unname(vapply(topics, function(t) t$path, ""))))
}

sentence <- function(x) paste0(toupper(substr(x, 1, 1)), substring(x, 2))

configured_groups <- function(items, config, path) {
  groups <- list()
  for (part in config) {
    if (!is.list(part)) next
    title <- if (!is.null(part$title)) part$title else part$subtitle
    # A title without contents only divides the page in pkgdown.
    if (is.null(part$contents) || identical(title, "internal")) next
    found <- select_topics(items, part$contents)
    text <- if (is.null(part$desc)) "" else gsub("\\s+", " ", trimws(part$desc))
    groups[[length(groups) + 1]] <- list(
      title = if (is.null(title)) "" else title, text = text,
      pages = as.list(unname(vapply(items[found], path, "")))
    )
  }
  groups
}

# The items that `contents` of a _pkgdown.yml names, in its order.
select_topics <- function(items, contents) {
  names <- lapply(items, function(item) unique(c(item$file, item$aliases)))
  which_names <- function(test) which(vapply(names, function(n) any(test(n)), NA))
  helpers <- list(
    starts_with = function(x, internal = FALSE) which_names(function(n) startsWith(n, x)),
    ends_with = function(x, internal = FALSE) which_names(function(n) endsWith(n, x)),
    contains = function(x, internal = FALSE) which_names(function(n) grepl(x, n, fixed = TRUE)),
    matches = function(x, internal = FALSE) which_names(function(n) grepl(x, n)),
    everything = function(internal = FALSE) seq_along(items),
    has_concept = function(x, internal = FALSE) which(vapply(items, function(i) any(i$concepts %in% x), NA)),
    has_keyword = function(x) which(vapply(items, function(i) any(i$keywords %in% x), NA)),
    has_lifecycle = function(x) which(vapply(items, function(i) identical(i$lifecycle, x), NA)),
    lacks_concepts = function(x, internal = FALSE) which(!vapply(items, function(i) any(i$concepts %in% x), NA)),
    lacks_concept = function(x, internal = FALSE) which(!vapply(items, function(i) any(i$concepts %in% x), NA))
  )
  found <- integer()
  for (entry in unlist(contents)) {
    exact <- which_names(function(n) n == entry)
    out <- startsWith(entry, "-")
    if (!length(exact)) {
      call <- tryCatch(parse(text = sub("^-", "", entry))[[1]], error = function(e) NULL)
      name <- if (is.call(call)) as.character(call[[1]])[[1]] else ""
      exact <- if (name %in% names(helpers)) {
        # Only these helpers, with plain values: the file isn't a script.
        args <- lapply(as.list(call)[-1], function(x) if (is.call(x)) as.character(as.list(x)[-1]) else x)
        tryCatch(do.call(helpers[[name]], args), error = function(e) integer())
      } else if (!is.null(call)) which_names(function(n) n == as.character(call)[[1]])
    }
    found <- if (out) setdiff(found, exact) else union(found, exact)
  }
  internal <- which(vapply(items, function(i) "internal" %in% i$keywords, NA))
  named <- which_names(function(n) n %in% unlist(contents))
  setdiff(found, setdiff(internal, named))
}

# --- Articles ------------------------------------------------------------------------------

read_articles <- function(about, find, lib) {
  dir <- file.path(about$dir, "vignettes")
  files <- article_files(about$dir)
  old <- grepl("nw$", files, ignore.case = TRUE)
  notes <- if (any(old)) sprintf("Left out, because it is in Sweave: vignettes/%s.", files[old])
  files <- files[!old]
  pages <- list()
  for (file in files) {
    cli::cli_progress_step("Running {.file {file.path('vignettes', file)}}")
    page <- tryCatch(
      article_page(file.path(dir, file), sub("\\.[^.]+$", "", file), about, find, lib),
      error = function(e) {
        cli::cli_abort("{.file {file.path('vignettes', file)}} didn't work, so nothing was sent.", parent = e, call = NULL)
      }
    )
    notes <- c(notes, attr(page, "notes"))
    pages[[length(pages) + 1]] <- page
  }
  names(pages) <- vapply(pages, function(page) sub("^articles/", "", page$path), "")
  list(pages = pages, groups = article_groups(pages, about), notes = notes)
}

article_files <- function(dir) {
  files <- list.files(file.path(dir, "vignettes"), "\\.([Rr]md|qmd|[Rr]nw)$", recursive = TRUE)
  files[!grepl("(^|/)_", files)]
}

article_page <- function(file, name, about, find, lib) {
  source <- link_code(read_text(file), find)
  token <- require_token()
  used <- used_files(file, source, token)
  whole <- expand_includes(source, used$texts)
  got <- if (has_r(whole)) run_file(file, whole, tempfile("substancer-"), lib = lib) else list()
  meta <- front_matter(source)
  page <- new_page(
    paste0("articles/", name), "article",
    if (is.character(meta$title)) meta$title[[1]] else name,
    lead = if (is.character(meta$description)) gsub("\\s+", " ", meta$description[[1]]),
    source = if (!is.null(about$source)) paste0(about$source, "/blob/HEAD/vignettes/", basename(file)),
    # Substance reads the settings at the top too.
    text = whole, isFile = TRUE,
    images = as.list(used$images), chunks = got$chunks, values = got$values
  )
  attr(page, "notes") <- c(
    got$skipped,
    if (length(used$missing)) sprintf("Not sent, because it isn't there: %s (in %s).", used$missing, basename(file))
  )
  page
}

article_groups <- function(pages, about) {
  if (!length(pages)) return(list())
  # The article with the name of the package is where to start.
  start <- names(pages) %in% c(about$name, gsub(".", "-", about$name, fixed = TRUE))
  path <- function(page) page$path
  items <- lapply(pages, function(page) list(file = sub("^articles/", "", page$path), aliases = character(), keywords = character(), concepts = character(), path = page$path))
  if (length(about$config$articles)) {
    groups <- configured_groups(items, about$config$articles, path)
    groups <- lapply(groups, function(g) {
      g$pages <- Filter(function(p) !p %in% vapply(pages[start], path, ""), g$pages)
      g
    })
    missed <- setdiff(vapply(items[!start], path, ""), unlist(lapply(groups, function(g) g$pages)))
    if (length(missed)) groups <- c(groups, list(list(title = "More articles", text = "", pages = as.list(unname(missed)))))
  } else {
    groups <- list(list(title = "Articles", text = "", pages = as.list(unname(vapply(pages[!start], path, "")))))
  }
  groups <- Filter(function(g) length(g$pages) > 0, groups)
  c(if (any(start)) list(list(title = "Get started", text = "", pages = as.list(unname(vapply(pages[start], path, ""))))), groups)
}

# --- README and NEWS ----------------------------------------------------------------------

home_page <- function(about, find) {
  file <- file.path(about$dir, c("pkgdown/index.md", "index.md", "README.md"))
  file <- file[file.exists(file)]
  text <- if (length(file)) readme_md(read_text(file[[1]]), about) else about$text
  text <- link_code(text, find)
  new_page("", "home", about$name, lead = about$title, text = text,
           images = as_images(image_paths(text), about$dir))
}

# The README without what the page has already: the title, the logo and the badges.
readme_md <- function(text, about) {
  text <- normal_lines(text)
  text <- gsub("(?s)<!--\\s*badges: start\\s*-->.*?<!--\\s*badges: end\\s*-->", "", text, perl = TRUE)
  text <- gsub("(?s)<!--.*?-->", "", text, perl = TRUE)
  text <- sub("(?s)^\\s*(---\n.*?\n---\n)?\\s*#\\s[^\n]*\n", "", text, perl = TRUE)
  text <- sub(sprintf("(?is)^\\s*(<h1[^>]*>.*?</h1>|(%s)[^\n]*\n=+\n)", about$name), "", text, perl = TRUE)
  # A picture written in HTML, as Markdown.
  text <- gsub("<img[^>]*src=[\"'][^\"']*logo\\.(png|svg)[\"'][^>]*>", "", text, ignore.case = TRUE)
  text <- gsub("<img[^>]*src=[\"']([^\"']+)[\"'][^>]*>", "![](\\1)", text, ignore.case = TRUE)
  # What is left of badges: pictures that are links, on lines of their own.
  text <- gsub("(?m)^\\s*(\\[!\\[[^]]*\\]\\([^)]*\\)\\]\\([^)]*\\)\\s*)+$", "", text, perl = TRUE)
  text <- gsub("</?(p|div|a|center|br|span)\\b[^>]*>", "", text, ignore.case = TRUE)
  # Files of the repository are there, not here.
  if (!is.null(about$source)) {
    text <- gsub("(?<!!)\\]\\((?!https?:|mailto:|#)\\.?/?([^)\\s]+)\\)", paste0("](", about$source, "/blob/HEAD/\\1)"), text, perl = TRUE)
  }
  trimws(text)
}

image_paths <- function(text) {
  found <- regmatches(text, gregexpr("!\\[[^]]*\\]\\(\\s*([^)\\s]+)", text, perl = TRUE))[[1]]
  paths <- unique(sub("^!\\[[^]]*\\]\\(\\s*", "", found))
  paths[!grepl("^[a-z]+:", paths, ignore.case = TRUE)]
}

news_page <- function(about, find) {
  file <- file.path(about$dir, "NEWS.md")
  if (!file.exists(file)) return(NULL)
  text <- gsub("(?s)<!--.*?-->", "", normal_lines(read_text(file)), perl = TRUE)
  whole <- text
  text <- newest_news(whole, 150000)
  rest <- if (!identical(text, whole)) {
    sprintf("[Older versions](https://cran.r-project.org/package=%s/news) are on CRAN.", about$name)
  }
  # "# forcats 1.0.0" is under "Changelog", and the package is known.
  text <- gsub(sprintf("(?m)^#+\\s+%s\\s+(?=v?[0-9(])", about$name), "# ", text, perl = TRUE)
  if (!is.null(about$source) && grepl("github.com", about$source, fixed = TRUE)) {
    text <- outside_code(text, function(line) {
      line <- gsub("(?<![\\w/\\[&#])#([0-9]+)\\b", paste0("[#\\1](", about$source, "/issues/\\1)"), line, perl = TRUE)
      gsub("(?<![\\w/\\[.])@([A-Za-z0-9][A-Za-z0-9-]*)", "[@\\1](https://github.com/\\1)", line, perl = TRUE)
    })
  }
  text <- link_code(text, find)
  if (!is.null(rest)) text <- paste0(text, "\n\n", rest)
  new_page("news", "news", "Changelog", text = text)
}

# The newest versions that fit on a page: Substance refuses a longer one.
newest_news <- function(text, most) {
  if (nchar(text) <= most) return(text)
  heads <- gregexpr("(?m)^#{1,2}\\s", text, perl = TRUE)[[1]]
  heads <- heads[heads > 1 & heads <= most]
  trimws(substr(text, 1, if (length(heads)) max(heads) - 1 else most), "right")
}

# --- Code in text ----------------------------------------------------------------------------

# Changes text, line by line, but not in blocks of code or the settings at the top.
outside_code <- function(text, change) {
  lines <- strsplit(normal_lines(text), "\n", fixed = TRUE)[[1]]
  if (!length(lines)) return("")
  fence <- NULL
  matter <- identical(trimws(lines[[1]]), "---")
  for (i in seq_along(lines)) {
    if (matter) {
      if (i > 1 && trimws(lines[[i]]) %in% c("---", "...")) matter <- FALSE
      next
    }
    mark <- regmatches(lines[[i]], regexpr("^\\s*(```+|~~~+)", lines[[i]]))
    if (length(mark)) {
      mark <- trimws(mark)
      if (is.null(fence)) fence <- mark
      else if (startsWith(mark, fence)) fence <- NULL
      next
    }
    if (is.null(fence) && !grepl("^\\s*#+\\s", lines[[i]])) lines[[i]] <- change(lines[[i]])
  }
  paste(lines, collapse = "\n")
}

# `fct_reorder()` in text leads to its help page, and `dplyr::filter()` to that of dplyr.
link_code <- function(text, find) {
  vignettes <- "(?<![`\\[\\\\])`vignette\\([\"']([A-Za-z0-9._-]+)[\"']\\)`(?![`\\]])"
  pattern <- "(?<![`\\[\\\\])`((?:[A-Za-z][A-Za-z0-9.]*::)?[A-Za-z.][A-Za-z0-9._]*)\\(\\)`(?![`\\]])"
  outside_code(text, function(line) {
    at <- gregexpr(vignettes, line, perl = TRUE)
    regmatches(line, at) <- list(vapply(regmatches(line, at)[[1]], function(code) {
      url <- find(sub("^`vignette\\([\"'](.*)[\"']\\)`$", "\\1", code), article = TRUE)
      if (is.null(url)) code else sprintf("[%s](%s)", code, url)
    }, ""))
    at <- gregexpr(pattern, line, perl = TRUE)
    found <- regmatches(line, at)[[1]]
    if (!length(found)) return(line)
    regmatches(line, at) <- list(vapply(found, function(code) {
      parts <- strsplit(gsub("`|\\(\\)", "", code), "::", fixed = TRUE)[[1]]
      url <- find(parts[[length(parts)]], if (length(parts) > 1) parts[[1]])
      if (is.null(url)) code else sprintf("[%s](%s)", code, url)
    }, ""))
    line
  })
}
