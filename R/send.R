#' Send a file to Substance
#'
#' Runs the R code of a Quarto or R Markdown file on your computer and makes a
#' document of it on Substance, with its tables, plots and values in place. It is a
#' private draft, until you publish it with `publish = TRUE` or in Substance.
#'
#' The file runs from top to bottom in a new R session, in the file's folder,
#' as it does when you render it. Your own session and the file don't change.
#'
#' # What is sent
#'
#' The file itself with the files it includes, its bibliography and the images
#' it shows, and what its R code prints and plots. Data files that the code reads
#' are not sent, unless you say so with `data`. A table that the code prints is a result, so that is. For a file
#' in a repository on GitHub, also the names of the repository and the file.
#'
#' # Sending a file again
#'
#' updates the same document. `send()` remembers it in `_substance.yml`, next to
#' the file. Keep that file with yours, for example in git. To send a file as a new
#' document, remove it from `_substance.yml`.
#'
#' Your file stays the original. If someone changed the text in Substance since
#' you last sent it, `send()` stops and says so. With `overwrite = TRUE` the file
#' replaces those changes; the history of the document keeps them.
#'
#' A document that was imported from GitHub, or committed to it, gets its text
#' from there. `send()` then adds only the results, for the code that is the same.
#'
#' # Publishing
#'
#' `publish = TRUE` puts the document on your publication as an article, or updates
#' the article it has. An article keeps its address. The top of the file can say:
#'
#' - `title` and `subtitle` (or else `description`).
#' - `slug`: the end of the address. Without it, that is the name of the file.
#' - `image`: the cover, an image file.
#'
#' Readers see the code as they would in the rendered file: not where `echo` is
#' `false`.
#'
#' # Sliders and other controls
#'
#' A setting in the file's `params` that has an `input` becomes a control that
#' readers can move, as in R Markdown: `slider`, `select`, `radio` or `checkbox`.
#' Code reads it as `params$rate`.
#'
#' ```yaml
#' params:
#'   rate: {value: 5, input: slider, min: 1, max: 10, step: 1, label: Rate}
#'   region: {value: North, input: select, choices: [North, South]}
#' ```
#'
#' Readers need no R: with `publish = TRUE`, your computer works out what every
#' position gives, running only the code that depends on it. An article can have
#' 200 positions: 100 for controls that change the same results, where every
#' combination counts. A control can't decide which chunks run (`eval`).
#'
#' # Letting readers run the code
#'
#' With `data = TRUE`, readers can change the code of the article and run it in
#' their own browser. The files that the code reads go along, and everyone who can
#' read the article can download them. `send()` lists them with their sizes and
#' asks first; in a script, name them instead. Readers also see all the code, with
#' the chunks that have `echo: false`.
#'
#' The files can be 25 MB together. They have to be in reach of the document's
#' folder, with a path such as `data/sales.csv`. Without `data` the next time, the
#' files go away and readers can't run the code any more. You can also remove a file
#' in the document's Data tab.
#'
#' @param file A `.qmd`, `.Rmd` or `.md` file.
#' @param publish Whether to publish it, so that everyone can read it.
#' @param data Whether readers may change and run the code, in their own browser, with
#'   the data files it reads. `TRUE` finds the files, and shows them before anything
#'   goes. Or the names of the files, as the code writes them.
#' @param overwrite Whether to replace changes that were made in Substance.
#' @param open Whether to open the result in your browser.
#' @return The address of the document, or of the article when it was published,
#'   invisibly.
#' @export
#' @examples
#' \dontrun{
#' send("report.qmd")
#' send("report.qmd", publish = TRUE)
#' send("report.qmd", publish = TRUE, data = "data/sales.csv")
#' }
send <- function(file, publish = FALSE, data = FALSE, overwrite = FALSE, open = interactive()) {
  if (!is.character(file) || length(file) != 1 || !file.exists(file) || dir.exists(file)) {
    cli::cli_abort("Can't find {.file {file}}.", call = NULL)
  }
  if (!grepl("\\.(qmd|rmd|md)$", file, ignore.case = TRUE)) {
    cli::cli_abort("{.fn send} takes a {.file .qmd}, {.file .Rmd} or {.file .md} file.", call = NULL)
  }
  if (!is.character(data) && !isTRUE(data) && !isFALSE(data)) {
    cli::cli_abort("{.arg data} is {.code TRUE}, {.code FALSE} or the names of files.", call = NULL)
  }
  readers_run <- !isFALSE(data)
  if (readers_run && !publish) {
    cli::cli_abort("{.arg data} is for readers, so it needs {.code publish = TRUE}.", call = NULL)
  }
  file <- normalizePath(file)
  source <- read_text(file)
  # All of this before the code runs, which can take a while.
  token <- require_token()
  place <- list(documentId = linked_document(file), repository = repository_of(file))
  token <- check_target(file, place, publish, overwrite, token)
  used <- used_files(file, source, token)
  whole <- expand_includes(source, used$texts)
  notes <- character()
  data_files <- character()
  if (readers_run) {
    notes <- check_readers(whole, used, token)
    data_files <- reader_files(data, file, whole)
  }

  results <- list(chunks = list(), values = list(), skipped = character(), variants = list())
  if (has_r(whole)) {
    at <- ""
    here <- environment()
    cli::cli_progress_step("Running the R code in {.file {basename(file)}}{at}")
    out <- tempfile("substancer-")
    on.exit(unlink(out, recursive = TRUE), add = TRUE)
    results <- run_file(
      file, whole, out,
      controls = used$controls, all = publish,
      progress = function(done, total) {
        at <<- sprintf(" for each position of its controls (%d of %d)", done, total)
        cli::cli_progress_update(.envir = here)
      }
    )
    cli::cli_progress_done()
  }

  sent <- document_body(file, source, used, results)
  cli::cli_progress_step("Sending it to Substance")
  # The code can take longer than a token lasts.
  token <- require_token()
  ids <- upload(c(sent$files, data_files), token)
  sent$body$files <- utils::head(ids, length(sent$files))
  sent$body$data <- unname(Map(list, names(data_files), utils::tail(ids, length(data_files))))
  sent$body$readersRun <- readers_run
  made <- post("/r/documents", c(sent$body, place, list(publish = publish, overwrite = overwrite)), token)
  cli::cli_progress_done()
  save_link(file, made)
  report(made, used$missing, c(results$skipped, notes), publish, data_files)
  url <- if (isTRUE(made$article$updated)) made$article$url else made$url
  if (open) utils::browseURL(url)
  invisible(url)
}

# Stops when sending the file can't end well. Returns a token that may do it.
check_target <- function(file, place, publish, overwrite, token) {
  target <- post("/r/target", c(place, list(publish = publish)), token)
  if (target$state == "missing") {
    cli::cli_abort(c(
      "The document that {.file {basename(file)}} went to is gone, or you can't open it.",
      "i" = "To send the file as a new document, remove it from {.file {links_file(file)}}."
    ), call = NULL)
  }
  if (target$state == "edited" && !overwrite) {
    cli::cli_abort(c(
      "{.strong {target$title}} was changed in Substance since you last sent this file.",
      "i" = "See it at {.url {target$url}}, and copy what you want to keep into your file.",
      "i" = "Then use {.code overwrite = TRUE} to replace it. The document's history keeps the changes."
    ), call = NULL)
  }
  if (is.null(target$problem)) return(token)
  if (!isTRUE(target$problem$signIn)) cli::cli_abort("{target$problem$problem}", call = NULL)
  if (!interactive()) {
    cli::cli_abort(c(
      "{target$problem$problem}",
      "i" = "Run {.run substancer::sign_in()} to sign in again."
    ), call = NULL)
  }
  cli::cli_inform("Sign in again to allow publishing from R.")
  sign_in()
  token <- current_token()
  again <- post("/r/target", c(place, list(publish = publish)), token)
  if (!is.null(again$problem)) cli::cli_abort("{again$problem$problem}", call = NULL)
  token
}

# What Substance gets of a file, and the plots and images that go before it.
document_body <- function(file, source, used, results) {
  files <- character()
  # A place for each file with other contents. An article keeps plots of its own:
  # they go when it changes, and those of the document stay.
  places <- function() {
    known <- integer()
    function(path) {
      what <- tools::md5sum(path)[[1]]
      if (!what %in% names(known)) {
        files[[length(files) + 1]] <<- path
        known[[what]] <<- length(files) - 1L
      }
      known[[what]]
    }
  }
  own <- places()
  images <- lapply(names(used$images), function(name) list(name, own(used$images[[name]])))
  with_places <- function(chunks, add) {
    lapply(chunks, function(chunk) {
      chunk$plots <- lapply(chunk$plots, add)
      chunk
    })
  }
  in_article <- places()
  body <- list(
    fileName = basename(file),
    source = source,
    texts = as_pairs(used$texts),
    images = images,
    chunks = with_places(results$chunks, own),
    values = results$values,
    variants = lapply(results$variants, function(variant) {
      variant$chunks <- with_places(variant$chunks, in_article)
      variant
    })
  )
  list(body = body, files = files)
}

report <- function(made, missing, skipped, publish = FALSE, data_files = character()) {
  cli::cli_inform(c("v" = switch(made$state,
    new = "{.strong {made$title}} is a private draft: {.url {made$url}}",
    update = "Updated {.strong {made$title}}: {.url {made$url}}",
    github = "Added the results to {.strong {made$title}}, which gets its text from GitHub: {.url {made$url}}"
  )))
  if (isTRUE(made$article$updated)) {
    cli::cli_inform(c("v" = "Everyone can read it at {.url {made$article$url}}"))
    if (length(data_files)) {
      cli::cli_inform(c("v" = "Readers' R has {.file {names(data_files)}}. You can take a file away in the document's Data tab."))
    }
  } else if (publish) {
    cli::cli_warn(c("It wasn't published.", "x" = "{made$notPublished}"), call = NULL)
  } else if (!is.null(made$article)) {
    cli::cli_inform(c("i" = "Readers still see the article as it was. Use {.code publish = TRUE} to update it."))
  }
  without <- vapply(made$without, first_line, "")
  if (length(without)) {
    why <- if (made$state == "github") {
      "{length(without)} piece{?s} of R in the document {?isn't/aren't} the same in your file, and got no result:"
    } else {
      "{length(without)} piece{?s} of R {?has/have} no result in the document:"
    }
    cli::cli_warn(c(
      why,
      stats::setNames(sprintf("{.code {without[%d]}}", seq_along(without)), rep("*", length(without)))
    ), call = NULL)
  }
  if (length(missing)) {
    cli::cli_warn("Not sent, because {?it isn't/they aren't} there: {.file {missing}}.", call = NULL)
  }
  for (note in c(skipped, unlist(made$notes))) cli::cli_inform(c("i" = "{note}"))
}

first_line <- function(code) {
  lines <- strsplit(code, "\n", fixed = TRUE)[[1]]
  lines <- lines[nzchar(trimws(lines)) & !startsWith(lines, "#|")]
  if (length(lines)) lines[[1]] else code
}
