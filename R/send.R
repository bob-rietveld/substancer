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
#' are not sent. A table that the code prints is a result, so that is. For a file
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
#' @param file A `.qmd`, `.Rmd` or `.md` file.
#' @param publish Whether to publish it, so that everyone can read it.
#' @param overwrite Whether to replace changes that were made in Substance.
#' @param open Whether to open the result in your browser.
#' @return The address of the document, or of the article when it was published,
#'   invisibly.
#' @export
#' @examples
#' \dontrun{
#' send("report.qmd")
#' send("report.qmd", publish = TRUE)
#' }
send <- function(file, publish = FALSE, overwrite = FALSE, open = interactive()) {
  if (!is.character(file) || length(file) != 1 || !file.exists(file) || dir.exists(file)) {
    cli::cli_abort("Can't find {.file {file}}.", call = NULL)
  }
  if (!grepl("\\.(qmd|rmd|md)$", file, ignore.case = TRUE)) {
    cli::cli_abort("{.fn send} takes a {.file .qmd}, {.file .Rmd} or {.file .md} file.", call = NULL)
  }
  file <- normalizePath(file)
  source <- read_text(file)
  # All of this before the code runs, which can take a while.
  token <- require_token()
  place <- list(documentId = linked_document(file), repository = repository_of(file))
  token <- check_target(file, place, publish, overwrite, token)
  used <- used_files(file, source, token)

  results <- list(chunks = list(), values = list(), skipped = character(), variants = list())
  if (has_r(expand_includes(source, used$texts))) {
    at <- ""
    here <- environment()
    cli::cli_progress_step("Running the R code in {.file {basename(file)}}{at}")
    out <- tempfile("substancer-")
    on.exit(unlink(out, recursive = TRUE), add = TRUE)
    results <- run_file(
      file, expand_includes(source, used$texts), out,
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
  sent$body$files <- upload(sent$files, token)
  made <- post("/r/documents", c(sent$body, place, list(publish = publish, overwrite = overwrite)), token)
  cli::cli_progress_done()
  save_link(file, made)
  report(made, used$missing, results$skipped, publish)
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

report <- function(made, missing, skipped, publish = FALSE) {
  cli::cli_inform(c("v" = switch(made$state,
    new = "{.strong {made$title}} is a private draft: {.url {made$url}}",
    update = "Updated {.strong {made$title}}: {.url {made$url}}",
    github = "Added the results to {.strong {made$title}}, which gets its text from GitHub: {.url {made$url}}"
  )))
  if (isTRUE(made$article$updated)) {
    cli::cli_inform(c("v" = "Everyone can read it at {.url {made$article$url}}"))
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
