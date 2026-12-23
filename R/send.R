#' Send a file to Substance
#'
#' Runs the R code of a Quarto or R Markdown file on your computer and makes a
#' private document of it on Substance, with its tables, plots and values in
#' place. Nobody else sees the document until you share or publish it there.
#'
#' The file runs from top to bottom in a new R session, in the file's folder,
#' as it does when you render it. Your own session and the file don't change.
#'
#' # What is sent
#'
#' The file itself with the files it includes, its bibliography and the images
#' it shows, and what its R code prints and plots. Data files that the code reads
#' are not sent. A table that the code prints is a result, so that is.
#'
#' Sending a file again makes another document.
#'
#' @param file A `.qmd`, `.Rmd` or `.md` file.
#' @param open Whether to open the document in your browser.
#' @return The address of the document, invisibly.
#' @export
#' @examples
#' \dontrun{
#' send("report.qmd")
#' }
send <- function(file, open = interactive()) {
  if (!is.character(file) || length(file) != 1 || !file.exists(file) || dir.exists(file)) {
    cli::cli_abort("Can't find {.file {file}}.", call = NULL)
  }
  if (!grepl("\\.(qmd|rmd|md)$", file, ignore.case = TRUE)) {
    cli::cli_abort("{.fn send} takes a {.file .qmd}, {.file .Rmd} or {.file .md} file.", call = NULL)
  }
  file <- normalizePath(file)
  source <- read_text(file)
  # Before the code runs, which can take a while.
  token <- require_token()
  used <- used_files(file, source, token)

  results <- list(chunks = list(), values = list(), skipped = character())
  if (has_r(expand_includes(source, used$texts))) {
    cli::cli_progress_step("Running the R code in {.file {basename(file)}}")
    out <- tempfile("substancer-")
    on.exit(unlink(out, recursive = TRUE), add = TRUE)
    results <- run_file(file, expand_includes(source, used$texts), out)
    cli::cli_progress_done()
  }

  body <- document_body(file, source, used, results)
  cli::cli_progress_step("Sending it to Substance")
  # The code can take longer than a token lasts.
  made <- post("/r/documents", body, require_token())
  cli::cli_progress_done()
  report(made, used$missing, results$skipped)
  if (open) utils::browseURL(made$url)
  invisible(made$url)
}

document_body <- function(file, source, used, results) {
  files <- list()
  place <- integer()
  # The place of an image among the files, which hold each of them once.
  add <- function(path) {
    if (path %in% names(place)) return(place[[path]])
    files[[length(files) + 1]] <<- list(type = image_type(path), data = encode(path))
    place[[path]] <<- length(files) - 1L
    place[[path]]
  }
  images <- lapply(names(used$images), function(name) list(name, add(used$images[[name]])))
  chunks <- lapply(results$chunks, function(chunk) {
    chunk$plots <- lapply(chunk$plots, add)
    chunk
  })
  list(
    fileName = basename(file),
    source = source,
    texts = as_pairs(used$texts),
    images = images,
    files = files,
    chunks = chunks,
    values = results$values
  )
}

report <- function(made, missing, skipped) {
  cli::cli_inform(c("v" = "{.strong {made$title}} is a private draft: {.url {made$url}}"))
  without <- vapply(made$without, first_line, "")
  if (length(without)) {
    cli::cli_warn(c(
      "{length(without)} piece{?s} of R {?has/have} no result in the document:",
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
