#' Menu items for RStudio and Positron
#'
#' They send the file that is open in the editor, and save it first. In RStudio
#' they are in the Addins menu, and Tools > Modify Keyboard Shortcuts gives them
#' keys. In Positron, run "R: Run RStudio Addin" from the Command Palette.
#'
#' `publish_addin()` asks before it publishes. To let readers run the code, use
#' [send()] with `data`: publishing from here takes the data files away.
#'
#' @return What [send()] returns. `NULL` when you don't go on.
#' @keywords internal
#' @name addins
NULL

#' @rdname addins
#' @export
send_draft_addin <- function() send(open_file())

#' @rdname addins
#' @export
publish_addin <- function() {
  file <- open_file()
  sure <- rstudioapi::showQuestion(
    "Publish to Substance",
    paste0("Everyone will be able to read ", basename(file), ", with its results."),
    ok = "Publish", cancel = "Cancel"
  )
  if (!isTRUE(sure)) return(invisible())
  send(file, publish = TRUE)
}

# The file in the editor, as it is there now.
open_file <- function() {
  if (!rstudioapi::isAvailable()) {
    cli::cli_abort("This works in RStudio and Positron. Elsewhere, use {.fn send}.", call = NULL)
  }
  open <- rstudioapi::getSourceEditorContext()
  if (is.null(open) || !nzchar(open$path) || !file.exists(path.expand(open$path))) {
    cli::cli_abort("Open a Quarto or R Markdown file, and save it once.", call = NULL)
  }
  # Positron saves only the file in front, and takes no id.
  if (rstudioapi::hasFun("documentSave")) rstudioapi::documentSave()
  path.expand(open$path)
}

#' Send a file with the Knit button
#'
#' Put this at the top of an R Markdown file, and the Knit button in RStudio sends
#' it to Substance as a private draft:
#'
#' ```yaml
#' knit: substancer::knit_and_send
#' ```
#'
#' The button runs R apart from your own session, so sign in once with
#' [sign_in()] before you use it. Quarto files don't have this setting: use the
#' menu items (see [addins]) or [send()].
#'
#' @param input The file, which RStudio fills in.
#' @param ... What else RStudio passes. Not used.
#' @return The address of the document, invisibly.
#' @export
knit_and_send <- function(input, ...) send(input, open = TRUE)
