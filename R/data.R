# The files that readers' R needs to run an article's code (`data`).

# Which files go, as the code writes them. `TRUE` finds those that the code names
# and asks; names given as `data` go without a question.
reader_files <- function(data, file, source) {
  if (is.character(data)) {
    found <- unique(data)
    there <- file.exists(file.path(dirname(file), found)) & !dir.exists(file.path(dirname(file), found))
    if (!all(there)) {
      cli::cli_abort(c(
        "Can't find {.file {found[!there]}}.",
        "i" = "Write a path as your code does, from the folder of {.file {basename(file)}}."
      ), call = NULL)
    }
    wrong <- found[is_far(found)]
    if (length(wrong)) far_away(wrong)
  } else {
    found <- named_files(file, source)
    far <- found[is_far(found)]
    if (length(far)) far_away(far)
  }
  places <- normalizePath(file.path(dirname(file), found))
  sizes <- file.size(places)
  if (any(sizes > MAX_DATA_FILE) || sum(sizes) > MAX_DATA) {
    cli::cli_abort(c(
      "This is too much data for an article: readers can get 25 MB, and 20 MB in one file.",
      stats::setNames(sprintf("{.file {found[%d]}}, {size_of(sizes[%d])}", seq_along(found), seq_along(found)),
        rep("*", length(found)))
    ), call = NULL)
  }
  if (isTRUE(data) && length(found)) ask_for(found, sizes)
  stats::setNames(places, found)
}

MAX_DATA_FILE <- 20e6
MAX_DATA <- 25e6

size_of <- function(bytes) format(structure(bytes, class = "object_size"), units = "auto", standard = "SI")

# Paths that can only work on the author's computer, or that go up too far.
is_far <- function(paths) {
  up <- vapply(strsplit(paths, "/", fixed = TRUE), function(parts) sum(parts == ".."), 1L)
  grepl("^([/~\\\\]|[A-Za-z]:)|\\\\", paths) | up > 4
}

far_away <- function(paths) {
  cli::cli_abort(c(
    "Readers' R can't have a file at {.file {paths}}.",
    "i" = "Use a path from the folder of your document, such as {.file data/sales.csv}."
  ), call = NULL)
}

ask_for <- function(found, sizes) {
  files <- stats::setNames(sprintf("{.file {found[%d]}}, {size_of(sizes[%d])}", seq_along(found), seq_along(found)),
    rep("*", length(found)))
  if (!interactive()) {
    cli::cli_abort(c(
      "These files would go public, so {.fn send} needs their names here:", files,
      "i" = "Use {.code data = c({paste0('\"', found, '\"', collapse = ', ')})}."
    ), call = NULL)
  }
  cli::cli_inform(c("!" = "Everyone who can read the article can download {cli::qty(found)}{?this file/these files}:", files))
  if (utils::menu(c("Send them", "Stop")) != 1) {
    cli::cli_abort(c(
      "Nothing was sent.",
      "i" = "To choose the files yourself, name them: {.code data = \"{found[[1]]}\"}."
    ), call = NULL)
  }
}

# Files whose path is in the R code, also in scripts that it runs.
named_files <- function(file, source) {
  found <- character()
  look <- function(code) {
    exprs <- parse_all(code)
    for (text in unique(strings_in(exprs))) {
      place <- file.path(dirname(file), text)
      # An absolute path is here to say that it can't go.
      if (is_far(text) && !startsWith(text, "..")) place <- text
      if (!nzchar(text) || nchar(text) > 300 || grepl("\n", text) || text %in% found) next
      if (!isTRUE(file.exists(place)) || dir.exists(place)) next
      if (normalizePath(place) == file) next
      found <<- c(found, text)
      if (grepl("\\.[rR]$", text)) look(paste(readLines(place, warn = FALSE), collapse = "\n"))
    }
  }
  for (code in r_code(source)) look(code)
  found
}

# Every text in the code. `file.path("data", "x.csv")` counts as one.
strings_in <- function(exprs) {
  out <- character()
  look <- function(e) {
    if (is.character(e)) out <<- c(out, e)
    if (is.call(e)) {
      name <- if (is.name(e[[1]])) as.character(e[[1]]) else ""
      if (name == "file.path" && all(vapply(as.list(e)[-1], is.character, NA)) && is.null(names(e))) {
        out <<- c(out, do.call(file.path, as.list(e)[-1]))
        return()
      }
    }
    if (is.call(e) || is.pairlist(e)) {
      for (i in seq_along(e)) {
        part <- e[[i]]
        if (!missing(part) && !is.null(part)) look(part)
      }
    }
  }
  lapply(exprs, look)
  out
}

# The code of the R chunks and of the values in the text.
r_code <- function(source) {
  lines <- strsplit(normal_lines(source), "\n", fixed = TRUE)[[1]]
  out <- character()
  fence <- NULL
  for (line in lines) {
    if (is.null(fence)) {
      open <- regmatches(line, regexec("^[ \t>]*(```+|~~~+)[ \t]*\\{[rR][^a-zA-Z]", line))[[1]]
      if (length(open)) {
        fence <- open[[2]]
        code <- character()
      } else {
        values <- regmatches(line, gregexpr("`(r|\\{r\\})[ #][^`]+`", line))[[1]]
        out <- c(out, gsub("^`(r|\\{r\\})[ #]|`$", "", values))
      }
    } else if (startsWith(trimws(gsub("^[ \t>]+", "", line)), fence)) {
      out <- c(out, paste(code, collapse = "\n"))
      fence <- NULL
    } else code <- c(code, line)
  }
  out
}

# Packages that the code attaches or uses with `::`.
packages_in <- function(codes) {
  out <- character()
  look <- function(e) {
    if (is.call(e) && length(e) > 1 && is.name(e[[1]])) {
      name <- as.character(e[[1]])
      if (name %in% c("library", "require", "requireNamespace", "::", ":::") &&
          (is.name(e[[2]]) || is.character(e[[2]])) && is.null(e$character.only)) {
        out <<- c(out, as.character(e[[2]]))
      }
    }
    if (is.call(e) || is.pairlist(e)) {
      for (i in seq_along(e)) {
        part <- e[[i]]
        if (!missing(part) && !is.null(part)) look(part)
      }
    }
  }
  for (code in codes) lapply(parse_all(code), look)
  unique(out)
}

# Stops when readers couldn't run the code at all, and says which packages they
# can't get.
check_readers <- function(source, used, token) {
  if (isFALSE(used$shows_code)) {
    cli::cli_abort(c(
      "Readers can only run code that they see.",
      "i" = "Take {.code echo: false} out of the top of your file. You can still use it on single chunks."
    ), call = NULL)
  }
  names <- packages_in(r_code(source))
  if (!length(names)) return(character())
  missing <- unlist(post("/r/packages", list(names = as.list(names)), token)$missing)
  if (!length(missing)) return(character())
  sprintf("Readers can't run code that uses %s, because R in a browser doesn't have it.",
    paste(missing, collapse = " or "))
}
