# Help pages (.Rd) as Substance shows them: the text as Markdown, the examples as
# pieces of code. Links to other pages of the package get an address that Substance
# replaces with where the site is.

SITE <- "https://package.invalid/"

# The help pages of a source package, by file name without .Rd.
read_help <- function(dir, lib = NULL) {
  if (!dir.exists(file.path(dir, "man"))) return(list())
  old <- .libPaths()
  on.exit(.libPaths(old))
  .libPaths(c(lib, old))
  pages <- suppressWarnings(tools::Rd_db(dir = dir, stages = c("build", "install")))
  names(pages) <- sub("\\.[Rr]d$", "", basename(names(pages)))
  raw <- list.files(file.path(dir, "man"), "\\.[Rr]d$", recursive = TRUE, full.names = TRUE)
  names(raw) <- sub("\\.[Rr]d$", "", basename(raw))
  out <- Map(function(rd, name) help_page(rd, name, readLines(raw[[name]], warn = FALSE, encoding = "UTF-8")),
             pages, names(pages))
  out[order(tolower(names(out)))]
}

rd_tag <- function(x) {
  tag <- attr(x, "Rd_tag")
  if (is.null(tag)) "" else tag
}

rd_parts <- function(rd, tag) Filter(function(x) rd_tag(x) == tag, unclass(rd))

rd_plain <- function(x) trimws(gsub("\\s+", " ", paste(unlist(x), collapse = "")))

help_page <- function(rd, name, raw) {
  words <- function(tag) vapply(rd_parts(rd, tag), rd_plain, "")
  # Only a badge that the description starts with is about all of it: the others
  # are about an argument or one of its functions.
  from <- grep("^\\\\description\\{", raw)
  start <- if (length(from)) sub("^\\\\description\\{", "", raw[from[[1]]:length(raw)])
  start <- Filter(nzchar, trimws(start))
  start <- if (length(start) && startsWith(start[[1]], "\\")) start[[1]] else ""
  stage <- regmatches(start, regexpr("lifecycle-[a-z-]+\\.svg", start))
  edited <- grep("^% Please edit documentation in ", raw, value = TRUE)
  list(
    path = paste0("reference/", name),
    file = name,
    title = md_plain(rd_parts(rd, "\\title")),
    aliases = unique(words("\\alias")),
    concepts = words("\\concept"),
    keywords = words("\\keyword"),
    source = if (length(edited)) strsplit(sub("^% Please edit documentation in ", "", edited[[1]]), ", ?")[[1]][[1]],
    lifecycle = if (length(stage)) sub("^lifecycle-(.*)\\.svg$", "\\1", stage[[1]]),
    rd = rd
  )
}

# --- Text ---------------------------------------------------------------------

# `find(topic, package)` gives the address of a help page, or NULL.
rd_md <- function(x, find) {
  text <- blocks_md(x, find)
  # Lines of text start without spaces; code and lists have theirs already.
  text <- gsub("[ \t]+\n", "\n", text)
  trimws(gsub("\n{3,}", "\n\n", text))
}

md_plain <- function(x) {
  text <- gsub("\\s+", " ", rd_md(x, function(...) NULL))
  trimws(gsub("\\\\([][*_<>`$#~\\\\])", "\\1", gsub("(?<!\\\\)`", "", text, perl = TRUE)))
}

escape_md <- function(x) gsub("([][*_<>`$~\\\\])", "\\\\\\1", x)

# Code between backticks, as many as it takes.
code_md <- function(text) {
  text <- gsub("\\s+", " ", text)
  if (!nzchar(trimws(text))) return("")
  runs <- regmatches(text, gregexpr("`+", text))[[1]]
  fence <- strrep("`", max(0, nchar(runs)) + 1)
  pad <- if (grepl("^`|`$", text)) " " else ""
  paste0(fence, pad, trimws(text), pad, fence)
}

fence_md <- function(text, language = "r") {
  text <- sub("^\n+", "", sub("\\s+$", "", text))
  runs <- regmatches(text, gregexpr("`{3,}", text))[[1]]
  fence <- strrep("`", max(2, nchar(runs)) + 1)
  paste0("\n\n", fence, language, "\n", text, "\n", fence, "\n\n")
}

indent_md <- function(text, first, rest = strrep(" ", nchar(first))) {
  lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  if (!length(lines)) lines <- ""
  paste0(c(first, ifelse(nzchar(lines[-1]), rest, "")), lines, collapse = "\n")
}

blocks_md <- function(x, find) {
  if (!is.list(x)) return(one_md(x, find))
  paste(vapply(unclass(x), one_md, "", find = find), collapse = "")
}

raw_text <- function(x) {
  if (!is.list(x)) return(paste(x, collapse = ""))
  tag <- rd_tag(x)
  if (tag %in% c("\\dots", "\\ldots")) return("...")
  if (tag == "\\R") return("R")
  if (tag == "\\out") return("")
  if (tag %in% c("\\if", "\\ifelse")) return(raw_text(for_html(x)))
  if (tag == "\\href") return(raw_text(x[[2]]))
  paste(vapply(unclass(x), raw_text, ""), collapse = "")
}

# What \if and \ifelse give on a web page.
for_html <- function(x) {
  format <- trimws(strsplit(paste(unlist(x[[1]]), collapse = ""), ",")[[1]])
  if (any(format %in% c("html", "TRUE"))) x[[2]] else if (length(x) > 2) x[[3]] else list()
}

one_md <- function(x, find) {
  tag <- rd_tag(x)
  inner <- function(y = x) blocks_md(y, find)
  # Emphasis can't have spaces at its ends.
  around <- function(mark) {
    text <- trimws(inner())
    if (nzchar(text)) paste0(mark, text, mark) else ""
  }
  switch(tag,
    "COMMENT" = "",
    "TEXT" = {
      text <- escape_md(paste(x, collapse = ""))
      # A line that would become a heading, a list or a quote.
      text <- sub("^([ \t]*)([#+-]|[0-9]+[.)])(?=\\s)", "\\1\\\\\\2", text, perl = TRUE)
      sub("^[ \t]+(?=\\S)", " ", text, perl = TRUE)
    },
    "RCODE" = , "VERB" = paste(x, collapse = ""),
    "\\code" = {
      # A link in code: the code is the link's text.
      links <- Filter(function(y) rd_tag(y) %in% c("\\link", "\\linkS4class"), unclass(x))
      text <- code_md(raw_text(x))
      name <- regmatches(text, regexec("^`vignette\\([\"']([A-Za-z0-9._-]+)[\"']\\)`$", text))[[1]]
      url <- if (length(name)) find(name[[2]], article = TRUE)
      if (!is.null(url)) sprintf("[%s](%s)", text, url)
      else if (length(links) == 1) link_md(text, links[[1]], find)
      else text
    },
    "\\verb" = , "\\samp" = , "\\kbd" = , "\\env" = , "\\option" = , "\\command" = , "\\file" = ,
    "\\var" = code_md(raw_text(x)),
    "\\preformatted" = fence_md(raw_text(x)),
    "\\link" = , "\\linkS4class" = link_md(inner(), x, find),
    "\\url" = sprintf("<%s>", trimws(raw_text(x))),
    "\\email" = sprintf("[%1$s](mailto:%1$s)", trimws(raw_text(x))),
    "\\href" = sprintf("[%s](%s)", trimws(inner(x[[2]])), address_md(raw_text(x[[1]]))),
    "\\emph" = , "\\dfn" = , "\\cite" = around("*"),
    "\\strong" = , "\\bold" = around("**"),
    "\\dQuote" = paste0("\u201c", inner(), "\u201d"),
    "\\sQuote" = paste0("\u2018", inner(), "\u2019"),
    "\\R" = "R",
    "\\dots" = , "\\ldots" = "...",
    "\\cr" = "  \n",
    "\\tab" = " ",
    "\\eqn" = sprintf("$%s$", trimws(paste(unlist(x[[1]]), collapse = ""))),
    "\\deqn" = sprintf("\n\n$$\n%s\n$$\n\n", trimws(paste(unlist(x[[1]]), collapse = ""))),
    "\\figure" = figure_md(x),
    "\\out" = , "\\Sexpr" = "",
    "\\if" = , "\\ifelse" = inner(for_html(x)),
    "\\itemize" = list_md(x, function(i) "- ", find),
    "\\enumerate" = list_md(x, function(i) paste0(i, ". "), find),
    "\\describe" = described_md(x, find),
    "\\tabular" = table_md(x, find),
    "\\section" = , "\\subsection" = sprintf(
      "\n\n%s %s\n\n%s\n\n", if (tag == "\\section") "##" else "###", trimws(inner(x[[1]])), inner(x[[2]])
    ),
    if (is.list(x)) inner() else escape_md(paste(x, collapse = ""))
  )
}

address_md <- function(url) gsub(")", "%29", gsub("(", "%28", gsub("\\s", "", url), fixed = TRUE), fixed = TRUE)

link_md <- function(text, link, find) {
  option <- paste(unlist(attr(link, "Rd_option")), collapse = "")
  topic <- trimws(raw_text(link))
  package <- NULL
  if (rd_tag(link) == "\\linkS4class") topic <- paste0(topic, "-class")
  if (startsWith(option, "=")) topic <- substring(option, 2)
  else if (nzchar(option)) {
    package <- sub(":.*", "", option)
    if (grepl(":", option, fixed = TRUE)) topic <- sub("^[^:]*:", "", option)
  }
  url <- find(topic, package)
  if (is.null(url) || !nzchar(trimws(text))) text else sprintf("[%s](%s)", trimws(text), url)
}

figure_md <- function(x) {
  path <- trimws(paste(unlist(x[[1]]), collapse = ""))
  # Badges say it in words elsewhere on the page.
  if (startsWith(basename(path), "lifecycle-")) return("")
  alt <- if (length(x) > 1) trimws(paste(unlist(x[[2]]), collapse = "")) else ""
  if (grepl("^options:", alt)) {
    said <- regmatches(alt, regexec("alt=['\"]([^'\"]*)", alt))[[1]]
    alt <- if (length(said)) said[[2]] else ""
  }
  sprintf("\n\n![%s](man/figures/%s)\n\n", escape_md(alt), address_md(path))
}

list_md <- function(x, mark, find) {
  items <- list()
  for (part in unclass(x)) {
    if (rd_tag(part) == "\\item") items[[length(items) + 1]] <- list()
    else if (length(items)) items[[length(items)]] <- c(items[[length(items)]], list(part))
  }
  text <- vapply(seq_along(items), function(i) indent_md(rd_md(items[[i]], find), mark(i)), "")
  paste0("\n\n", paste(text, collapse = "\n"), "\n\n")
}

described_md <- function(x, find) {
  items <- Filter(function(y) rd_tag(y) == "\\item" && length(y) > 1, unclass(x))
  text <- vapply(items, function(item) {
    name <- trimws(gsub("\\s+", " ", rd_md(item[[1]], find)))
    if (!grepl("^[`*[]", name) && nzchar(name)) name <- paste0("**", name, "**")
    indent_md(paste0(name, if (nzchar(name)) ": ", rd_md(item[[2]], find)), "- ")
  }, "")
  paste0("\n\n", paste(text, collapse = "\n"), "\n\n")
}

table_md <- function(x, find) {
  rows <- list(list(list()))
  for (part in unclass(x[[2]])) {
    n <- length(rows)
    if (rd_tag(part) == "\\cr") rows[[n + 1]] <- list(list())
    else if (rd_tag(part) == "\\tab") rows[[n]] <- c(rows[[n]], list(list()))
    else {
      m <- length(rows[[n]])
      rows[[n]][[m]] <- c(rows[[n]][[m]], list(part))
    }
  }
  cells <- lapply(rows, function(row) vapply(row, function(cell) {
    gsub("|", "\\|", trimws(gsub("\\s+", " ", rd_md(cell, find))), fixed = TRUE)
  }, ""))
  cells <- Filter(function(row) any(nzchar(row)), cells)
  if (!length(cells)) return("")
  wide <- max(lengths(cells))
  line <- function(row) paste0("| ", paste(c(row, rep("", wide - length(row))), collapse = " | "), " |")
  paste0("\n\n", paste(c(
    line(cells[[1]]), paste0("|", strrep(" --- |", wide)), vapply(cells[-1], line, "")
  ), collapse = "\n"), "\n\n")
}

# --- Usage --------------------------------------------------------------------

usage_code <- function(rd) {
  method <- function(x) {
    kind <- if (rd_tag(x) == "\\S4method") "S4 method for signature" else "S3 method for class"
    sprintf("# %s '%s'\n%s", kind, raw_text(x[[2]]), raw_text(x[[1]]))
  }
  text <- function(x) {
    if (rd_tag(x) %in% c("\\method", "\\S3method", "\\S4method")) method(x)
    else if (is.list(x) && !nzchar(rd_tag(x))) paste(vapply(unclass(x), text, ""), collapse = "")
    else raw_text(x)
  }
  parts <- vapply(rd_parts(rd, "\\usage"), function(x) {
    paste(vapply(unclass(x), text, ""), collapse = "")
  }, "")
  trimws(gsub("\n{3,}", "\n\n", paste(parts, collapse = "\n\n")))
}

# list(list(name, text)) for the arguments, which can share a text.
argument_texts <- function(rd, find) {
  items <- unlist(lapply(rd_parts(rd, "\\arguments"), function(x) {
    Filter(function(y) rd_tag(y) == "\\item" && length(y) > 1, unclass(x))
  }), recursive = FALSE)
  lapply(items, function(item) {
    name <- gsub("\\", "", gsub("\\s+", " ", raw_text(item[[1]])), fixed = TRUE)
    list(name = trimws(name), text = rd_md(item[[2]], find))
  })
}

# Everything under the arguments, in the order that helps most.
body_md <- function(rd, find) {
  part <- function(tag, title) {
    found <- rd_parts(rd, tag)
    if (!length(found)) return("")
    text <- paste(vapply(found, function(x) {
      items <- Filter(function(y) rd_tag(y) == "\\item", unclass(x))
      # \value holds items without a list around them.
      if (length(items) && all(lengths(items) > 1)) {
        rest <- Filter(function(y) rd_tag(y) != "\\item", unclass(x))
        paste0(rd_md(rest, find), described_md(items, find))
      } else rd_md(x, find)
    }, ""), collapse = "\n\n")
    if (nzchar(trimws(text))) sprintf("## %s\n\n%s", title, trimws(text)) else ""
  }
  own <- vapply(rd_parts(rd, "\\section"), function(x) trimws(one_md(x, find)), "")
  # The badge at the top says it.
  own <- own[!grepl("^## Lifecycle\\s*$", own)]
  text <- c(
    part("\\value", "Value"), part("\\details", "Details"), part("\\format", "Format"), own,
    part("\\note", "Note"), part("\\source", "Source"), part("\\references", "References"),
    part("\\seealso", "See also")
  )
  rd_tidy(paste(text[nzchar(text)], collapse = "\n\n"))
}

rd_tidy <- function(text) trimws(gsub("\n{3,}", "\n\n", gsub("[ \t]+\n", "\n", text)))

# --- Examples -----------------------------------------------------------------

# The code of the examples as list(code, how): "run"; "show", which is not run; or
# "hide", which runs and isn't shown.
example_code <- function(rd) {
  pieces <- list()
  add <- function(code, how) {
    n <- length(pieces)
    if (n && pieces[[n]]$how == how) pieces[[n]]$code <<- paste0(pieces[[n]]$code, code)
    else pieces[[n + 1]] <<- list(code = code, how = how)
  }
  walk <- function(x, how) {
    tag <- rd_tag(x)
    if (tag == "COMMENT") return()
    if (!is.list(x)) return(add(paste(x, collapse = ""), how))
    to <- switch(tag, "\\dontrun" = "show", "\\dontshow" = , "\\testonly" = "hide", how)
    for (y in unclass(x)) walk(y, if (how == "show") "show" else to)
  }
  for (part in rd_parts(rd, "\\examples")) for (y in unclass(part)) walk(y, "run")
  when_possible(pieces)
}

# roxygen2's @examplesIf: `if (condition) withAutoprint({` and `})`, both hidden.
when_possible <- function(pieces) {
  out <- list()
  runs <- TRUE
  for (piece in pieces) {
    if (piece$how == "hide" && grepl("# examplesIf", piece$code, fixed = TRUE)) {
      test <- regmatches(piece$code, regexec("if \\((.*)\\) \\(?(if|withAutoprint)", piece$code))[[1]]
      runs <- !length(test) ||
        isTRUE(tryCatch(eval(parse(text = test[[2]]), globalenv()), error = function(e) FALSE))
      next
    }
    if (!runs && piece$how == "run") piece$how <- "show"
    out[[length(out) + 1]] <- piece
  }
  out
}

# What draws a plot, and what a next call can add to it.
DRAWS <- "^(plot|hist|barplot|boxplot|image|persp|contour|filled|par|layout|curve|pairs|map|coplot|matplot|dotchart|pie|stripchart|mosaicplot|sunflowerplot|biplot|qqnorm|heatmap|screeplot|interaction)"

called <- function(x) if (is.call(x)) as.character(x[[1]])[[1]] else ""

# Code as steps that each show something, so that a result is right under what
# made it: split at its empty lines, and after each call that isn't kept. What only
# prepares (assignments, library()) stays with the step after it, and what comes
# after a plot can add to it, so it stays there.
split_steps <- function(code) {
  steps <- steps_of(code, calls = TRUE)
  # A page of one-line blocks is hard to read too.
  if (length(steps) > 25) steps_of(code, calls = FALSE) else steps
}

steps_of <- function(code, calls) {
  lines <- strsplit(code, "\n", fixed = TRUE)[[1]]
  exprs <- tryCatch(parse(text = code, keep.source = TRUE), error = function(e) NULL)
  if (is.null(exprs)) return(trim_code(code))
  at <- vapply(attr(exprs, "srcref"), function(x) as.integer(x)[c(1, 3)], integer(2))
  inside <- rep(FALSE, length(lines))
  for (i in seq_along(exprs)) inside[at[1, i]:at[2, i]] <- TRUE
  breaks <- which(!nzchar(trimws(lines)) & !inside)
  prepares <- function(x) called(x) %in% c("<-", "=", "library", "require", "set.seed", "data", "options")
  draws <- vapply(as.list(exprs), function(x) grepl(DRAWS, called(x)), NA)
  # The line after which each next line is another step.
  after <- function(i) {
    end <- at[2, i]
    i < length(exprs) && at[1, i + 1] > end && !prepares(exprs[[i]])
  }
  if (calls) for (i in seq_along(exprs)) if (after(i)) breaks <- c(breaks, at[2, i] + 1)
  # From a plot to the next one there are no steps.
  plots <- which(draws)
  for (i in plots) {
    next_plot <- plots[plots > i]
    to <- if (length(next_plot)) at[1, next_plot[[1]]] - 1 else length(lines)
    if (grepl("^(par|layout)", called(exprs[[i]]))) to <- length(lines)
    breaks <- breaks[breaks <= at[1, i] | breaks > to]
  }
  group <- findInterval(seq_along(lines), sort(unique(breaks)))
  steps <- character()
  held <- character()
  for (g in unique(group)) {
    held <- c(held, lines[group == g])
    own <- if (length(exprs)) exprs[group[at[1, ]] == g] else list()
    if (length(own) && !all(vapply(as.list(own), prepares, NA))) {
      steps <- c(steps, paste(held, collapse = "\n"))
      held <- character()
    }
  }
  if (any(nzchar(trimws(held)))) {
    rest <- paste(held, collapse = "\n")
    # Comments at the end belong to what they follow.
    if (length(steps) && !any(inside[group == max(group)])) steps[[length(steps)]] <- paste(steps[[length(steps)]], rest, sep = "\n")
    else steps <- c(steps, rest)
  }
  steps <- trim_code(steps)
  steps[nzchar(steps)]
}

trim_code <- function(code) gsub("^\\s*\n|\\s+$", "", gsub("\n{3,}", "\n\n", code))

# The examples as a Quarto file: what is shown, and what runs.
example_files <- function(rd, package) {
  pieces <- example_code(rd)
  if (!any(vapply(pieces, function(p) p$how != "hide" && nzchar(trimws(p$code)), NA))) return(NULL)
  shown <- character()
  run <- c("---", "execute:", "  error: true", "---", "")
  chunk <- function(code) paste0("```{r}\n", code, "\n```\n")
  first <- sprintf("library(%s)", package)
  if (!any(vapply(pieces, function(p) p$how == "run" && nzchar(trimws(p$code)), NA))) first <- NULL
  for (piece in pieces) {
    if (!nzchar(trimws(piece$code))) next
    # "# A title ------------" is as wide as a screen, and says nothing more than its title.
    piece$code <- gsub("(?m)^([ \\t]*#+ .*?[^-=#* \\t\\n])[ \\t]*[-=#*]{4,}[ \\t]*$", "\\1", piece$code, perl = TRUE)
    if (piece$how == "show") shown <- c(shown, trimws(fence_md(piece$code)), "")
    else if (piece$how == "hide") run <- c(run, chunk(trim_code(piece$code)))
    else for (step in split_steps(piece$code)) {
      # Whoever copies the first step has what it needs.
      if (!is.null(first)) {
        if (!grepl(first, step, fixed = TRUE)) step <- paste(first, step, sep = "\n")
        first <- NULL
      }
      shown <- c(shown, chunk(step))
      run <- c(run, chunk(step))
    }
  }
  list(shown = paste(shown, collapse = "\n"), run = paste(run, collapse = "\n"))
}
