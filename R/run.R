# Runs the file in an R session of its own, and brings back what it gave.
# With `all`, also for every position of its controls. `progress` hears how many of
# those are done. `lib` is a library to look in first.
run_file <- function(file, source, out, controls = list(), all = FALSE,
                     progress = function(done, total) NULL, lib = NULL) {
  dir.create(out)
  heard <- function(line) {
    at <- regmatches(line, regexec(paste0("^", PROGRESS, "(\\d+) (\\d+)"), line))[[1]]
    if (length(at)) progress(as.integer(at[[2]]), as.integer(at[[3]]))
  }
  tryCatch(
    callr::r(
      function(...) utils::getFromNamespace("collect", "substancer")(...),
      args = list(
        source = source, dir = dirname(file), out = out, controls = controls, all = all
      ),
      callback = heard,
      wd = dirname(file),
      libpath = c(lib, .libPaths()),
      # Packages and settings of the project, as when it is rendered.
      user_profile = "project",
      package = FALSE
    ),
    callr_error = function(e) {
      reason <- conditionMessage(if (is.null(e$parent)) e else e$parent)
      cli::cli_abort(c("The R code stopped, so nothing was sent.", "x" = "{reason}"), call = NULL)
    }
  )
}

# Runs in that session. Knits the source with hooks that keep each chunk's
# results apart, the way an R block in Substance shows them, instead of writing a
# file. Returns list(chunks, values, skipped, variants).
collect <- function(source, dir, out, controls = list(), all = FALSE) {
  setwd(dir)
  source <- normal_lines(source)
  global <- globalenv()
  options(
    warn = 1, width = 80,
    # Nothing should open a window or a browser.
    viewer = NULL, browser = function(url, ...) invisible(), device = function(...) grDevices::pdf(NULL)
  )
  meta <- front_matter(source)
  # R Markdown's long form: {value: 5, input: slider, ...}.
  params <- lapply(meta$params, function(p) {
    if (is.list(p) && "value" %in% names(p)) p$value else p
  })
  # A control is where Substance has it, which is always one of its steps.
  for (control in controls) {
    params[[control$name]] <- control_value(control, control$value)
  }
  if (length(params)) assign("params", params, envir = global)
  # Makes data frames, models and tables print as a line of JSON.
  eval(parse(system.file("tables.R", package = "substancer"), encoding = "UTF-8"), global)
  options(substance.sinks = sinks_of_knitr(), substance.tables = TRUE)
  # Plots and charts in Substance's standard design, whose colours it swaps for those
  # of the site. Without what it needs, such as a recent ggplot2, they keep R's.
  try(eval(parse(system.file("style.R", package = "substancer"), encoding = "UTF-8"), global), silent = TRUE)

  knitr::opts_knit$set(root.dir = dir)
  svg_only <- !capabilities("png")
  do.call(knitr::opts_chunk$set, c(
    list(
      dev = if (svg_only) "svglite" else c("svglite", "png"),
      dpi = 144,
      # The size of a plot in Substance: 720 by 480 pixels.
      fig.width = 7, fig.height = 7 * 480 / 720,
      comment = NA,
      # As in Quarto: an error stops the file, unless the chunk expects it.
      error = FALSE
    ),
    chunk_defaults(meta)
  ))
  # Quarto also writes `{r} x` for `r x`.
  text <- gsub("`\\{r\\} ", "`r ", source)
  knit <- function(step, prefix = "") knit_steps(text, step, file.path(out, paste0(prefix, "plot-")))
  first <- first_run(keep = all && length(controls) > 0)
  got <- knit(first$step)
  got$variants <- list()
  if (all && length(controls)) {
    ran <- first$done()
    more <- every_position(controls, ran$items, ran$snaps, got, params, knit, function(done, total) {
      cat(PROGRESS, done, " ", total, "\n", sep = "", file = stderr())
    })
    got$variants <- more$variants
    got$skipped <- union(got$skipped, more$notes)
  }
  got
}

# Starts the lines with which the session says how far it is.
PROGRESS <- "substancer-progress:"

# Knits the text. `step(kind, code, options)` hears of each R chunk and each value
# in the text before it runs, and says whether it should.
knit_steps <- function(text, step, plots) {
  results <- new_results(plots)
  knitr::opts_chunk$set(render = function(x, ...) results$show(x))
  # knitr calls the hook of an option for every chunk that has it, just before the
  # chunk runs. Every chunk has `eval`.
  knitr::opts_hooks$set(eval = function(options) {
    is_r <- identical(tolower(options$engine), "r")
    if (is_r && !isFALSE(options$eval) &&
        !step("chunk", paste(options$code, collapse = "\n"), option_code(options))) {
      options$eval <- FALSE
    }
    results$start(options)
    options$cache <- FALSE # What comes out of the cache passes no hooks.
    # Vignettes often ask for output as comments, which would hide the tables.
    options$comment <- NA
    options$collapse <- FALSE
    options$fig.path <- plots
    # As in a document: a ggplot becomes one to point at.
    options(substance.interactive = isTRUE(options$interactive))
    if (is_r) fit_plots(options)
    # Also around what R draws without ggplot2, unless the chunk has a colour for that.
    if (!any(c("bg", options$dev) %in% names(options$dev.args))) {
      options$dev.args <- c(list(bg = getOption("substancer.paper", "white")), options$dev.args)
    }
    if (!is_r) {
      # Other languages are shown, not run, and need nothing installed.
      nothing <- list(function(options) "")
      names(nothing) <- options$engine
      do.call(knitr::knit_engines$set, nothing)
    }
    options
  })
  hook <- function(add) function(x, options) {
    add(x)
    ""
  }
  knitr::knit_hooks$set(
    source = function(x, options) "",
    output = hook(results$output),
    message = hook(results$message),
    warning = hook(results$message),
    error = hook(results$error),
    plot = hook(results$plot),
    evaluate.inline = function(code, envir) {
      if (step("value", code)) results$value(code, format_value(eval(parse(text = code), envir)))
      ""
    }
  )
  tryCatch(
    knitr::knit(text = text, quiet = TRUE, envir = globalenv()),
    error = function(e) stop(results$where(), conditionMessage(e), call. = FALSE)
  )
  results$all()
}

# A plot that is drawn wider than the page is shown smaller: its text and lines make
# up for that, as in Substance. An interactive one is laid out for the page.
fit_plots <- function(options) {
  width <- suppressWarnings(as.numeric(options$fig.width))
  zoom <- if (length(width) == 1 && is.finite(width) && !isTRUE(options$interactive)) max(1, width / 7) else 1
  fit <- getOption("substance.plot.zoom")
  if (!is.function(fit) || identical(zoom, getOption("substancer.zoom", 1))) return(invisible())
  options(substancer.zoom = zoom)
  try(fit(zoom), silent = TRUE)
}

# Notes in the file of a plot which design it is in, so that Substance can show it in
# that of the site (inst/style.R). Its fonts are those of this computer: a reader's
# may not have them, and takes one of the same kind.
mark_plot <- function(file) {
  svg <- readChar(file, file.size(file), useBytes = TRUE)
  mark <- getOption("substancer.mark")
  at <- regexpr("<svg\\b[^>]*>", svg, useBytes = TRUE)
  if (is.null(mark) || at < 0) return(invisible())
  end <- at + attr(at, "match.length") - 1
  bytes <- charToRaw(svg)
  svg <- rawToChar(c(bytes[seq_len(end)], charToRaw(mark), bytes[-seq_len(end)]))
  fonts <- unique(regmatches(svg, gregexpr("font-family: \"[^\"]+\";", svg, useBytes = TRUE))[[1]])
  for (font in fonts) {
    kind <- if (grepl("mono|courier", font, ignore.case = TRUE)) "monospace"
      else if (grepl("sans", font, ignore.case = TRUE)) "sans-serif"
      else if (grepl("serif|times|georgia|roman", font, ignore.case = TRUE)) "serif"
      else "sans-serif"
    svg <- gsub(font, sub(";$", paste0(", ", kind, ";"), font), svg, fixed = TRUE, useBytes = TRUE)
  }
  writeBin(charToRaw(svg), file)
}

# Marks messages, warnings and errors in the output of an R block.
STDERR <- "! "

# A drawing with very many points is smaller as pixels.
MAX_SVG <- 1e6

# Starts the lines of output that hold a plotly chart or widget, and a table
# (inst/tables.R).
CHART_LINE <- "\034"
TABLE_LINE <- "\035"

is_list_of_tags <- function(x) inherits(x, "shiny.tag.list") || identical(class(x), "list")

# `path` starts the names of the files that it writes.
new_results <- function(path) {
  chunks <- list()
  values <- list()
  skipped <- character()
  label <- NULL
  size <- c(720, 480)
  widgets <- 0

  change <- function(name, value) {
    n <- length(chunks)
    chunks[[n]][[name]] <<- c(chunks[[n]][[name]], value)
  }
  say <- function(text) {
    lines <- strsplit(sub("\n+$", "", paste(text, collapse = "\n")), "\n", fixed = TRUE)[[1]]
    if (length(lines)) change("output", paste0(STDERR, lines))
  }
  skip <- function(what) skipped <<- unique(c(skipped, what))

  # Takes the charts and widgets out of the output. Each goes in a file, which is a
  # plot of the chunk: Substance makes the picture that shows until it is drawn.
  take_widgets <- function(text) {
    if (!grepl(CHART_LINE, text, fixed = TRUE)) return(text)
    lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
    is_chart <- startsWith(lines, CHART_LINE)
    for (at in which(is_chart)) {
      # The rows of a widget's table come right after it, and stay in the output.
      rows <- character()
      while (at < length(lines) && startsWith(lines[[at + 1]], TABLE_LINE)) {
        at <- at + 1
        rows <- c(rows, substring(lines[[at]], 2))
      }
      widgets <<- widgets + 1
      file <- paste0(path, "widget-", widgets, WIDGET_FILE)
      dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
      chart <- lines[[at - length(rows)]]
      write_utf8(sprintf(
        '{"width":%d,"height":%d,"rows":[%s],"chart":%s}',
        as.integer(size[[1]]), as.integer(size[[2]]), paste(rows, collapse = ","), substring(chart, 2)
      ), file)
      change("plots", normalizePath(file))
    }
    paste(lines[!is_chart], collapse = "\n")
  }
  # Widgets that are together in a list, as code with a loop has them.
  has_widget <- function(x) {
    inherits(x, "htmlwidget") || (is_list_of_tags(x) && any(vapply(x, has_widget, NA)))
  }
  show_all <- function(x) {
    if (inherits(x, "htmlwidget")) print(x)
    else if (is_list_of_tags(x) && has_widget(x)) for (one in x) show_all(one)
    else if (length(x)) skip(sprintf("HTML that R code makes is left out (in the chunk %s).", label))
  }

  list(
    start = function(options) {
      label <<- options$label
      # In CSS pixels, of which a plot of 7 inches is 720.
      inches <- suppressWarnings(as.numeric(c(options$fig.width, options$fig.height)))
      size <<- if (length(inches) == 2 && all(is.finite(inches))) round(inches * 720 / 7) else c(720, 480)
      if (!identical(tolower(options$engine), "r") || isFALSE(options$eval)) return()
      chunks[[length(chunks) + 1]] <<- list(
        code = paste(options$code, collapse = "\n"),
        output = character(), plots = character(), failed = FALSE
      )
    },
    show = function(x) {
      # The same names in the page of a widget each time, so that the same result is.
      if (isNamespaceLoaded("htmlwidgets")) getExportedValue("htmlwidgets", "setWidgetIdSeed")(1)
      if (inherits(x, c("shiny.tag", "shiny.tag.list"))) show_all(x) else print(x)
    },
    output = function(x) {
      text <- sub("\n$", "", x)
      rest <- take_widgets(text)
      if (nzchar(rest) || !nzchar(text)) change("output", rest)
    },
    message = say,
    error = function(x) {
      # "Error in f():\n! message", as evaluate has it, on one line.
      say(sub("^(Error[^\n]*:)\n! ", "\\1 ", x))
      chunks[[length(chunks)]]$failed <<- TRUE
    },
    plot = function(file) {
      pixels <- sub("\\.svg$", ".png", file)
      if (grepl("\\.svg$", file) && isTRUE(file.size(file) > MAX_SVG) && file.exists(pixels)) {
        file <- pixels
      }
      if (file.exists(file) && !is.null(image_type(file))) {
        # Only what this run drew, never a file of the author's.
        if (startsWith(file, path) && grepl("\\.svg$", file)) mark_plot(file)
        change("plots", normalizePath(file))
      } else skip(sprintf("A plot of a kind Substance can't show was left out (%s).", basename(file)))
    },
    value = function(code, value) {
      values[[length(values) + 1]] <<- list(code = trimws(code), value = value)
    },
    where = function() if (is.null(label)) "" else sprintf("In the chunk %s: ", label),
    all = function() {
      list(
        chunks = lapply(chunks, function(chunk) {
          chunk$output <- paste(chunk$output, collapse = "\n")
          chunk
        }),
        values = values,
        skipped = skipped
      )
    }
  )
}

# How many sinks R's output already goes through inside a chunk, which tells the
# table code whether capture.output() asked for plain text.
sinks_of_knitr <- function() {
  said <- Filter(is.character, evaluate::evaluate("cat(sink.number())"))
  if (length(said)) as.integer(said[[1]]) else 1L
}

# Chunk options from the front matter, the general ones first, as Substance
# reads them.
chunk_defaults <- function(meta) {
  at <- function(x, name) if (is.list(x) && is.list(x[[name]])) x[[name]] else list()
  sizes <- function(x) x[intersect(names(x), c("fig-width", "fig-height", "fig-asp"))]
  all <- list()
  for (part in list(sizes(meta), sizes(at(at(meta, "format"), "html")),
                    at(meta, "execute"), at(at(meta, "knitr"), "opts_chunk"))) {
    names(part) <- gsub("-", ".", names(part), fixed = TRUE)
    all[names(part)] <- part
  }
  # Quarto's own, not knitr's; Substance follows it.
  all$output <- NULL
  all$cache <- NULL
  all
}

# The value of an expression in the text, as Substance writes it.
format_value <- function(x) {
  if (is.null(x)) return("")
  if (is.factor(x)) x <- as.character(x)
  if (!is.atomic(x)) return(paste0("<", paste(class(x), collapse = "/"), ">"))
  x <- if (is.numeric(x) && !is.object(x)) {
    vapply(x, function(v) format(v, digits = getOption("digits")), "")
  } else {
    trimws(format(x))
  }
  paste(x, collapse = ", ")
}
