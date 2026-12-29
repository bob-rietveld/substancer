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
  results <- new_results()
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

# Marks messages, warnings and errors in the output of an R block.
STDERR <- "! "

# A drawing with very many points is smaller as pixels.
MAX_SVG <- 1e6

new_results <- function() {
  chunks <- list()
  values <- list()
  skipped <- character()
  label <- NULL

  change <- function(name, value) {
    n <- length(chunks)
    chunks[[n]][[name]] <<- c(chunks[[n]][[name]], value)
  }
  say <- function(text) {
    lines <- strsplit(sub("\n+$", "", paste(text, collapse = "\n")), "\n", fixed = TRUE)[[1]]
    if (length(lines)) change("output", paste0(STDERR, lines))
  }
  skip <- function(what) skipped <<- unique(c(skipped, what))

  list(
    start = function(options) {
      label <<- options$label
      if (!identical(tolower(options$engine), "r") || isFALSE(options$eval)) return()
      chunks[[length(chunks) + 1]] <<- list(
        code = paste(options$code, collapse = "\n"),
        output = character(), plots = character(), failed = FALSE
      )
    },
    show = function(x) {
      if (inherits(x, c("htmlwidget", "shiny.tag", "shiny.tag.list"))) {
        skip(sprintf("Interactive widgets are left out (in the chunk %s).", label))
      } else print(x)
    },
    output = function(x) change("output", sub("\n$", "", x)),
    message = say,
    error = function(x) {
      # "Error in f():\n! message", as evaluate has it, on one line.
      say(sub("^(Error[^\n]*:)\n! ", "\\1 ", x))
      chunks[[length(chunks)]]$failed <<- TRUE
    },
    plot = function(path) {
      pixels <- sub("\\.svg$", ".png", path)
      if (grepl("\\.svg$", path) && isTRUE(file.size(path) > MAX_SVG) && file.exists(pixels)) {
        path <- pixels
      }
      if (file.exists(path) && !is.null(image_type(path))) change("plots", normalizePath(path))
      else skip(sprintf("A plot of a kind Substance can't show was left out (%s).", basename(path)))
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
