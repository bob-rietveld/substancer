# Sliders, choices and switches: the `params` with an `input` at the top of a file.
# Readers of an article can move them. They run no R, so this works out what every
# position gives before the file is published. It runs in the session of `collect()`.

# What Substance takes: positions of controls that change the same results, and
# of all controls together.
MAX_TOGETHER <- 100
MAX_POSITIONS <- 200

# The file was knitted once: `items` are its R chunks and the values in its text,
# in order, and `snaps[[i]]` holds R's variables just before item i (the last one
# those at the end). For each position, only the items that depend on a control
# run again, each with the variables it had the first time, except for what the
# items before it changed.
#
# `knit(step, prefix)` knits the file; `step(kind, code)` says whether to run an item.
every_position <- function(controls, items, snaps, base, params, knit, progress) {
  uses <- controls_used(items, snaps, vapply(controls, `[[`, "", "name"))
  groups <- group_controls(uses, controls)
  sizes <- vapply(groups, function(g) prod(lengths(lapply(g, function(c) c$values))), 0)
  check_positions(groups, sizes)
  notes <- character()
  for (control in controls) {
    if (!control$name %in% unlist(uses)) {
      notes <- c(notes, sprintf("No code reads params$%s, so moving it changes nothing.", control$name))
    }
  }

  variants <- list()
  for (group in groups) {
    names <- vapply(group, `[[`, "", "name")
    active <- vapply(uses, function(u) any(u %in% names), NA)
    start <- vapply(group, function(c) match(c$value, c$values), 1L)
    rows <- expand.grid(lapply(group, function(c) seq_along(c$values)))
    # Where the controls are now goes last, to see that it still gives the same.
    now <- apply(rows, 1, function(row) all(row == start))
    rows <- rbind(rows[!now, , drop = FALSE], rows[now, , drop = FALSE])
    for (r in seq_len(nrow(rows))) {
      at <- unname(unlist(Map(function(control, i) control$values[[i]], group, unlist(rows[r, ]))))
      own <- params
      own[names] <- Map(control_value, group, at)
      k <- length(variants) + 1
      stepper <- again(items, snaps, active, own)
      got <- tryCatch(knit(stepper$step, sprintf("at%d-", k)), error = function(e) {
        where <- paste(sprintf("%s at %s", names, at), collapse = " and ")
        stop(sprintf("With %s: %s", where, conditionMessage(e)), call. = FALSE)
      })
      stepper$finish()
      places <- function(kind) {
        which(vapply(items, `[[`, "", "kind") == kind & active)
      }
      variants[[k]] <- list(
        controls = I(names),
        values = I(at),
        chunks = Map(function(i, chunk) {
          list(index = items[[i]]$index - 1L, output = chunk$output, plots = chunk$plots)
        }, places("chunk"), got$chunks),
        inline = Map(function(i, value) {
          list(index = items[[i]]$index - 1L, value = value$value)
        }, places("value"), got$values)
      )
      notes <- union(notes, got$skipped)
      progress(k, sum(sizes))
    }
    notes <- c(notes, unlike(variants[[length(variants)]], base))
  }
  list(variants = variants, notes = notes)
}

# A value of a control, which Substance writes as text.
control_value <- function(control, text) {
  switch(control$type, logical = text == "TRUE", number = as.numeric(text), text)
}

check_positions <- function(groups, sizes) {
  fewer <- "Give them fewer steps, or send the file without publish = TRUE."
  if (any(sizes > MAX_TOGETHER)) {
    big <- which.max(sizes)
    names <- paste0("params$", vapply(groups[[big]], `[[`, "", "name"), collapse = " and ")
    stop(sprintf(
      "%s can be at %d positions%s. An article can have %d. %s", names, sizes[[big]],
      if (length(groups[[big]]) > 1) " together, because they change the same results" else "",
      MAX_TOGETHER, fewer
    ), call. = FALSE)
  }
  if (sum(sizes) > MAX_POSITIONS) {
    stop(sprintf("The controls can be at %d positions. An article can have %d. %s",
      sum(sizes), MAX_POSITIONS, fewer), call. = FALSE)
  }
}

# Controls that change the same item go together: they need every combination.
group_controls <- function(uses, controls) {
  groups <- list()
  for (used in unique(Filter(length, uses))) {
    shares <- vapply(groups, function(g) any(g %in% used), NA)
    groups <- c(groups[!shares], list(unique(c(unlist(groups[shares]), used))))
  }
  # In the order of the file.
  names <- vapply(controls, `[[`, "", "name")
  groups <- lapply(groups, function(g) controls[names %in% g])
  groups[order(vapply(groups, function(g) match(g[[1]]$name, names), 1L))]
}

# Says which chunks don't give the same when nothing but the run is different.
unlike <- function(variant, base) {
  told <- function(chunk) {
    lines <- strsplit(chunk$output, "\n", fixed = TRUE)[[1]]
    list(lines[!startsWith(lines, STDERR)], unname(tools::md5sum(chunk$plots)))
  }
  changed <- Filter(function(chunk) {
    !identical(told(chunk), told(base$chunks[[chunk$index + 1]]))
  }, variant$chunks)
  vapply(changed, function(chunk) {
    sprintf(
      "Look at this code, whose result is different each time it runs: %s. If it changes an object in place, moving a control can show the wrong result.",
      first_line(base$chunks[[chunk$index + 1]]$code)
    )
  }, "")
}

# --- Running part of the file again ---------------------------------------------

variables <- function() as.list.environment(globalenv(), all.names = TRUE)

again <- function(items, snaps, active, params) {
  i <- 0
  # The item that ran last, whose changes aren't in `other` yet.
  ran <- NULL
  # How R's variables differ from the first time: new values, and names that are gone.
  other <- list(set = list(params = params), gone = character())
  # Each item draws the random numbers it drew the first time, unless a control
  # sets the seed.
  own_seed <- FALSE

  settle <- function() {
    if (is.null(ran)) return()
    if (items[[ran]]$sets_seed) own_seed <<- TRUE
    other <<- differences(variables(), snaps[[ran + 1]])
    if (!own_seed) other <<- without(other, ".Random.seed")
    ran <<- NULL
  }
  list(
    step = function(kind, code, ...) {
      settle()
      i <<- i + 1
      if (i > length(items) || items[[i]]$kind != kind || items[[i]]$code != code) stop(OTHER_ITEMS, call. = FALSE)
      if (!active[[i]]) {
        # What it sets is the same as the first time.
        if (items[[i]]$sets_seed) own_seed <<- FALSE
        other <<- without(other, items[[i]]$changes)
        return(FALSE)
      }
      now <- snaps[[i]]
      now[other$gone] <- NULL
      now[names(other$set)] <- other$set
      rm(list = ls(globalenv(), all.names = TRUE), envir = globalenv())
      list2env(now, envir = globalenv())
      ran <<- i
      TRUE
    },
    finish = function() if (i != length(items)) stop(OTHER_ITEMS, call. = FALSE)
  )
}

OTHER_ITEMS <- "A control can't decide which chunks run. Take it out of the chunk options, and use if () in the code."

differences <- function(now, before) {
  same <- vapply(names(now), function(n) n %in% names(before) && identical(now[[n]], before[[n]]), NA)
  list(set = now[!same], gone = setdiff(names(before), names(now)))
}

without <- function(other, names) {
  list(set = other$set[setdiff(names(other$set), names)], gone = setdiff(other$gone, names))
}

# --- What depends on what -------------------------------------------------------

# For each item the names of the controls that can change it.
controls_used <- function(items, snaps, controls) {
  codes <- vapply(items, function(item) read_params(item, controls), "")
  names(codes) <- paste0("k", seq_along(codes))
  eval(parse(system.file("analyse.R", package = "substancer"), encoding = "UTF-8"), baseenv())
  analyse <- as.environment("substance")$.substance_pipeline$analyse
  found <- jsonlite::fromJSON(analyse(codes), simplifyVector = FALSE)

  uses <- list()
  writers <- list() # By variable: the last item that set it.
  above <- character()
  for (i in seq_along(items)) {
    reads <- c(unlist(found[[i]]$reads), quoted_names(codes[[i]]))
    used <- character()
    for (name in unique(reads)) {
      if (!is.null(writers[[name]])) used <- c(used, uses[[writers[[name]]]])
      else if (name == "params") used <- c(used, controls)
      else if (startsWith(name, "params$")) used <- c(used, intersect(sub("params$", "", name, fixed = TRUE), controls))
    }
    # These can read any variable.
    if (any(unlist(found[[i]]$dynamic) %in% READS_ANY)) used <- c(used, above)
    if (items[[i]]$draws && !items[[i]]$sets_seed && !is.null(writers$.Random.seed)) {
      used <- c(used, uses[[writers$.Random.seed]])
    }
    uses[[i]] <- unique(used)
    above <- union(above, used)
    if (items[[i]]$kind != "chunk") next
    sets <- c(unlist(found[[i]]$writes), items[[i]]$changes, if (items[[i]]$sets_seed) ".Random.seed")
    for (name in unique(sets)) writers[[name]] <- i
  }
  uses
}

READS_ANY <- c("get", "get0", "mget", "exists", "eval", "evalq", "attach", "list2env")
QUOTES <- c("~", "quote", "bquote", "expression", "substitute", "alist")

parse_all <- function(code) tryCatch(as.list(parse(text = code, keep.source = FALSE)), error = function(e) list())

# The code with `params$n` as one name, so that it counts as that control alone.
# With what the code hides: names in "{n}" (glue), scripts it runs, chunk options.
read_params <- function(item, controls) {
  hidden <- parse_all(item$options)
  rename <- function(e) {
    if (is.character(e)) {
      inside <- regmatches(e, gregexpr("\\{[^{}]+\\}", e))
      hidden <<- c(hidden, unlist(lapply(unlist(inside), parse_all)))
      scripts <- e[grepl("\\.[rR]$", e) & file.exists(e)]
      hidden <<- c(hidden, unlist(lapply(scripts, function(f) {
        tryCatch(as.list(parse(f, keep.source = FALSE)), error = function(e) list())
      })))
      return(e)
    }
    if (is.call(e) && length(e) == 3 && (identical(e[[1]], quote(`$`)) || identical(e[[1]], quote(`[[`))) &&
        identical(e[[2]], quote(params))) {
      name <- if (is.character(e[[3]]) || identical(e[[1]], quote(`$`))) as.character(e[[3]])
      if (length(name) == 1) return(as.name(paste0("params$", name)))
    }
    if (is.call(e) || is.pairlist(e)) {
      for (i in seq_along(e)) {
        part <- e[[i]]
        if (!missing(part) && !is.null(part)) e[[i]] <- rename(part)
      }
    }
    e
  }
  out <- lapply(parse_all(item$code), rename)
  # What is hidden can hide more; two levels are enough.
  for (depth in 1:2) {
    more <- hidden
    hidden <- list()
    out <- c(out, lapply(more, rename))
  }
  paste(vapply(out, function(e) paste(deparse(e, width.cutoff = 500L, backtick = TRUE), collapse = "\n"), ""), collapse = "\n")
}

# Names in formulas and quoted code, which the analysis leaves out.
quoted_names <- function(code) {
  out <- character()
  look <- function(e) {
    if (is.call(e) && is.name(e[[1]]) && as.character(e[[1]]) %in% QUOTES) out <<- c(out, all.names(e))
    if (is.call(e) || is.pairlist(e)) {
      for (i in seq_along(e)) {
        part <- e[[i]]
        if (!missing(part) && !is.null(part)) look(part)
      }
    }
  }
  lapply(parse_all(code), look)
  unique(out)
}

# --- The first run ----------------------------------------------------------------

# Keeps the items and R's variables before each of them.
first_run <- function(keep) {
  items <- list()
  snaps <- list()
  counts <- c(chunk = 0L, value = 0L)
  list(
    step = function(kind, code, options = "") {
      if (keep) snaps[[length(snaps) + 1]] <<- variables()
      counts[[kind]] <<- counts[[kind]] + 1L
      items[[length(items) + 1]] <<- list(
        kind = kind, code = code, options = options, index = counts[[kind]],
        sets_seed = grepl("set.seed(", code, fixed = TRUE)
      )
      TRUE
    },
    done = function() {
      snaps[[length(snaps) + 1]] <<- variables()
      for (i in seq_along(items)) {
        change <- differences(snaps[[i + 1]], snaps[[i]])
        changes <- c(names(change$set), change$gone)
        items[[i]]$changes <<- setdiff(changes, ".Random.seed")
        items[[i]]$draws <<- ".Random.seed" %in% changes
      }
      list(items = items, snaps = snaps)
    }
  )
}

# The options of a chunk as code, for those that are worked out in R.
option_code <- function(options) {
  yaml <- regmatches(options$yaml.code, regexec("!(?:r|expr)\\s+(.+)$", options$yaml.code, perl = TRUE))
  c(sprintf("list(%s)", paste(options$params.src, collapse = "")),
    vapply(Filter(length, yaml), function(m) gsub("^[\"']|[\"']$", "", m[[2]]), ""))
}
