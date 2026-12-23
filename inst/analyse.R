# Made by data-raw/tables.mjs from Substance's src/lib/pipeline/rHelpers.ts. Don't edit.
local({
  env <- if ("substance" %in% search()) as.environment("substance") else attach(NULL, name = "substance")
  p <- new.env()

  scalar <- function(x) structure(x, class = "substance_scalar")
  jstr <- function(x) {
    x <- enc2utf8(as.character(x))
    x <- gsub("\\", "\\\\", x, fixed = TRUE)
    x <- gsub("\"", "\\\"", x, fixed = TRUE)
    x <- gsub("\n", "\\n", x, fixed = TRUE)
    x <- gsub("\r", "\\r", x, fixed = TRUE)
    x <- gsub("\t", "\\t", x, fixed = TRUE)
    x <- gsub("[[:cntrl:]]", " ", x)
    paste0("\"", x, "\"")
  }
  json <- function(x) {
    if (is.null(x)) return("null")
    if (inherits(x, "substance_scalar")) {
      if (is.logical(x)) return(if (isTRUE(unclass(x))) "true" else "false")
      if (is.numeric(x)) return(format(unclass(x), scientific = FALSE, digits = 15))
      return(jstr(unclass(x)))
    }
    if (is.list(x)) {
      if (length(x) == 0) return(if (is.null(names(x))) "[]" else "{}")
      parts <- vapply(x, json, "")
      if (!is.null(names(x))) return(paste0("{", paste0(jstr(names(x)), ":", parts, collapse = ","), "}"))
      return(paste0("[", paste(parts, collapse = ","), "]"))
    }
    if (length(x) == 0) return("[]")
    if (is.logical(x)) return(paste0("[", paste(ifelse(x, "true", "false"), collapse = ","), "]"))
    if (is.numeric(x)) return(paste0("[", paste(format(x, scientific = FALSE, digits = 15), collapse = ","), "]"))
    paste0("[", paste(jstr(x), collapse = ","), "]")
  }
  p$json <- json

  dynamic_fns <- c("assign", "delayedAssign", "get", "get0", "mget", "exists", "eval", "evalq",
    "load", "source", "sys.source", "rm", "remove", "attach", "list2env")
  skip_fns <- c("quote", "bquote", "expression", "~", "::", ":::", "requireNamespace",
    "loadNamespace", "substitute", "alist")
  scope_fns <- c("local", "with", "within")
  is_missing <- function(x) identical(x, quote(expr = ))

  new_scope <- function(root, bound = character()) {
    s <- new.env()
    s$reads <- character()
    s$bound <- bound
    s$root <- if (is.null(root)) s else root
    s
  }
  read <- function(st, n) {
    if (nzchar(n) && !(n %in% st$bound)) st$reads <- c(st$reads, n)
  }
  # Walks one expression. global: assignments here bind global variables
  # (top level of the block, or the arguments of ordinary calls, which R
  # evaluates in the calling environment).
  walk <- function(e, st, global) {
    if (is.name(e)) { read(st, as.character(e)); return(invisible()) }
    if (!is.call(e)) return(invisible())
    fn <- e[[1]]
    f <- if (is.name(fn)) as.character(fn) else if (is.character(fn) && length(fn) == 1) fn else ""
    if (!nzchar(f)) walk(fn, st, global)
    n_args <- length(e) - 1
    walk_args <- function(from, target = st, g = global) {
      if (n_args < from) return(invisible())
      for (i in from:n_args) {
        if (is_missing(e[[i + 1]])) next
        walk(e[[i + 1]], target, g)
      }
    }
    if (f %in% c("<-", "=", "<<-") && length(e) == 3) {
      walk(e[[3]], st, global)
      lhs <- e[[2]]
      repl <- FALSE
      while (is.call(lhs)) {
        h <- lhs[[1]]
        hn <- if (is.name(h)) as.character(h) else ""
        if (!(hn %in% c("$", "@")) && length(lhs) > 2) {
          for (i in 3:length(lhs)) if (!is_missing(lhs[[i]])) walk(lhs[[i]], st, global)
        }
        repl <- TRUE
        lhs <- lhs[[2]]
      }
      name <- if (is.name(lhs)) as.character(lhs) else if (is.character(lhs) && length(lhs) == 1) lhs else NA_character_
      if (!is.na(name) && nzchar(name)) {
        if (repl) read(st, name)
        if (f == "<<-") {
          st$root$writes <- c(st$root$writes, name)
        } else {
          st$bound <- c(st$bound, name)
          if (global) st$root$writes <- c(st$root$writes, name)
        }
      }
      return(invisible())
    }
    if (f == "function") {
      formals <- e[[2]]
      fs <- new_scope(st$root, names(formals))
      for (i in seq_along(formals)) if (!is_missing(formals[[i]])) walk(formals[[i]], fs, FALSE)
      walk(e[[3]], fs, FALSE)
      for (n in unique(fs$reads)) read(st, n)
      return(invisible())
    }
    if (f == "for" && length(e) == 4) {
      walk(e[[3]], st, global)
      if (is.name(e[[2]])) {
        v <- as.character(e[[2]])
        st$bound <- c(st$bound, v)
        if (global) st$root$writes <- c(st$root$writes, v)
      }
      walk(e[[4]], st, global)
      return(invisible())
    }
    if (f %in% skip_fns) return(invisible())
    if (f %in% c("$", "@")) { walk(e[[2]], st, global); return(invisible()) }
    if (f %in% c("library", "require")) {
      if (n_args >= 1) {
        a <- e[[2]]
        only <- isTRUE(as.list(e)$character.only)
        if (!only && (is.name(a) || (is.character(a) && length(a) == 1))) {
          st$root$libs <- c(st$root$libs, as.character(a))
        } else {
          st$root$dynamic <- c(st$root$dynamic, f)
          walk_args(1)
        }
      }
      return(invisible())
    }
    if (f == "dataset" && n_args >= 1 && is.character(e[[2]]) && length(e[[2]]) == 1) {
      st$root$data <- c(st$root$data, e[[2]])
      return(invisible())
    }
    if (f %in% dynamic_fns) {
      st$root$dynamic <- c(st$root$dynamic, f)
      if (f %in% c("assign", "delayedAssign") && n_args >= 1 && is.character(e[[2]]) && length(e[[2]]) == 1) {
        if (global) st$root$writes <- c(st$root$writes, e[[2]])
        st$bound <- c(st$bound, e[[2]])
        walk_args(2)
        return(invisible())
      }
    }
    if (f %in% scope_fns) {
      read(st, f)
      cs <- new_scope(st$root, st$bound)
      walk_args(1, cs, FALSE)
      for (n in unique(cs$reads)) read(st, n)
      return(invisible())
    }
    if (nzchar(f)) read(st, f)
    walk_args(1)
  }

  analyse_one <- function(code) {
    exprs <- tryCatch(parse(text = code, keep.source = FALSE), error = function(e) e)
    if (inherits(exprs, "error")) {
      return(list(error = scalar(conditionMessage(exprs)), normalized = scalar(code),
        reads = character(), writes = character(), dynamic = character(),
        libraries = character(), datasets = character()))
    }
    st <- new_scope(NULL)
    st$writes <- character(); st$dynamic <- character(); st$libs <- character(); st$data <- character()
    for (i in seq_along(exprs)) walk(exprs[[i]], st, TRUE)
    normalized <- paste(vapply(seq_along(exprs), function(i)
      paste(deparse(exprs[[i]], width.cutoff = 500L), collapse = "\n"), ""), collapse = "\n")
    list(reads = unique(st$reads), writes = unique(st$writes), dynamic = unique(st$dynamic),
      libraries = unique(st$libs), datasets = unique(st$data), normalized = scalar(normalized))
  }
  p$analyse <- function(codes) {
    out <- lapply(codes, function(code) tryCatch(analyse_one(code), error = function(e)
      list(error = scalar(conditionMessage(e)), normalized = scalar(code), reads = character(),
        writes = character(), dynamic = character(), libraries = character(), datasets = character())))
    names(out) <- names(codes)
    json(out)
  }

  p$snap <- new.env()
  p$snapshot <- function() {
    s <- new.env()
    g <- globalenv()
    for (n in ls(g)) assign(n, get(n, envir = g), envir = s)
    p$snap <- s
    invisible()
  }
  change_list <- function() {
    g <- globalenv()
    now <- ls(g)
    old <- ls(p$snap)
    same <- vapply(now, function(n) exists(n, envir = p$snap, inherits = FALSE) &&
      identical(get(n, envir = g), get(n, envir = p$snap)), NA)
    list(changed = now[!same], removed = setdiff(old, now), all = now)
  }
  p$changes <- function() json(change_list())

  lazy_classes <- c("duckplyr_df", "tbl_lazy", "tbl_sql", "DBIConnection", "DBIResult",
    "duckdb_connection", "duckdb_relation", "duckdb_driver")
  p$dump <- function(names, dir) {
    dir.create(dir, showWarnings = FALSE, recursive = TRUE)
    out <- list()
    g <- globalenv()
    for (i in seq_along(names)) {
      n <- names[[i]]
      if (!exists(n, envir = g, inherits = FALSE)) {
        out[[i]] <- list(name = scalar(n), missing = scalar(TRUE))
        next
      }
      x <- get(n, envir = g)
      if (inherits(x, lazy_classes)) {
        out[[i]] <- list(name = scalar(n), lazy = scalar(TRUE))
        next
      }
      path <- file.path(dir, paste0("o", i, ".bin"))
      ext <- FALSE
      con <- file(path, "wb")
      err <- tryCatch({
        serialize(x, con, refhook = function(r) {
          if (typeof(r) %in% c("externalptr", "weakref")) ext <<- TRUE
          NULL
        })
        NULL
      }, error = function(e) conditionMessage(e))
      close(con)
      if (!is.null(err)) {
        out[[i]] <- list(name = scalar(n), lazy = scalar(TRUE), error = scalar(err))
        next
      }
      out[[i]] <- list(name = scalar(n), path = scalar(path), bytes = scalar(file.size(path)),
        external = scalar(ext))
    }
    json(out)
  }
  p$columns <- function(name, of) {
    for (n in of) {
      x <- tryCatch(get0(n, envir = globalenv()), error = function(e) NULL)
      if (is.data.frame(x) && name %in% names(x)) return(n)
    }
    ""
  }
  # Right after a block ran, in the same turn: what it changed, and those
  # values (and the ones it should write) dumped to files in dir.
  p$after_run <- function(writes, dir) {
    ch <- change_list()
    names <- unique(c(intersect(writes, ch$all), ch$changed))
    paste0('{"changes":', json(ch), ',"dump":', if (length(names)) p$dump(names, dir) else "[]", '}')
  }
  p$compress <- function(from, to) {
    writeBin(memCompress(readBin(from, "raw", file.size(from)), "zstd"), to)
    file.size(to)
  }
  p$restore <- function(name, path) {
    assign(name, unserialize(memDecompress(readBin(path, "raw", file.size(path)), "zstd")),
      envir = globalenv())
    unlink(path)
    invisible()
  }
  p$versions <- function(pkgs) {
    out <- lapply(pkgs, function(n) scalar(tryCatch(as.character(utils::packageVersion(n)),
      error = function(e) "")))
    names(out) <- pkgs
    json(out)
  }
  p$attach <- function(pkgs) {
    for (n in pkgs) {
      if (n %in% .packages()) next
      # do.call passes the name as a string: webR's library() shim (which
      # installs missing packages) ignores character.only and would look
      # for a package called "n".
      tryCatch(suppressPackageStartupMessages(do.call(library, list(n, character.only = TRUE))),
        error = function(e) NULL)
    }
    invisible()
  }
  env$.substance_pipeline <- p
  invisible()
})
