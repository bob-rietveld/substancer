read_text <- function(path) {
  bytes <- readBin(path, "raw", file.size(path))
  text <- if (any(bytes == 0)) NA_character_ else rawToChar(bytes)
  Encoding(text) <- "UTF-8"
  if (is.na(text) || !validUTF8(text)) {
    cli::cli_abort("{.file {path}} isn't a text file in UTF-8.", call = NULL)
  }
  text
}

# The other files a document uses: texts and images by the path it writes.
# Substance reads the document, so it says which they are; an included file can
# name more.
used_files <- function(file, source, token) {
  texts <- character()
  missing <- character()
  for (depth in 1:6) {
    asked <- post("/r/files", list(
      fileName = basename(file),
      source = source,
      texts = as_pairs(texts)
    ), token)
    wanted <- setdiff(unlist(asked$texts), missing)
    if (!length(wanted)) break
    for (path in wanted) {
      place <- place_of(path, file, c(source, texts))
      if (is.null(place)) missing <- c(missing, path) else texts[[path]] <- read_text(place)
    }
  }
  images <- character()
  for (path in unlist(asked$images)) {
    place <- place_of(path, file, c(source, texts))
    if (is.null(place) || is.null(image_type(place))) missing <- c(missing, path)
    else images[[path]] <- place
  }
  controls <- lapply(asked$controls, function(control) {
    control$values <- unlist(control$values)
    control
  })
  list(texts = texts, images = images, missing = unique(missing), controls = controls, shows_code = asked$showsCode)
}

# Where a file is, or NULL. Only for a path that the document itself writes, so
# that no answer from the internet can ask for another file.
place_of <- function(path, file, written) {
  if (grepl("^[a-z][a-z0-9+.-]+://", path, ignore.case = TRUE)) return(NULL)
  if (!any(vapply(written, grepl, NA, pattern = path, fixed = TRUE))) return(NULL)
  for (name in unique(c(path, utils::URLdecode(path)))) {
    place <- if (startsWith(name, "/")) {
      file.path(project_dir(dirname(file)), sub("^/+", "", name))
    } else {
      file.path(dirname(file), name)
    }
    if (file.exists(place) && !dir.exists(place)) return(normalizePath(place))
  }
  NULL
}

# The folder with _quarto.yml, or else the document's own.
project_dir <- function(dir) {
  at <- dir
  repeat {
    if (any(file.exists(file.path(at, c("_quarto.yml", "_quarto.yaml"))))) return(at)
    if (dirname(at) == at) return(dir)
    at <- dirname(at)
  }
}

IMAGE_TYPES <- c(
  png = "image/png", jpg = "image/jpeg", jpeg = "image/jpeg",
  gif = "image/gif", webp = "image/webp", svg = "image/svg+xml"
)

# A chart or widget that new_results() wrote.
WIDGET_FILE <- ".widget.json"
WIDGET_TYPE <- "application/vnd.substance.widget+json"

image_type <- function(path) {
  type <- IMAGE_TYPES[tolower(tools::file_ext(path))]
  if (is.na(type)) NULL else type[[1]]
}

as_pairs <- function(x) unname(Map(function(name, value) list(name, value), names(x), x))

# --- The document's text --------------------------------------------------------

FRONT_MATTER <- "(?s)^\\s*---[ \\t]*\\n(.*?)\\n(---|\\.\\.\\.)[ \\t]*(\\n|$)"

normal_lines <- function(text) gsub("\r\n?", "\n", sub("^\ufeff", "", text))

# `{{< include part.qmd >}}` as Quarto and Substance read it.
expand_includes <- function(source, texts, depth = 0) {
  lines <- strsplit(normal_lines(source), "\n", fixed = TRUE)[[1]]
  pattern <- "^[ \t]*\\{\\{<\\s*include\\s+[\"']?(.+?)[\"']?\\s*>\\}\\}[ \t]*$"
  for (i in grep(pattern, lines, perl = TRUE)) {
    path <- sub(pattern, "\\1", lines[[i]], perl = TRUE)
    if (depth < 5 && path %in% names(texts)) {
      part <- sub(FRONT_MATTER, "", normal_lines(texts[[path]]), perl = TRUE)
      lines[[i]] <- expand_includes(part, texts, depth + 1)
    }
  }
  paste(lines, collapse = "\n")
}

has_r <- function(source) {
  grepl("(^|\n)[ \t>]*(```+|~~~+)[ \t]*\\{[rR][^a-zA-Z]", source) || grepl("`(r|\\{r\\})[ #]", source)
}

# The settings at the top, with R's `!r` and `!expr` values worked out.
front_matter <- function(source) {
  match <- regmatches(source, regexec(FRONT_MATTER, source, perl = TRUE))[[1]]
  if (!length(match)) return(list())
  value <- function(x) eval(parse(text = x), globalenv())
  # As in Quarto, only true and false are logical: `n` and `yes` are words.
  logical <- function(x) if (tolower(x) %in% c("true", "false")) tolower(x) == "true" else x
  meta <- tryCatch(
    yaml::yaml.load(match[[2]], handlers = list(
      r = value, expr = value, "bool#yes" = logical, "bool#no" = logical
    )),
    error = function(e) NULL
  )
  if (is.list(meta)) meta else list()
}
