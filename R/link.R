# Which document a file goes with, in `_substance.yml` next to it. People can keep
# that file in git: the address of a document lets nobody in.

LINKS <- "_substance.yml"
DEFAULT_SERVER <- "https://api.substance.page"

links_file <- function(file) file.path(dirname(file), LINKS)

read_links <- function(file) {
  path <- links_file(file)
  if (!file.exists(path)) return(list())
  links <- tryCatch(yaml::read_yaml(path), error = function(e) {
    cli::cli_abort("Can't read {.file {path}}: it isn't valid YAML.", parent = e, call = NULL)
  })
  if (is.list(links)) links else list()
}

# The id of the document that a file was sent to, or NULL.
linked_document <- function(file) {
  link <- read_links(file)[[basename(file)]]
  server <- if (is.null(link$server)) DEFAULT_SERVER else link$server
  if (identical(server, substance_url())) link$document
}

save_link <- function(file, made) {
  links <- read_links(file)
  link <- list(document = made$documentId, url = made$url)
  if (substance_url() != DEFAULT_SERVER) link$server <- substance_url()
  if (identical(links[[basename(file)]], link)) return(invisible())
  links[[basename(file)]] <- link
  text <- c(
    "# The documents on Substance that these files go with. substancer::send() updates them.",
    strsplit(yaml::as.yaml(links), "\n", fixed = TRUE)[[1]]
  )
  tryCatch(
    write_utf8(text, links_file(file)),
    error = function(e) {
      cli::cli_warn(c(
        "Couldn't write {.file {LINKS}} next to the file.",
        "i" = "The next {.fn send} will make another document."
      ), call = NULL)
    },
    warning = function(e) NULL
  )
  invisible()
}

write_utf8 <- function(text, path) {
  con <- file(path, "wb")
  on.exit(close(con))
  writeLines(enc2utf8(text), con, sep = "\n", useBytes = TRUE)
}

# Where a file is on GitHub, or NULL: a document that was imported from there gets
# the results.
repository_of <- function(file) {
  git <- function(...) {
    out <- tryCatch(
      suppressWarnings(system2("git", c("-C", shQuote(dirname(file)), ...), stdout = TRUE, stderr = FALSE)),
      error = function(e) character()
    )
    if (length(out) && is.null(attr(out, "status"))) enc2utf8(out[[1]]) else NULL
  }
  name <- github_name(git("remote", "get-url", "origin"))
  if (is.null(name)) return(NULL)
  c(name, path = paste0(git("rev-parse", "--show-prefix"), basename(file)))
}

github_name <- function(url) {
  if (is.null(url)) return(NULL)
  match <- regmatches(url, regexec("github\\.com[:/]+([^/]+)/([^/]+?)(\\.git)?/?$", url, perl = TRUE))[[1]]
  if (length(match)) list(owner = match[[2]], repo = match[[3]])
}
