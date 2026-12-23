#' Sign in to Substance
#'
#' Opens Substance in your browser, where you allow this computer to write and
#' publish documents as you. Nothing is published unless you ask for it. You stay signed in until you call `sign_out()` or haven't
#' used it for 30 days. `send()` calls it for you when it is needed.
#'
#' Where no browser can come back to R, as on RStudio Server or Posit Workbench,
#' you get a code to confirm in the browser instead. That sign-in lasts an hour.
#'
#' For scripts that run without you, make an API key in Substance under
#' Settings, Agents, and set it as the environment variable
#' `SUBSTANCE_API_KEY`. It is used instead of signing in. A key can only publish
#' when you let agents publish, under Settings, Agents.
#'
#' @param method `"browser"`, or `"code"` to confirm a code instead. Chosen for
#'   you when left out.
#' @return Nothing, invisibly.
#' @export
#' @examples
#' \dontrun{
#' sign_in()
#' }
sign_in <- function(method = NULL) {
  method <- match.arg(
    if (is.null(method)) default_method() else method,
    c("browser", "code")
  )
  server <- sign_in_server()
  token <- if (method == "browser") sign_in_browser(server) else sign_in_code(server)
  save_session(token)
  cli::cli_inform(c("v" = "Signed in to Substance."))
  invisible()
}

#' @rdname sign_in
#' @export
sign_out <- function() {
  session <- read_session()
  if (is.null(session)) {
    cli::cli_inform("You weren't signed in to Substance.")
    return(invisible())
  }
  unlink(session_file())
  # Also ends it in Substance; without a connection it ends by itself.
  try(silent = TRUE, {
    req <- httr2::request(sign_in_server()$revocation_endpoint)
    req <- httr2::req_body_form(
      req,
      token = if (is.null(session$refresh_token)) session$access_token else session$refresh_token,
      client_id = session$client_id
    )
    httr2::req_perform(httr2::req_timeout(req, 10))
  })
  cli::cli_inform(c("v" = "Signed out of Substance."))
  invisible()
}

SCOPES <- "documents:read documents:write publish"

default_method <- function() {
  remote <- Sys.getenv("RSTUDIO_PROGRAM_MODE") == "server" ||
    Sys.getenv("POSITRON_MODE") == "server"
  if (remote) "code" else "browser"
}

# --- Signing in ---------------------------------------------------------------

sign_in_server <- function() {
  resp <- perform(request_to("/.well-known/oauth-authorization-server"))
  httr2::resp_body_json(resp)
}

# What a token is for: Substance refuses tokens for another address.
resource <- function() list(resource = paste0(substance_url(), "/mcp"))

# Substance only sends people back to an address it knows, port and all, so
# each sign-in registers itself with the port it listens on.
sign_in_browser <- function(server) {
  back <- sprintf("http://localhost:%d/", httpuv::randomPort())
  client <- register(server, back)
  cli::cli_inform("Allow access to Substance in your browser. Press Esc or Ctrl+C to stop waiting.")
  token <- httr2::oauth_flow_auth_code(
    client,
    auth_url = server$authorization_endpoint,
    scope = SCOPES,
    pkce = TRUE,
    auth_params = resource(),
    token_params = resource(),
    redirect_uri = back
  )
  as_session(token, client)
}

sign_in_code <- function(server) {
  # Codes need no address to come back to, but registering asks for one.
  client <- register(server, "http://localhost/")
  token <- httr2::oauth_flow_device(
    client,
    auth_url = server$device_authorization_endpoint,
    scope = SCOPES,
    auth_params = resource(),
    token_params = resource()
  )
  as_session(token, client)
}

register <- function(server, redirect_uri) {
  req <- httr2::request(server$registration_endpoint)
  req <- httr2::req_body_json(req, list(
    client_name = "R (substancer)",
    redirect_uris = list(redirect_uri),
    grant_types = list("authorization_code", "refresh_token"),
    response_types = list("code"),
    token_endpoint_auth_method = "none"
  ))
  made <- httr2::resp_body_json(perform(user_agent(req)))
  client_for(made$client_id, server)
}

client_for <- function(id, server) {
  httr2::oauth_client(id = id, token_url = server$token_endpoint, name = "substancer")
}

# --- Staying signed in --------------------------------------------------------

as_session <- function(token, client) {
  session <- list(
    url = substance_url(),
    client_id = client$id,
    access_token = token$access_token,
    refresh_token = token$refresh_token,
    expires_at = as.numeric(token$expires_at)
  )
  Filter(Negate(is.null), session)
}

session_file <- function() {
  dir <- Sys.getenv("SUBSTANCER_HOME", tools::R_user_dir("substancer", "config"))
  file.path(dir, "session.json")
}

save_session <- function(session) {
  file <- session_file()
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE, mode = "0700")
  # Only this user may read it, from the moment it is there.
  old <- Sys.umask("077")
  on.exit(Sys.umask(old))
  new <- tempfile(tmpdir = dirname(file))
  writeLines(jsonlite::toJSON(session, auto_unbox = TRUE, digits = NA), new)
  file.rename(new, file)
}

read_session <- function() {
  file <- session_file()
  if (!file.exists(file)) return(NULL)
  session <- tryCatch(jsonlite::fromJSON(file), error = function(e) NULL)
  # Signed in to another Substance.
  if (!identical(session$url, substance_url())) return(NULL)
  session
}

# A token that still works, or NULL. Renews it when it has run out.
current_token <- function(force = FALSE) {
  key <- Sys.getenv("SUBSTANCE_API_KEY")
  if (nzchar(key)) return(key)
  session <- read_session()
  if (is.null(session)) return(NULL)
  if (!force && session$expires_at > as.numeric(Sys.time()) + 60) return(session$access_token)
  if (is.null(session$refresh_token)) return(NULL)
  server <- sign_in_server()
  client <- client_for(session$client_id, server)
  token <- tryCatch(
    # It warns that the next refresh token is another one, which is kept below.
    suppressWarnings(
      httr2::oauth_flow_refresh(client, session$refresh_token, token_params = resource())
    ),
    httr2_oauth = function(e) NULL
  )
  if (is.null(token)) return(NULL)
  save_session(as_session(token, client))
  token$access_token
}

# A token, after signing in if need be.
require_token <- function() {
  token <- current_token()
  if (!is.null(token)) return(token)
  if (!interactive()) {
    cli::cli_abort(c(
      "You aren't signed in to Substance.",
      "i" = "Run {.run substancer::sign_in()}, or set {.envvar SUBSTANCE_API_KEY}."
    ), call = NULL)
  }
  sign_in()
  current_token()
}
