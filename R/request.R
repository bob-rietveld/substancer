substance_url <- function() {
  sub("/+$", "", Sys.getenv("SUBSTANCE_URL", "https://api.substance.page"))
}

request_to <- function(path) {
  user_agent(httr2::request(paste0(substance_url(), path)))
}

user_agent <- function(req) {
  version <- utils::packageVersion("substancer")
  httr2::req_timeout(httr2::req_user_agent(req, paste0("substancer/", version)), 120)
}

# Substance says what went wrong in a sentence: {"error": "..."}.
perform <- function(req) {
  req <- httr2::req_error(req, body = function(resp) {
    body <- tryCatch(httr2::resp_body_json(resp), error = function(e) NULL)
    if (is.character(body$error)) body$error
  })
  tryCatch(
    httr2::req_perform(req),
    httr2_failure = function(e) {
      cli::cli_abort("Can't reach Substance. Check your internet connection.", parent = e, call = NULL)
    }
  )
}

# Posts JSON as the person who signed in, and returns the answer.
post <- function(path, body, token) {
  json <- jsonlite::toJSON(body, auto_unbox = TRUE, null = "null")
  if (nchar(json, "bytes") > MAX_REQUEST) {
    size <- round(nchar(json, "bytes") / 1e6)
    cli::cli_abort(c(
      "This is too much for one document: {size} MB, and Substance takes {MAX_REQUEST / 1e6} MB.",
      "i" = "Plots with very many points are usually the cause."
    ), call = NULL)
  }
  send_with <- function(token) {
    req <- httr2::req_auth_bearer_token(request_to(path), token)
    req <- httr2::req_body_raw(req, json, type = "application/json")
    perform(req)
  }
  resp <- tryCatch(send_with(token), httr2_http_401 = function(e) {
    if (nzchar(Sys.getenv("SUBSTANCE_API_KEY"))) {
      cli::cli_abort("Substance doesn't accept the key in {.envvar SUBSTANCE_API_KEY}.", call = NULL)
    }
    # The access was taken away or ran out early: try once with a new token.
    fresh <- current_token(force = TRUE)
    if (is.null(fresh) || identical(fresh, token)) {
      cli::cli_abort(c(
        "Substance doesn't accept your sign-in any more.",
        "i" = "Run {.run substancer::sign_in()} to sign in again."
      ), call = NULL)
    }
    send_with(fresh)
  })
  httr2::resp_body_json(resp)
}

# Substance takes 20 MiB at a time.
MAX_REQUEST <- 20e6
