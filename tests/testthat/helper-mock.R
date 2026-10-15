# Test helpers: an isolated session (no real token, quiet output) and a tiny
# fake API built on httr2's mocking.

local_clean_env <- function(env = parent.frame()) {
  withr::local_options(cramerdb.token = NULL, cramerdb.verbose = FALSE,
                       cramerdb.base_url = "https://api.test/rest/", .local_envir = env)
  withr::local_envvar(CRAMERDB_TOKEN = NA, .local_envir = env)
  testthat::local_mocked_bindings(.has_keyring = function() FALSE, .env = env)
}

json_resp <- function(body, status = 200L) {
  httr2::response(
    status_code = status,
    headers = list(`Content-Type` = "application/json"),
    body = charToRaw(as.character(jsonlite::toJSON(body, auto_unbox = TRUE, null = "null", digits = NA)))
  )
}

req_method_of <- function(req) {
  req$method %||% (if (!is.null(req$body)) "POST" else "GET")
}

# Install `handler(req)` as the mock and record every request it sees.
# Returns an environment whose $calls holds list(method, url, body, headers).
local_api <- function(handler, env = parent.frame()) {
  log <- new.env()
  log$calls <- list()
  httr2::local_mocked_responses(function(req) {
    log$calls[[length(log$calls) + 1]] <- list(
      method  = req_method_of(req),
      url     = req$url,
      body    = req$body$data,
      headers = httr2::req_get_headers(req, redacted = "reveal")
    )
    handler(req)
  }, env = env)
  log
}
