# Shared request plumbing: every API call goes through .request()

.user_agent <- function() {
  paste0("cramerdb-r/", utils::packageVersion("cramerdb"))
}

# Base request: Accept JSON, user agent, headers (auth already merged by caller),
# and retries on transient failures (HTTP 429/503). POST is never retried so a
# create can't be duplicated; GET/OPTIONS/PATCH are idempotent and safe to retry.
.request <- function(url, headers = list(), method = NULL) {
  req <- httr2::request(url)
  req <- httr2::req_user_agent(req, .user_agent())
  req <- httr2::req_headers(req, Accept = "application/json")
  if (length(headers) > 0) {
    req <- do.call(httr2::req_headers, c(list(req), headers))
  }
  if (!is.null(method)) {
    req <- httr2::req_method(req, method)
  }
  if (!identical(method, "POST")) {
    req <- httr2::req_retry(req, max_tries = getOption("cramerdb.max_tries", 3L))
  }
  req
}

# GET url and parse the JSON body; errors on HTTP failure
.get_json <- function(url, headers = list(), query = list()) {
  req <- .request(url, headers)
  if (length(query) > 0) {
    req <- do.call(httr2::req_url_query, c(list(req), query))
  }
  res <- httr2::req_perform(req)
  httr2::resp_body_json(res, simplifyVector = FALSE)
}

# Collapse vector values to CSV for Django __in lookups; leave scalars alone
.prepare_query <- function(query) {
  lapply(query, function(v) {
    if (length(v) > 1) paste(v, collapse = ",") else v
  })
}

.has_query_param <- function(url, name) {
  patt <- paste0("(?i)([?&])", name, "(=|&|$)")
  grepl(patt, url, perl = TRUE)
}

# Write request (POST/PATCH) with a JSON body. HTTP errors are not thrown so
# that a batch can classify each response itself (see .classify_response()).
.write_request <- function(method, url, body, headers) {
  req <- .request(url, headers, method = method)
  # jsonlite: NAs -> null; scalar lists -> unboxed
  req <- httr2::req_body_json(req, data = body, auto_unbox = TRUE, digits = NA, null = "null")
  httr2::req_error(req, is_error = function(resp) FALSE)
}

# Turn a response (or a transport error) into list(status = "ok" | "not_found" | "error", message)
.classify_response <- function(res) {
  if (inherits(res, "error")) {
    return(list(status = "error", message = conditionMessage(res)))
  }
  status <- httr2::resp_status(res)
  if (status >= 200 && status < 300) return(list(status = "ok"))
  if (status == 404) return(list(status = "not_found", message = "HTTP 404 Not Found"))

  err_body <- tryCatch(
    httr2::resp_body_json(res, simplifyVector = TRUE),
    error = function(e) tryCatch(httr2::resp_body_string(res), error = function(e) "")
  )
  err_msg <- if (is.list(err_body)) {
    paste(names(err_body), unlist(err_body), sep = ": ", collapse = "\n  ")
  } else {
    as.character(err_body)
  }
  list(status = "error",
       message = sprintf("HTTP %d %s\n  %s", status, httr2::resp_status_desc(res), err_msg))
}

# Perform write requests concurrently; returns one .classify_response() per request
.perform_writes <- function(reqs) {
  if (length(reqs) == 0) return(list())
  res <- httr2::req_perform_parallel(
    reqs,
    on_error   = "continue",
    progress   = FALSE,
    max_active = getOption("cramerdb.max_active", 8L)
  )
  lapply(res, .classify_response)
}
