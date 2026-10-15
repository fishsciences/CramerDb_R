#' @title List available API endpoints
#' @description
#' Navigate the CramerDB API tree structure by listing available endpoints.
#' Use `whoami()` to check authentication status.
#'
#' @param path Character. Optional API path segment (e.g., "seine", "biology").
#'   If NULL or missing, lists the root API endpoints.
#' @param base_url Character. Base API URL (default: `getOption("cramerdb.base_url")`,
#'   falling back to "https://api.cramerdb.com/rest/").
#' @param headers Named list of HTTP headers (e.g., list(Authorization = "Token xxx"))
#' @return Invisibly returns the parsed JSON response; prints formatted output
#' @export
#' @examples
#' \dontrun{
#' # List top-level endpoints
#' endpoints()
#'
#' # List endpoints for a specific section
#' endpoints("seine")
#' endpoints("biology")
#' }
endpoints <- function(path = NULL, base_url = .base_url(), headers = list()) {
  headers <- .auth_headers(headers)
  url     <- .build_endpoint_url(base_url, path)

  tryCatch({
    body <- .get_json(url, headers)

    # Root endpoints have "endpoints" key, sub-endpoints are flat objects
    endpoints <- body[["endpoints"]] %||% body[!names(body) %in% c("authenticated", "user")]

    if (is.list(endpoints) && length(endpoints) > 0) {
      .cat_header(sprintf("Available endpoints at %s", url))
      for (name in sort(names(endpoints))) {
        cat(sprintf("  %-20s", name), endpoints[[name]], "\n", sep = "")
      }
    } else {
      message("Warning: ", sprintf("No endpoints available at %s", url))
    }

    cat("\n")
    invisible(body)

  }, error = function(e) {
    .report_error(sprintf("Error fetching %s", url), e)
    invisible(NULL)
  })
}

#' @title Browse API endpoints
#' @description Alias of [endpoints()] with `base_url` first, kept for
#'   backwards compatibility.
#' @inheritParams endpoints
#' @return Invisibly returns the parsed JSON response; prints formatted output
#' @export
#' @examples
#' \dontrun{
#' browse_endpoints(path = "seine")
#' }
browse_endpoints <- function(base_url = .base_url(), path = NULL) {
  endpoints(path = path, base_url = base_url)
}

#' @title Check authentication status
#' @description
#' Check if you are authenticated with the CramerDB API and see which user
#' you are logged in as.
#'
#' @inheritParams endpoints
#' @return Invisibly returns the parsed JSON response; prints formatted output
#' @export
#' @examples
#' \dontrun{
#' set_token("your_token_here")
#' whoami()
#' }
whoami <- function(base_url = .base_url(), headers = list()) {
  headers <- .auth_headers(headers)

  tryCatch({
    body <- .get_json(base_url, headers)

    .cat_header("CramerDB Authentication Status")
    cat("\n")

    if (!is.null(body[["authenticated"]])) {
      if (isTRUE(body[["authenticated"]])) {
        cat("Authenticated: YES\n")
        if (!is.null(body[["user"]])) {
          cat("User:", body[["user"]], "\n")
        }
      } else {
        cat("Authenticated: NO\n\n")
        message("Warning: Not authenticated")
        cat("  To authenticate, use: set_token('your_token_here')\n")
      }
    } else {
      message("Error: Unable to determine authentication status")
    }

    cat("\n")
    invisible(body)

  }, error = function(e) {
    .report_error("Error checking authentication", e)
    invisible(NULL)
  })
}

#' Test connection to CramerDB API
#'
#' Verifies that the API is reachable and your authentication is working.
#' Provides a quick health check before running data operations.
#'
#' @inheritParams endpoints
#' @return Invisibly returns TRUE if connection successful, FALSE otherwise
#' @export
#' @examples
#' \dontrun{
#' test_connection()
#' }
test_connection <- function(base_url = .base_url()) {
  .cat_header("Testing CramerDB Connection")
  cat("\n")

  token <- get_token(error_if_missing = FALSE)
  headers <- if (is.null(token)) list() else list(Authorization = paste("Token", token))

  cat("  Checking network connectivity...\r")
  utils::flush.console()

  body <- tryCatch({
    req <- httr2::req_timeout(.request(base_url, headers), 5)
    httr2::resp_body_json(httr2::req_perform(req), simplifyVector = FALSE)
  }, error = function(e) e)

  if (inherits(body, "error")) {
    .report_error("Error: Cannot reach API server", body)
    return(invisible(FALSE))
  }
  cat("  Checking network connectivity... ", .tick, " OK\n", sep = "")

  if (is.null(token)) {
    message("Warning: No API token configured")
    cat("  Run: set_token('your_token_here')\n")
    return(invisible(FALSE))
  }

  if (!isTRUE(body[["authenticated"]])) {
    message("Error: Authentication failed")
    cat("  Token may be invalid or expired\n")
    return(invisible(FALSE))
  }

  cat("  Verifying authentication...     ", .tick, " Authenticated\n", sep = "")
  if (!is.null(body[["user"]])) {
    cat("  User:", body[["user"]], "\n")
  }
  cat("\n", .tick, " Connection test passed!\n", sep = "")
  invisible(TRUE)
}

#' @title List field names at an API endpoint
#' @description
#' Returns a character vector of field names available at the given endpoint.
#' First attempts an OPTIONS request to read the DRF schema; falls back to
#' fetching one record and reading its keys.
#'
#' @param path Character. Endpoint path (e.g., "seine/event/").
#' @inheritParams endpoints
#' @return A character vector of field names (visible), or NULL on failure.
#' @export
#' @examples
#' \dontrun{
#' fields("seine/event/")
#' }
fields <- function(path, base_url = .base_url(), headers = list()) {
  headers <- .auth_headers(headers)
  url     <- .build_endpoint_url(base_url, path)

  tryCatch({
    # Step 1: OPTIONS request - DRF returns schema in actions.POST / PUT / PATCH
    field_info <- .options_field_info(url, headers)

    if (length(field_info) > 0) {
      .cat_header(sprintf("Fields at %s", url))
      for (nm in names(field_info)) {
        fi      <- field_info[[nm]]
        type    <- fi[["type"]] %||% "unknown"
        req_fld <- if (isTRUE(fi[["required"]])) " (required)" else ""
        chc_fld <- if (!is.null(fi[["choices"]])) " [choices]" else ""
        cat(sprintf("  %-25s %s\n", nm, paste0(type, req_fld, chc_fld)))
      }
      cat("\n")
      return(names(field_info))
    }

    # Step 2: Fallback - fetch one record
    body    <- .get_json(url, headers, query = list(page_size = 1, labels = "1"))
    results <- body[["results"]]
    if (length(results) > 0) {
      nms <- names(results[[1]])
      .cat_header(sprintf("Fields at %s", url))
      cat(sprintf("  %s\n", nms), sep = "")
      cat("\n")
      return(nms)
    }

    message("Warning: ", sprintf("No fields found at %s", url))
    invisible(NULL)

  }, error = function(e) {
    .report_error(sprintf("Error fetching fields from %s", url), e)
    invisible(NULL)
  })
}

#' @title List coded values for choice fields at an API endpoint
#' @description
#' Many fields store a numeric code instead of text (e.g. `size_class = 3`).
#' `choices()` shows what each code means for every choice field at an
#' endpoint, read from the API's OPTIONS schema.
#'
#' @param path Character. Endpoint path (e.g., "macro/macroinvertebrates/").
#' @param field Character vector. Optional field name(s) to show; if NULL
#'   (default), all choice fields are shown.
#' @inheritParams endpoints
#' @return Invisibly, a tibble with columns `field`, `value`, and `label`
#'   (one row per option), or NULL on failure. Prints a formatted listing.
#' @export
#' @examples
#' \dontrun{
#' # All choice fields on an endpoint
#' choices("macro/macroinvertebrates/")
#'
#' # Just one field, saved as a lookup table
#' sizes <- choices("macro/macroinvertebrates/", field = "size_class")
#' }
choices <- function(path, field = NULL, base_url = .base_url(), headers = list()) {
  headers <- .auth_headers(headers)
  url     <- .build_endpoint_url(base_url, path)

  tryCatch({
    field_info <- .options_field_info(url, headers)

    if (length(field_info) == 0) {
      message("Warning: ", sprintf("No field metadata available at %s", url))
      cat("  The API only describes fields to accounts with write access to this endpoint.\n")
      return(invisible(NULL))
    }

    choice_info <- Filter(function(fi) !is.null(fi[["choices"]]), field_info)

    if (!is.null(field)) {
      missing <- setdiff(field, names(choice_info))
      if (length(missing) > 0) {
        message("Warning: ", sprintf("Not a choice field: %s", paste(missing, collapse = ", ")))
        if (length(choice_info) > 0) {
          cat("  Choice fields here: ", paste(names(choice_info), collapse = ", "), "\n", sep = "")
        }
      }
      choice_info <- choice_info[intersect(field, names(choice_info))]
    }

    if (length(choice_info) == 0) {
      if (is.null(field)) message(sprintf("No choice fields at %s", url))
      return(invisible(tibble::tibble(field = character(), value = character(),
                                      label = character())))
    }

    out <- Map(function(fi, nm) {
      opts <- fi[["choices"]]
      tibble::tibble(
        field = nm,
        value = vapply(opts, function(o) as.character(o[["value"]]), character(1)),
        label = vapply(opts, function(o) as.character(o[["display_name"]] %||% o[["value"]]),
                       character(1))
      )
    }, choice_info, names(choice_info))
    out <- do.call(vctrs::vec_rbind, unname(out))

    # Return integer codes when every value is a whole number
    num <- suppressWarnings(as.numeric(out$value))
    if (!anyNA(num) && all(num == round(num))) out$value <- as.integer(num)

    .cat_header(sprintf("Choices at %s", url))
    for (nm in unique(out$field)) {
      sub <- out[out$field == nm, ]
      cat(nm, "\n", sep = "")
      width <- max(nchar(as.character(sub$value)))
      cat(sprintf("  %-*s  %s\n", width, as.character(sub$value), sub$label), sep = "")
    }
    cat("\n")

    invisible(out)

  }, error = function(e) {
    .report_error(sprintf("Error fetching choices from %s", url), e)
    invisible(NULL)
  })
}

# OPTIONS request -> DRF field schema (actions.POST / PUT / PATCH), or NULL
.options_field_info <- function(url, headers = list()) {
  req <- .request(url, headers, method = "OPTIONS")
  req <- httr2::req_error(req, is_error = function(resp) FALSE)
  res <- httr2::req_perform(req)

  if (httr2::resp_status(res) != 200) return(NULL)
  actions <- httr2::resp_body_json(res, simplifyVector = FALSE)[["actions"]]
  if (length(actions) == 0) return(NULL)
  actions[["POST"]] %||% actions[["PUT"]] %||% actions[["PATCH"]] %||% actions[[1]]
}

# Print a headline message plus the underlying condition message
.report_error <- function(headline, e) {
  message(if (startsWith(headline, "Error")) headline else paste("Error:", headline))
  cat("  ", conditionMessage(e), "\n", sep = "")
}
