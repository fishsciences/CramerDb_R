# Helper Functions for Enhanced Functionality

#' Test connection to CramerDB API
#'
#' Verifies that the API is reachable and your authentication is working.
#' Provides a quick health check before running data operations.
#'
#' @param base_url Character. Base API URL (default: "https://api.cramerdb.com/rest/")
#' @return Invisibly returns TRUE if connection successful, FALSE otherwise
#' @export
#' @examples
#' \dontrun{
#' test_connection()
#' }
test_connection <- function(base_url = "https://api.cramerdb.com/rest/") {
  cat("Testing CramerDB Connection\n", strrep("-", 30), "\n\n", sep = "")

  # Check internet connectivity first
  tryCatch({
    req <- httr2::request(base_url)
    req <- httr2::req_timeout(req, 5)  # 5 second timeout
    req <- httr2::req_headers(req, Accept = "application/json")

    cat("  Checking network connectivity...\r"); flush.console()

    res <- httr2::req_perform(req)

    cat("  Checking network connectivity... ✓ OK\n")

  }, error = function(e) {
    message("Error: Cannot reach API server")
    cat("  ", conditionMessage(e), "\n", sep = "")
    return(invisible(FALSE))
  })

  # Check authentication
  token <- get_token(error_if_missing = FALSE)

  if (is.null(token)) {
    message("Warning: No API token configured")
    cat("  Run: set_token('your_token_here')\n")
    return(invisible(FALSE))
  }

  cat("  Verifying authentication...\r"); flush.console()

  tryCatch({
    headers <- list(Authorization = paste("Token", token))
    req <- httr2::request(base_url)
    req <- httr2::req_headers(req, Accept = "application/json")
    req <- .add_headers(req, headers)
    res <- httr2::req_perform(req)
    body <- httr2::resp_body_json(res, simplifyVector = FALSE)

    if (isTRUE(body[["authenticated"]])) {
      cat("  Verifying authentication...     ✓ Authenticated\n")
      if (!is.null(body[["user"]])) {
        cat("  User:", body[["user"]], "\n")
      }
      cat("\n")
      cat("✓ Connection test passed!\n")
      return(invisible(TRUE))
    } else {
      message("Error: Authentication failed")
      cat("  Token may be invalid or expired\n")
      return(invisible(FALSE))
    }

  }, error = function(e) {
    message("Error: Authentication check failed")
    cat("  ", conditionMessage(e), "\n", sep = "")
    return(invisible(FALSE))
  })
}

#' Browse API endpoints
#'
#' Lists available API endpoints at the given path.
#'
#' @param base_url Character. Base API URL (default: "https://api.cramerdb.com/rest/")
#' @param path Character. Optional starting path (e.g., "seine")
#' @return Invisibly returns the parsed JSON response; prints formatted output
#' @export
#' @examples
#' \dontrun{
#' browse_endpoints()
#' browse_endpoints(path = "seine")
#' }
browse_endpoints <- function(base_url = "https://api.cramerdb.com/rest/", path = NULL) {
  endpoints(path = path, base_url = base_url)
}

# Check if verbose output is enabled
.is_verbose <- function() {
  verbose <- getOption("cramerdb.verbose", default = NULL)
  if (is.null(verbose)) {
    # Default: verbose if interactive, quiet otherwise
    return(interactive())
  }
  isTRUE(verbose)
}

# Output message only if verbose
.verbose_cat <- function(...) {
  if (.is_verbose()) {
    cat(...)
  }
}

# Add headers helper (if not already defined)
.add_headers <- function(req, headers) {
  if (length(headers) > 0) {
    req <- do.call(httr2::req_headers, c(list(req), headers))
  }
  req
}

# Build endpoint URL helper (if not already defined)
.build_endpoint_url <- function(base_url, path = NULL) {
  # Ensure base_url ends with /
  if (!grepl("/$", base_url)) {
    base_url <- paste0(base_url, "/")
  }

  # If no path provided, return base
  if (is.null(path) || !nzchar(path)) {
    return(base_url)
  }

  # Remove leading/trailing slashes from path
  path <- gsub("^/+|/+$", "", path)

  # Ensure path ends with /
  if (!grepl("/$", path)) {
    path <- paste0(path, "/")
  }

  paste0(base_url, path)
}
