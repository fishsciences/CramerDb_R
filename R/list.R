#' @title List available API endpoints
#' @description
#' Navigate the CramerDB API tree structure by listing available endpoints.
#' Use `whoami()` to check authentication status.
#'
#' @param path Character. Optional API path segment (e.g., "seine", "biology").
#'   If NULL or missing, lists the root API endpoints.
#' @param base_url Character. Base API URL (default: "https://api.cramerdb.com/rest/")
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
#'
#' # Equivalent to:
#' endpoints("biology/some-sub-path")
#' }
endpoints <- function(path = NULL, base_url = "https://api.cramerdb.com/rest/", headers = list()) {
  headers <- .auth_headers(headers)

  # Build the full URL
  url <- .build_endpoint_url(base_url, path)

  # Fetch the endpoint info
  tryCatch({
    req <- httr2::request(url)
    # Add Accept header to ensure JSON response
    req <- httr2::req_headers(req, Accept = "application/json")
    req <- .add_headers(req, headers)
    res <- httr2::req_perform(req)
    httr2::resp_check_status(res)
    body <- httr2::resp_body_json(res, simplifyVector = FALSE)

    # Determine endpoint structure
    # Root endpoints have "endpoints" key, sub-endpoints are flat objects
    endpoints <- if (!is.null(body[["endpoints"]])) {
      body[["endpoints"]]
    } else {
      # Filter out non-endpoint keys (authenticated, user, etc.)
      body[!names(body) %in% c("authenticated", "user")]
    }

    if (is.list(endpoints) && length(endpoints) > 0) {
      # Sort endpoints alphabetically
      endpoint_names <- names(endpoints)
      endpoint_names <- endpoint_names[order(endpoint_names)]

      hdr_text <- sprintf("Available endpoints at %s", url)
      cat(hdr_text, "\n", strrep("-", nchar(hdr_text)), "\n", sep = "")

      for (name in endpoint_names) {
        endpoint_url <- endpoints[[name]]
        styled_name <- sprintf("  %-20s", name)
        styled_url <- endpoint_url
        cat(styled_name, styled_url, "\n", sep = "")
      }
    } else {
      message("Warning: ", sprintf("No endpoints available at %s", url))
    }

    cat("\n")
    invisible(body)

  }, error = function(e) {
    message("Error: ", sprintf("Error fetching %s", url))
    cat("  ", conditionMessage(e), "\n", sep = "")
    invisible(NULL)
  })
}

#' @title Check authentication status
#' @description
#' Check if you are authenticated with the CramerDB API and see which user
#' you are logged in as.
#'
#' @param base_url Character. Base API URL (default: "https://api.cramerdb.com/rest/")
#' @param headers Named list of HTTP headers (e.g., list(Authorization = "Token xxx"))
#' @return Invisibly returns the parsed JSON response; prints formatted output
#' @export
#' @examples
#' \dontrun{
#' # Check authentication status
#' whoami()
#'
#' # After setting token
#' set_token("your_token_here")
#' whoami()
#' }
whoami <- function(base_url = "https://api.cramerdb.com/rest/", headers = list()) {
  headers <- .auth_headers(headers)

  # Fetch the root endpoint info
  tryCatch({
    req <- httr2::request(base_url)
    # Add Accept header to ensure JSON response
    req <- httr2::req_headers(req, Accept = "application/json")
    req <- .add_headers(req, headers)
    res <- httr2::req_perform(req)
    httr2::resp_check_status(res)
    body <- httr2::resp_body_json(res, simplifyVector = FALSE)

    cat("CramerDB Authentication Status", "\n",
        strrep("-", nchar("CramerDB Authentication Status")), "\n\n", sep = "")

    if (!is.null(body[["authenticated"]])) {
      is_authed <- isTRUE(body[["authenticated"]])

      if (is_authed) {
        cat("Authenticated: YES\n")

        if (!is.null(body[["user"]])) {
          cat("User:", body[["user"]], "\n")
        }
      } else {
        cat("Authenticated: NO\n")

        cat("\n")
        message("Warning: Not authenticated")
        cat("  To authenticate, use: set_token('your_token_here')\n")
      }
    } else {
      message("Error: Unable to determine authentication status")
    }

    cat("\n")
    invisible(body)

  }, error = function(e) {
    message("Error: Error checking authentication")
    cat("  ", conditionMessage(e), "\n", sep = "")
    invisible(NULL)
  })
}

# Internal helper to build endpoint URL from base + path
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

#' @title List field names at an API endpoint
#' @description
#' Returns a character vector of field names available at the given endpoint.
#' First attempts an OPTIONS request to read the DRF schema; falls back to
#' fetching one record and reading its keys.
#'
#' @param path Character. Endpoint path (e.g., "seine/event/").
#' @param base_url Character. Base API URL (default: "https://api.cramerdb.com/rest/")
#' @param headers Named list of HTTP headers.
#' @return A character vector of field names (visible), or NULL on failure.
#' @export
fields <- function(path, base_url = "https://api.cramerdb.com/rest/",
                   headers = list()) {
  headers  <- .auth_headers(headers)
  url      <- .build_endpoint_url(base_url, path)

  field_names <- tryCatch({
    # Step 1: OPTIONS request — DRF returns schema in actions.POST / PUT / PATCH
    field_info <- .options_field_info(url, headers)

    if (!is.null(field_info) && length(field_info) > 0) {
      hdr_text <- sprintf("Fields at %s", url)
      cat(hdr_text, "\n", strrep("-", nchar(hdr_text)), "\n", sep = "")
      for (nm in names(field_info)) {
        fi       <- field_info[[nm]]
        type     <- fi[["type"]] %||% "unknown"
        req_fld  <- if (isTRUE(fi[["required"]])) " (required)" else ""
        chc_fld  <- if (!is.null(fi[["choices"]])) " [choices]" else ""
        cat(sprintf("  %-25s %s\n", nm, paste0(type, req_fld, chc_fld)))
      }
      cat("\n")
      return(names(field_info))
    }

    # Step 2: Fallback — fetch one record
    req2 <- httr2::request(url)
    req2 <- httr2::req_headers(req2, Accept = "application/json")
    req2 <- .add_headers(req2, headers)
    req2 <- httr2::req_url_query(req2, page_size = 1, labels = "1")
    res2 <- httr2::req_perform(req2)
    httr2::resp_check_status(res2)
    body2   <- httr2::resp_body_json(res2, simplifyVector = FALSE)
    results <- body2[["results"]]
    if (!is.null(results) && length(results) > 0) {
      nms <- names(results[[1]])
      hdr_text <- sprintf("Fields at %s", url)
      cat(hdr_text, "\n", strrep("-", nchar(hdr_text)), "\n", sep = "")
      for (nm in nms) {
        cat(sprintf("  %s\n", nm))
      }
      cat("\n")
      return(nms)
    }

    message("Warning: ", sprintf("No fields found at %s", url))
    invisible(NULL)

  }, error = function(e) {
    message("Error: ", sprintf("Error fetching fields from %s", url))
    cat("  ", conditionMessage(e), "\n", sep = "")
    invisible(NULL)
  })

  field_names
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
#' @param base_url Character. Base API URL (default: "https://api.cramerdb.com/rest/")
#' @param headers Named list of HTTP headers.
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
choices <- function(path, field = NULL, base_url = "https://api.cramerdb.com/rest/",
                    headers = list()) {
  headers <- .auth_headers(headers)
  url     <- .build_endpoint_url(base_url, path)

  tryCatch({
    field_info <- .options_field_info(url, headers)

    if (is.null(field_info) || length(field_info) == 0) {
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

    out <- purrr::imap(choice_info, function(fi, nm) {
      opts <- fi[["choices"]]
      tibble::tibble(
        field = nm,
        value = purrr::map_chr(opts, ~ as.character(.x[["value"]])),
        label = purrr::map_chr(opts, ~ as.character(.x[["display_name"]] %||% .x[["value"]]))
      )
    }) |> dplyr::bind_rows()

    # Return integer codes when every value is a whole number
    num <- suppressWarnings(as.numeric(out$value))
    if (!anyNA(num) && all(num == round(num))) out$value <- as.integer(num)

    hdr_text <- sprintf("Choices at %s", url)
    cat(hdr_text, "\n", strrep("-", nchar(hdr_text)), "\n", sep = "")
    for (nm in unique(out$field)) {
      sub <- out[out$field == nm, ]
      cat(nm, "\n", sep = "")
      width <- max(nchar(as.character(sub$value)))
      cat(sprintf("  %-*s  %s\n", width, as.character(sub$value), sub$label), sep = "")
    }
    cat("\n")

    invisible(out)

  }, error = function(e) {
    message("Error: ", sprintf("Error fetching choices from %s", url))
    cat("  ", conditionMessage(e), "\n", sep = "")
    invisible(NULL)
  })
}

# OPTIONS request → DRF field schema (actions.POST / PUT / PATCH), or NULL
.options_field_info <- function(url, headers = list()) {
  req <- httr2::request(url)
  req <- httr2::req_method(req, "OPTIONS")
  req <- httr2::req_headers(req, Accept = "application/json")
  req <- .add_headers(req, headers)
  req <- httr2::req_error(req, is_error = function(resp) FALSE)
  res <- httr2::req_perform(req)

  if (httr2::resp_status(res) != 200) return(NULL)
  body    <- httr2::resp_body_json(res, simplifyVector = FALSE)
  actions <- body[["actions"]]
  if (is.null(actions) || length(actions) == 0) return(NULL)
  actions[["POST"]] %||% actions[["PUT"]] %||% actions[["PATCH"]] %||% actions[[1]]
}

# Reuse helpers from fetch.R
.add_headers <- function(req, headers) {
  if (length(headers) > 0) {
    req <- do.call(httr2::req_headers, c(list(req), headers))
  }
  req
}
