#' @title Fetch any Cramer API endpoint into a tibble
#' @description
#' `fetch()` follows pagination automatically and normalizes both
#' plain JSON lists and GeoJSON FeatureCollections into a plain `tibble`
#' (GeoJSON `properties` become columns; geometry is not returned).
#'
#' @param url Character. Full URL or relative path (e.g., "tagging/event/").
#'   Relative paths are prepended with base_url.
#' @param headers Named list of HTTP headers (e.g., list(Authorization = "Token xxx")).
#' @param base_url Character. Base API URL (default: `getOption("cramerdb.base_url")`,
#'   falling back to "https://api.cramerdb.com/rest/").
#' @param query Named list of query parameters / Django filters
#'   (e.g., `list(project = "Hallwood", year__gte = 2020)`). Vectors are
#'   collapsed to comma-separated values for `__in` lookups.
#' @param labels Logical. If `FALSE` (default), returns raw stored values, e.g.
#'   the species UUID in `species`. If `TRUE`, requests `?labels=1` so choice
#'   fields and related fields come back as readable labels (e.g., species
#'   common name instead of UUID).
#' @return A `tibble`.
#' @export
#' @examples
#' \dontrun{
#' events <- fetch("seine/event/")
#' fetch("seine/event/", query = list(project = "Hallwood"))
#' fetch("snorkel/fish/", labels = TRUE)  # species as common name
#' }
fetch <- function(url, headers = list(), base_url = .base_url(), query = list(),
                  labels = FALSE) {
  headers <- .auth_headers(headers)
  url     <- .normalize_url(url, base_url)

  if (length(query) > 0) {
    req <- do.call(httr2::req_url_query, c(list(httr2::request(url)), .prepare_query(query)))
    url <- req$url
  }

  pages <- .fetch_pages(url, headers, labels = labels)
  .normalize_pages_to_df(pages)
}

# ---- internals -------------------------------------------------------------

.fetch_once <- function(url, headers = list(), labels = TRUE) {
  query <- if (isTRUE(labels) && !.has_query_param(url, "labels")) list(labels = "1") else list()
  .get_json(url, headers, query)
}

.next_url <- function(body) {
  nxt <- body[["next"]]
  if (is.character(nxt) && length(nxt) == 1 && nzchar(nxt)) nxt else NULL
}

.fetch_pages <- function(url, headers = list(), labels = TRUE) {
  body <- .fetch_once(url, headers, labels = labels)

  if (!is.list(body) || is.null(body[["results"]])) {
    return(list(body))
  }

  pages <- list(body)
  nxt   <- .next_url(body)
  if (is.null(nxt)) return(pages)

  total_count <- body[["count"]]
  page_size   <- length(body[["results"]])
  total_pages <- if (!is.null(total_count) && page_size > 0) ceiling(total_count / page_size) else NA

  if (.is_verbose()) {
    if (!is.na(total_pages)) {
      cat(sprintf("Fetching paginated data: %d pages (~%d records)\n", total_pages, total_count))
    } else {
      cat("Fetching paginated data...\n")
    }
  }

  while (!is.null(nxt)) {
    page_num <- length(pages) + 1L
    if (!is.na(total_pages)) {
      .progress("  Progress: %d/%d", page_num, total_pages)
    } else {
      .progress("  Fetching page %d...", page_num)
    }
    pg <- .fetch_once(nxt, headers, labels = labels)
    pages[[page_num]] <- pg
    nxt <- .next_url(pg)
  }

  if (.is_verbose()) {
    cat(sprintf("\n%s Fetched %d pages successfully\n", .tick, length(pages)))
  }
  pages
}

# Check if object is a GeoJSON Feature
.is_feature <- function(x) {
  is.list(x) && identical(x[["type"]], "Feature") &&
    "geometry" %in% names(x) && !is.null(x[["properties"]])
}

.all_features <- function(items) {
  length(items) > 0 && all(vapply(items, .is_feature, logical(1)))
}

# GeoJSON Features -> records (id first, then properties) -> tibble
.features_to_tbl <- function(features) {
  features <- Filter(.is_feature, features)
  records <- lapply(features, function(f) {
    props <- f[["properties"]]
    props[["id"]] <- NULL
    c(list(id = as.character(f[["id"]] %||% NA_character_)), props)
  })
  .objects_to_tbl(records)
}

# Build one tibble column from the values of a field across all records.
# Scalars become an atomic vector (NULL/empty -> NA); anything nested or
# multi-valued makes the whole column a list-column.
.build_column <- function(vals) {
  is_missing <- vapply(vals, function(v) length(v) == 0, logical(1))
  is_scalar  <- vapply(vals, function(v) is.atomic(v) && length(v) == 1, logical(1))

  if (!all(is_missing | is_scalar)) {
    vals[is_missing] <- list(NA)
    return(vals)
  }
  if (all(is_missing)) {
    return(rep(NA, length(vals)))
  }

  # unlist() promotes mixed types (integer -> double -> character) and the
  # logical NA placeholder takes whatever type the assigned values have
  out <- rep(NA, length(vals))
  out[!is_missing] <- unlist(vals[!is_missing], use.names = FALSE)
  out
}

# Plain JSON objects (list of named lists) -> tibble, column-wise
.objects_to_tbl <- function(items) {
  if (length(items) == 0) return(tibble::tibble())

  keys <- unique(unlist(lapply(items, names), use.names = FALSE))
  cols <- lapply(keys, function(k) .build_column(lapply(items, function(x) x[[k]])))
  names(cols) <- keys
  tibble::as_tibble(cols)
}

# Main normalizer
.normalize_pages_to_df <- function(pages) {
  first <- pages[[1]]

  # Case 1: DRF paginated results
  if (is.list(first) && !is.null(first[["results"]])) {
    all_results <- lapply(pages, function(p) p[["results"]])

    # FeatureCollection in results
    if (identical(all_results[[1]][["type"]], "FeatureCollection")) {
      feats <- unlist(lapply(all_results, function(r) r[["features"]]), recursive = FALSE)
      return(.features_to_tbl(feats %||% list()))
    }

    items <- unlist(all_results, recursive = FALSE) %||% list()
    if (.all_features(items)) return(.features_to_tbl(items))
    return(.objects_to_tbl(items))
  }

  # Case 2: Single-page FeatureCollection
  if (is.list(first) && identical(first[["type"]], "FeatureCollection")) {
    return(.features_to_tbl(first[["features"]] %||% list()))
  }

  # Case 3: Single-page array
  if (is.list(first) && (is.null(names(first)) || all(names(first) == ""))) {
    if (.all_features(first)) return(.features_to_tbl(first))
    return(.objects_to_tbl(first))
  }

  # Case 4: Single object
  .objects_to_tbl(list(first))
}
