# Small shared helpers: URLs, options, progress output

`%||%` <- function(a, b) if (is.null(a)) b else a

# Default API root; override once per session with options(cramerdb.base_url = ...)
.base_url <- function() {
  getOption("cramerdb.base_url", "https://api.cramerdb.com/rest/")
}

.ensure_trailing_slash <- function(x) {
  if (grepl("/$", x)) x else paste0(x, "/")
}

# Relative path -> base_url + path; absolute URLs are returned unchanged
.normalize_url <- function(url, base_url = .base_url()) {
  if (grepl("^https?://", url)) {
    return(url)
  }
  paste0(.ensure_trailing_slash(base_url), gsub("^/+", "", url))
}

# base_url + path, always ending in "/" (endpoint listing style)
.build_endpoint_url <- function(base_url, path = NULL) {
  base_url <- .ensure_trailing_slash(base_url)
  if (is.null(path) || !nzchar(path)) {
    return(base_url)
  }
  path <- gsub("^/+|/+$", "", path)
  paste0(base_url, path, "/")
}

# join base collection URL and id -> detail URL (handles trailing slash)
.join_url <- function(base, id) {
  id <- utils::URLencode(as.character(id), reserved = TRUE)
  paste0(.ensure_trailing_slash(as.character(base)), id, "/")
}

# safe indices for chunking
.chunk_indices <- function(n, k) {
  if (n <= 0) return(list())
  starts <- seq(1L, n, by = k)
  ends   <- pmin(n, starts + k - 1L)
  Map(function(a, b) a:b, starts, ends)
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

# Overwrite the current console line with a progress message (verbose only)
.progress <- function(fmt, ...) {
  if (.is_verbose()) {
    cat(sprintf(paste0("\r", fmt), ...))
    utils::flush.console()
  }
}

# Header line followed by a dashed underline
.cat_header <- function(text) {
  cat(text, "\n", strrep("-", nchar(text)), "\n", sep = "")
}

.tick <- "\u2713"
