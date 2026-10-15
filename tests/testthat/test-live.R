# Live, read-only completeness check against the real API.
# Skipped unless CRAMERDB_LIVE=true and a token is available.
#
#   CRAMERDB_LIVE=true                       run against the default endpoints below
#   CRAMERDB_LIVE_ENDPOINTS="a/b/,c/d/"      run against these endpoints instead
#   CRAMERDB_LIVE_ENDPOINTS=all              every endpoint with <= CRAMERDB_LIVE_MAX records
#   CRAMERDB_LIVE_MAX=5000                   size cap for "all" (default 5000)

# A small mix: single page, multi-page JSON, multi-page GeoJSON
default_live_endpoints <- c(
  "core/projects/", "core/species/", "stranding/observations/", "seine/event/",
  "spawning/fish/", "habitatbreak/site/", "tagging/event/"
)

live_enabled <- function() {
  identical(tolower(Sys.getenv("CRAMERDB_LIVE")), "true") && !is.null(get_token())
}

all_live_endpoints <- function(max_records) {
  h <- .auth_headers()
  root <- .get_json(.base_url(), h)[["endpoints"]]
  urls <- unlist(lapply(root, function(u) {
    sub <- tryCatch(.get_json(u, h), error = function(e) list())
    Filter(function(x) is.character(x) && grepl("^https?://", x), sub)
  }), use.names = FALSE)
  urls <- unique(urls)
  keep <- vapply(urls, function(u) {
    n <- tryCatch(.get_json(u, h, list(page_size = 1))[["count"]], error = function(e) NULL)
    !is.null(n) && n <= max_records
  }, logical(1))
  sub(.base_url(), "", urls[keep], fixed = TRUE)
}

live_endpoints <- function() {
  spec <- Sys.getenv("CRAMERDB_LIVE_ENDPOINTS", "")
  if (identical(spec, "all")) {
    return(all_live_endpoints(as.numeric(Sys.getenv("CRAMERDB_LIVE_MAX", "5000"))))
  }
  if (nzchar(spec)) return(trimws(strsplit(spec, ",")[[1]]))
  default_live_endpoints
}

if (!live_enabled()) {
  test_that("live API completeness", {
    skip("Set CRAMERDB_LIVE=true (with a token configured) to run live API tests")
  })
} else {
  for (ep in live_endpoints()) {
    test_that(paste("live: all data from", ep, "reaches the tibble"), {
      withr::local_options(cramerdb.verbose = FALSE)
      # Same steps as fetch(), but keeping the raw pages so both sides come
      # from one download (no risk of the data changing between two calls)
      pages <- .fetch_pages(.normalize_url(ep), .auth_headers())
      tbl   <- .normalize_pages_to_df(pages)
      expect_complete(pages, tbl, label = paste0(ep, ": "))
    })
  }
}
