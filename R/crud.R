# -- Public API ---------------------------------------------------------------

#' Create new records via API (POST)
#'
#' Each row is sent as its own request; up to `getOption("cramerdb.max_active", 8)`
#' requests run concurrently within each chunk. A failing row is reported but
#' does not stop the rest of the batch.
#'
#' @param url Endpoint - full URL or relative path (e.g., "seine/event/" or "https://api.cramerdb.com/rest/seine/event/")
#' @param data data.frame (an sf object with POINT geometries is also accepted)
#' @param headers named list of HTTP headers (e.g., list(Authorization = "Token ..."))
#' @param id_col primary key col (default "id"). If missing or NA, server may assign.
#' @param style "auto", "plain", or "feature" (GeoJSON Feature). "auto" picks "feature" for sf, else "plain".
#' @param chunk_size number of rows sent concurrently per batch (progress is reported per chunk)
#' @param base_url Character. Base API URL (default: `getOption("cramerdb.base_url")`,
#'   falling back to "https://api.cramerdb.com/rest/").
#' @param dry_run Logical. If TRUE, show what would be sent without actually sending. Useful for validation.
#' @return Invisibly, TRUE if every row succeeded, FALSE otherwise (NULL for a dry run).
#' @export
create <- function(url, data, headers = list(), id_col = "id",
                   style = c("auto", "plain", "feature"), chunk_size = 200L,
                   base_url = .base_url(), dry_run = FALSE) {
  headers <- .auth_headers(headers)
  url     <- .normalize_url(url, base_url)
  style   <- .pick_style(match.arg(style), data)
  rows    <- .as_row_list(data, id_col)
  n       <- length(rows)

  if (dry_run) {
    .show_dry_run("CREATE", url, rows, n)
    return(invisible(NULL))
  }

  if (n > 1 && .is_verbose()) cat(sprintf("Creating records: %d rows\n", n))

  failures <- list()
  done <- 0L
  for (ix in .chunk_indices(n, chunk_size)) {
    res <- .send_rows("POST", rep(url, length(ix)), rows[ix], headers, style)
    failures <- c(failures, .collect_failures(ix, res))
    done <- done + length(ix)
    if (n > 1) .progress("  Creating: %d/%d", done, n)
  }

  .report_batch_result("Created", n, failures)
  invisible(length(failures) == 0)
}


#' Update records via API (PATCH by id)
#'
#' Rows with a missing id are skipped. Requests within each chunk run
#' concurrently (see [create()]).
#'
#' @inheritParams create
#' @param id_col primary key col (default "id"); required.
#' @return Invisibly, TRUE if every row with an id was updated, FALSE otherwise (NULL for a dry run).
#' @export
update <- function(url, data, headers = list(), id_col = "id",
                   style = c("auto", "plain", "feature"), chunk_size = 200L,
                   base_url = .base_url(), dry_run = FALSE) {
  headers <- .auth_headers(headers)
  url     <- .normalize_url(url, base_url)
  style   <- .pick_style(match.arg(style), data)
  if (!id_col %in% names(data)) stop("update(): '", id_col, "' column is required.", call. = FALSE)

  rows       <- .as_row_list(data, id_col)
  total_rows <- length(rows)
  valid      <- which(vapply(rows, function(r) .has_id(r[[id_col]]), logical(1)))
  n          <- length(valid)

  if (n < total_rows && (dry_run || .is_verbose())) {
    message("Warning: ", sprintf("update(): %d rows with missing '%s' will be skipped",
                                 total_rows - n, id_col))
  }

  if (dry_run) {
    .show_dry_run("UPDATE", url, rows[valid], n)
    return(invisible(NULL))
  }

  if (n > 1 && .is_verbose()) cat(sprintf("Updating records: %d rows\n", n))

  failures <- list()
  done <- 0L
  for (chunk in .chunk_indices(n, chunk_size)) {
    ix   <- valid[chunk]
    urls <- vapply(rows[ix], function(r) .join_url(url, r[[id_col]]), character(1))
    res  <- .send_rows("PATCH", urls, rows[ix], headers, style)
    failures <- c(failures, .collect_failures(ix, res))
    done <- done + length(ix)
    if (n > 1) .progress("  Updating: %d/%d", done, n)
  }

  .report_batch_result("Updated", n, failures)
  invisible(length(failures) == 0)
}

#' Upsert records via API (PATCH if id present & exists; otherwise POST)
#'
#' Rows with an id are PATCHed; only a genuine 404 falls back to POST, so a
#' server error never produces a duplicate record. Requests within each chunk
#' run concurrently (see [create()]).
#'
#' @inheritParams create
#' @return Invisibly, TRUE if every row succeeded, FALSE otherwise (NULL for a dry run).
#' @export
upsert <- function(url, data, headers = list(), id_col = "id",
                   style = c("auto", "plain", "feature"), chunk_size = 200L,
                   base_url = .base_url(), dry_run = FALSE) {
  headers <- .auth_headers(headers)
  url     <- .normalize_url(url, base_url)
  style   <- .pick_style(match.arg(style), data)
  rows    <- .as_row_list(data, id_col)
  n       <- length(rows)

  if (dry_run) {
    .show_dry_run("UPSERT", url, rows, n)
    return(invisible(NULL))
  }

  if (n > 1 && .is_verbose()) cat(sprintf("Upserting records: %d rows\n", n))

  created  <- 0L
  updated  <- 0L
  failures <- list()
  done     <- 0L

  for (ix in .chunk_indices(n, chunk_size)) {
    has_id   <- vapply(rows[ix], function(r) .has_id(r[[id_col]]), logical(1))
    patch_ix <- ix[has_id]
    post_ix  <- ix[!has_id]

    # Try PATCH; only fall back to POST if the record truly doesn't exist (404)
    if (length(patch_ix) > 0) {
      urls   <- vapply(rows[patch_ix], function(r) .join_url(url, r[[id_col]]), character(1))
      res    <- .send_rows("PATCH", urls, rows[patch_ix], headers, style)
      status <- vapply(res, `[[`, character(1), "status")
      updated  <- updated + sum(status == "ok")
      post_ix  <- sort(c(post_ix, patch_ix[status == "not_found"]))
      failures <- c(failures, .collect_failures(patch_ix[status == "error"], res[status == "error"]))
    }

    if (length(post_ix) > 0) {
      res <- .send_rows("POST", rep(url, length(post_ix)), rows[post_ix], headers, style)
      ok  <- vapply(res, function(r) identical(r$status, "ok"), logical(1))
      created  <- created + sum(ok)
      failures <- c(failures, .collect_failures(post_ix, res))
    }

    done <- done + length(ix)
    if (n > 1) .progress("  Upserting: %d/%d", done, n)
  }

  failures <- failures[order(as.integer(names(failures)))]
  .report_batch_result("Upserted", n, failures,
                       detail = sprintf("created: %d, updated: %d", created, updated))
  invisible(length(failures) == 0)
}

# -- Internals ----------------------------------------------------------------

# choose payload style
.pick_style <- function(style, data) {
  if (style == "auto") {
    if (inherits(data, "sf")) "feature" else "plain"
  } else style
}

.has_id <- function(x) {
  !is.null(x) && length(x) == 1 && !is.na(x) && nzchar(as.character(x))
}

# Split sf POINT geometry into .lon/.lat columns and drop the geometry
.sf_points_to_lonlat <- function(df) {
  if (!requireNamespace("sf", quietly = TRUE)) {
    stop("The 'sf' package is required to send sf objects.", call. = FALSE)
  }
  geom  <- sf::st_geometry(df)
  types <- as.character(sf::st_geometry_type(geom))
  empty <- sf::st_is_empty(geom)
  bad   <- unique(types[!empty & types != "POINT"])
  if (length(bad) > 0) {
    stop("Only POINT geometries can be sent; found: ", paste(bad, collapse = ", "),
         ". Drop or convert the geometry first (e.g. sf::st_drop_geometry()).", call. = FALSE)
  }

  df <- sf::st_drop_geometry(df)
  df$.lon <- NA_real_
  df$.lat <- NA_real_
  if (any(!empty)) {
    coords <- sf::st_coordinates(geom[!empty])
    df$.lon[!empty] <- coords[, 1]
    df$.lat[!empty] <- coords[, 2]
  }
  df
}

# turn data.frame rows into named lists, in original row order.
# NA scalars become NULL (sent as JSON null); a missing id is dropped entirely
# because the server can never accept an explicit null primary key - only its
# absence, which lets the model assign a new one.
.as_row_list <- function(df, id_col = "id") {
  if (inherits(df, "sf")) df <- .sf_points_to_lonlat(df)

  cols <- as.list(df)
  lapply(seq_len(NROW(df)), function(i) {
    x <- lapply(cols, function(col) {
      v <- col[[i]]
      if (length(v) == 1 && is.atomic(v) && is.na(v)) NULL else v
    })
    if (id_col %in% names(x) && is.null(x[[id_col]])) {
      x[[id_col]] <- NULL
    }
    x
  })
}

# Build the outgoing JSON object for one row
# plain:   {"field1":..., "field2":...}
# feature: {"type":"Feature","geometry":{...},"properties":{...},"id": "..."} (if id present)
.row_payload <- function(row, style = "plain") {
  lon <- row[[".lon"]]
  lat <- row[[".lat"]]
  row[[".lon"]] <- NULL
  row[[".lat"]] <- NULL

  if (!identical(style, "feature")) return(row)

  geom <- NULL
  if (!is.null(lon) && !is.null(lat) && is.finite(lon) && is.finite(lat)) {
    geom <- list(type = "Point", coordinates = c(unname(lon), unname(lat)))
  }
  out <- list(type = "Feature", geometry = geom, properties = row)
  if (!is.null(row[["id"]])) out$id <- row[["id"]]
  out
}

# Send one request per row concurrently; returns a list of .classify_response() results
.send_rows <- function(method, urls, rows, headers, style) {
  reqs <- Map(function(u, r) .write_request(method, u, .row_payload(r, style), headers),
              urls, rows)
  .perform_writes(unname(reqs))
}

# Named list (row index -> message) of every non-ok result
.collect_failures <- function(ix, res) {
  bad <- which(vapply(res, function(r) !identical(r$status, "ok"), logical(1)))
  stats::setNames(lapply(res[bad], `[[`, "message"), as.character(ix[bad]))
}

# Report success/failure counts after a batch operation without aborting the
# whole batch on the first row-level error.
.report_batch_result <- function(verb, total_rows, failures, detail = NULL) {
  n_ok  <- total_rows - length(failures)
  extra <- if (is.null(detail)) "" else sprintf(" (%s)", detail)
  if (.is_verbose() && total_rows > 1) {
    if (length(failures) == 0) {
      cat(sprintf("\n%s %s %d records successfully%s\n", .tick, verb, total_rows, extra))
    } else {
      cat(sprintf("\n! %s %d/%d records%s; %d failed\n", verb, n_ok, total_rows, extra,
                  length(failures)))
    }
  }
  if (length(failures) > 0) {
    message("Warning: ", sprintf("%d of %d records failed (%s):", length(failures), total_rows,
                                 tolower(verb)))
    for (nm in names(failures)) {
      message(sprintf("  Row %s: %s", nm, failures[[nm]]))
    }
  }
}

# Show dry-run preview
.show_dry_run <- function(operation, url, rows, total_rows) {
  .cat_header(sprintf("DRY RUN: %s Preview", operation))
  cat("\n")
  cat("Operation: ", operation, "\n", sep = "")
  cat("Endpoint: ", url, "\n", sep = "")
  cat("Records: ", total_rows, "\n\n", sep = "")

  preview_count <- min(3, total_rows)
  cat(sprintf("Preview of first %d record(s):\n", preview_count))

  for (i in seq_len(preview_count)) {
    cat(sprintf("\nRecord %d:\n", i))
    json_str <- jsonlite::toJSON(rows[[i]], auto_unbox = TRUE, pretty = TRUE, digits = NA, null = "null")
    cat(json_str, "\n")
  }

  if (total_rows > preview_count) {
    cat(sprintf("\n... and %d more record(s)\n", total_rows - preview_count))
  }

  cat("\n")
  message("Warning: This was a DRY RUN - no data was sent to the API")
  cat("  Remove dry_run = TRUE to execute\n\n")

  invisible(NULL)
}
