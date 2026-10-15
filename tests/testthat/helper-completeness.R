# Completeness checker: compares the raw JSON pages an endpoint returned with
# the tibble built from them, field by field. Deliberately written without the
# package's normalisers so a bug there can't hide itself.

# Raw pages -> list of records (named lists), in API order
raw_records <- function(pages) {
  records <- list()
  for (p in pages) {
    items <- if (!is.null(names(p)) && "results" %in% names(p)) p[["results"]] else p
    if (!is.null(names(items)) && identical(items[["type"]], "FeatureCollection")) {
      items <- items[["features"]]
    } else if (!is.null(names(items)) && !"results" %in% names(p)) {
      items <- list(items) # single object
    }
    records <- c(records, items)
  }
  records
}

is_feature_record <- function(x) {
  is.list(x) && identical(x[["type"]], "Feature") && !is.null(x[["properties"]])
}

# Problems are returned as human-readable strings; character(0) means complete
completeness_problems <- function(pages, tbl, label = "") {
  records  <- raw_records(pages)
  problems <- character()
  add <- function(...) problems <<- c(problems, paste0(label, sprintf(...)))

  count <- pages[[1]][["count"]]
  if (!is.null(count) && count != length(records)) {
    add("API reports count = %d but pagination returned %d records", count, length(records))
  }
  if (nrow(tbl) != length(records)) {
    add("tibble has %d rows but the API returned %d records", nrow(tbl), length(records))
    return(problems)
  }

  # Features: the tibble row is id + properties (geometry is not returned by design)
  rows <- lapply(records, function(r) {
    if (!is_feature_record(r)) return(r)
    props <- r[["properties"]]
    if (!is.null(props[["id"]]) && !is.null(r[["id"]]) &&
        !identical(as.character(props[["id"]]), as.character(r[["id"]]))) {
      add("feature id %s has a different properties.id (%s), which is dropped",
          r[["id"]], props[["id"]])
    }
    props[["id"]] <- NULL
    c(list(id = if (is.null(r[["id"]])) NULL else as.character(r[["id"]])), props)
  })

  ids <- unlist(lapply(rows, function(r) if (length(r[["id"]]) == 1) as.character(r[["id"]])))
  if (length(ids) == length(rows) && anyDuplicated(ids)) {
    add("%d duplicate id(s) across pages (e.g. %s) - pagination overlapped",
        sum(duplicated(ids)), ids[duplicated(ids)][1])
  }

  keys <- unique(unlist(lapply(rows, names)))
  if (length(missing <- setdiff(keys, names(tbl)))) add("fields missing from tibble: %s", toString(missing))
  if (length(extra <- setdiff(names(tbl), keys)))   add("unexpected tibble columns: %s", toString(extra))

  n_bad <- 0L
  for (k in intersect(keys, names(tbl))) {
    col <- tbl[[k]]
    for (i in seq_along(rows)) {
      raw  <- rows[[i]][[k]]
      cell <- if (is.list(col)) col[[i]] else col[i]
      if (!cell_matches(raw, cell, col)) {
        n_bad <- n_bad + 1L
        if (n_bad <= 10) {
          add("row %d, field '%s': API sent %s but tibble has %s", i, k,
              deparse1(raw, nlines = 1), deparse1(cell, nlines = 1))
        }
      }
    }
  }
  if (n_bad > 10) add("... and %d more mismatched values", n_bad - 10L)
  problems
}

cell_matches <- function(raw, cell, col) {
  if (length(raw) == 0) return(length(cell) == 1 && is.atomic(cell) && is.na(cell))
  if (is.list(col)) return(identical(cell, raw))
  if (!is.atomic(raw) || length(raw) != 1) return(FALSE)
  if (is.character(col)) return(identical(cell, as.character(raw)))
  if (is.numeric(col))   return(is.numeric(raw) && isTRUE(as.numeric(raw) == cell))
  identical(cell, raw)
}

expect_complete <- function(pages, tbl, label = "") {
  problems <- completeness_problems(pages, tbl, label)
  testthat::expect(length(problems) == 0, paste(problems, collapse = "\n"))
  invisible(problems)
}
