# Offline: messy, randomly generated API pages must survive fetch() intact

random_value <- function() {
  switch(sample(9, 1),
    sample(1000L, 1),                       # integer
    round(runif(1, -1e6, 1e6), 6),          # double
    paste(sample(letters, 5), collapse = ""),
    sample(c(TRUE, FALSE), 1),
    NULL,                                   # JSON null
    list(),                                 # empty array
    list(1L, 2L, 3L),                       # array
    list(a = "x", b = list(c = 1L)),        # nested object
    ""                                      # empty string
  )
}

random_record <- function(i, fields) {
  rec <- list(id = i)
  for (f in sample(fields, sample(length(fields), 1))) {
    v <- random_value()
    rec[f] <- list(v) # keep explicit NULLs
  }
  rec
}

paginate <- function(records, size, base) {
  starts <- seq(1, length(records), by = size)
  lapply(seq_along(starts), function(p) {
    idx <- starts[p]:min(length(records), starts[p] + size - 1)
    list(count = length(records),
         `next` = if (p < length(starts)) paste0(base, "?page=", p + 1) else NULL,
         results = records[idx])
  })
}

mock_pages <- function(pages) {
  local_api(function(req) {
    p <- if (grepl("page=", req$url)) as.integer(sub(".*page=(\\d+).*", "\\1", req$url)) else 1L
    json_resp(pages[[p]])
  }, env = parent.frame())
}

# What fetch() actually parsed: round-trip the mocked bodies through JSON
as_parsed <- function(pages) {
  lapply(pages, function(p) {
    jsonlite::fromJSON(jsonlite::toJSON(p, auto_unbox = TRUE, null = "null", digits = NA),
                       simplifyVector = FALSE)
  })
}

test_that("every record and field from a paginated JSON endpoint reaches the tibble", {
  local_clean_env()
  set.seed(42)
  fields  <- c("site", "count", "depth", "flag", "notes", "tags", "meta", "extra")
  records <- lapply(1:250, random_record, fields = fields)
  pages   <- paginate(records, 40, "https://api.test/rest/x/")
  mock_pages(pages)

  tbl <- fetch("x/")
  expect_complete(as_parsed(pages), tbl)
})

test_that("every feature and property from a paginated GeoJSON endpoint reaches the tibble", {
  local_clean_env()
  set.seed(7)
  feats <- lapply(1:120, function(i) {
    props <- random_record(i, c("name", "len", "note", "kind"))
    props$id <- NULL
    list(type = "Feature", id = i,
         geometry = list(type = "Point", coordinates = c(-121, 38)),
         properties = props)
  })
  pages <- lapply(seq(1, 120, by = 50), function(s) {
    idx <- s:min(120, s + 49)
    list(count = 120,
         `next` = if (max(idx) < 120) paste0("https://api.test/rest/g/?page=", s %/% 50 + 2) else NULL,
         results = list(type = "FeatureCollection", features = feats[idx]))
  })
  mock_pages(pages)

  tbl <- fetch("g/")
  expect_complete(as_parsed(pages), tbl)
})

test_that("the checker itself catches dropped rows, columns and values", {
  pages <- list(list(count = 3, results = list(list(id = 1L, a = "x"),
                                               list(id = 2L, a = "y"),
                                               list(id = 3L, a = NULL))))
  good <- tibble::tibble(id = 1:3, a = c("x", "y", NA))
  expect_length(completeness_problems(pages, good), 0)

  expect_match(completeness_problems(pages, good[1:2, ]), "2 rows", all = FALSE)
  expect_match(completeness_problems(pages, good["id"]), "missing from tibble: a", all = FALSE)
  bad <- good
  bad$a[2] <- "z"
  expect_match(completeness_problems(pages, bad), "row 2, field 'a'", all = FALSE)

  short <- pages
  short[[1]]$count <- 5
  expect_match(completeness_problems(short, good), "count = 5", all = FALSE)

  dup <- list(list(count = 2, results = list(list(id = 1L), list(id = 1L))))
  expect_match(completeness_problems(dup, tibble::tibble(id = c(1L, 1L))), "duplicate id", all = FALSE)
})
