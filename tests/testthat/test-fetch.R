test_that("fetch() follows DRF pagination and binds all pages", {
  local_clean_env()
  base <- "https://api.test/rest/seine/event/"
  pages <- list(
    list(count = 5, `next` = paste0(base, "?page=2"), results = list(list(id = 1L, x = "a"), list(id = 2L, x = "b"))),
    list(count = 5, `next` = paste0(base, "?page=3"), results = list(list(id = 3L, x = "c"), list(id = 4L, x = "d"))),
    list(count = 5, `next` = NULL, results = list(list(id = 5L, x = "e")))
  )
  api <- local_api(function(req) {
    page <- if (grepl("page=", req$url)) as.integer(sub(".*page=(\\d+).*", "\\1", req$url)) else 1L
    json_resp(pages[[page]])
  })

  out <- fetch("seine/event/", labels = TRUE)
  expect_s3_class(out, "tbl_df")
  expect_equal(out$id, 1:5)
  expect_equal(out$x, letters[1:5])
  expect_length(api$calls, 3)
  # labels = TRUE: labels=1 is added once to every page request
  urls <- vapply(api$calls, `[[`, character(1), "url")
  expect_true(all(lengths(regmatches(urls, gregexpr("labels=1", urls))) == 1))
})

test_that("fetch() by default does not request labels on any page", {
  local_clean_env()
  base <- "https://api.test/rest/snorkel/fish/"
  pages <- list(
    list(count = 2, `next` = paste0(base, "?page=2"), results = list(list(id = 1L, species = "uuid-1"))),
    list(count = 2, `next` = NULL, results = list(list(id = 2L, species = "uuid-2")))
  )
  api <- local_api(function(req) {
    page <- if (grepl("page=", req$url)) as.integer(sub(".*page=(\\d+).*", "\\1", req$url)) else 1L
    json_resp(pages[[page]])
  })

  out <- fetch("snorkel/fish/")
  expect_equal(out$species, c("uuid-1", "uuid-2"))
  expect_length(api$calls, 2)
  urls <- vapply(api$calls, `[[`, character(1), "url")
  expect_false(any(grepl("labels", urls)))
})

test_that("fetch() sends the stored token and collapses vector query params", {
  local_clean_env()
  withr::local_options(cramerdb.token = "tok")
  api <- local_api(function(req) json_resp(list()))

  fetch("seine/event/", query = list(project = "Hallwood", survey__in = c("a", "b")))
  call <- api$calls[[1]]
  expect_match(call$url, "project=Hallwood")
  expect_match(call$url, "survey__in=a%2Cb")
  expect_equal(call$headers$Authorization, "Token tok")
})

test_that("plain JSON arrays become tibbles; NULLs become NA", {
  local_clean_env()
  local_api(function(req) json_resp(list(list(a = 1L, b = NULL), list(a = NULL, b = "y"))))
  out <- fetch("x/")
  expect_equal(out$a, c(1L, NA))
  expect_equal(out$b, c(NA, "y"))
})

test_that("GeoJSON FeatureCollections become plain tibbles with id first", {
  local_clean_env()
  fc <- list(type = "FeatureCollection", features = list(
    list(type = "Feature", id = 7, geometry = list(type = "Point", coordinates = c(1, 2)),
         properties = list(name = "A")),
    list(type = "Feature", id = "8", geometry = NULL, properties = list(name = "B"))
  ))
  local_api(function(req) json_resp(fc))
  out <- fetch("core/site/")
  expect_equal(names(out), c("id", "name"))
  expect_equal(out$id, c("7", "8"))
  expect_false(inherits(out, "sf"))
})

test_that("paginated FeatureCollection results are flattened", {
  local_clean_env()
  body <- list(count = 1, `next` = NULL, results = list(type = "FeatureCollection", features = list(
    list(type = "Feature", id = 1, geometry = NULL, properties = list(v = 10))
  )))
  local_api(function(req) json_resp(body))
  out <- fetch("core/site/")
  expect_equal(out$v, 10)
})

test_that("a single object with NULL and nested fields does not error (regression)", {
  local_clean_env()
  local_api(function(req) json_resp(list(id = 1L, note = NULL, tags = list("a", "b"))))
  out <- fetch("x/1/")
  expect_equal(nrow(out), 1)
  expect_true(is.na(out$note))
  expect_type(out$tags, "list")
})

test_that(".objects_to_tbl harmonises mixed types", {
  out <- .objects_to_tbl(list(
    list(a = TRUE, b = 1L, c = list(1, 2)),
    list(a = "x",  b = 2.5, c = NULL),
    list(          b = NULL)
  ))
  expect_equal(out$a, c("TRUE", "x", NA))
  expect_equal(out$b, c(1, 2.5, NA))
  expect_type(out$c, "list")
  expect_equal(out$c[[2]], NA)
})

test_that(".objects_to_tbl handles empty input", {
  expect_equal(.objects_to_tbl(list()), tibble::tibble())
})
