test_that(".as_row_list keeps row order for n >= 10 and drops NA ids", {
  df <- data.frame(id = c(NA, 2:12), v = 1:12)
  rows <- .as_row_list(df)
  expect_length(rows, 12)
  expect_equal(vapply(rows, `[[`, integer(1), "v"), 1:12)
  expect_false("id" %in% names(rows[[1]]))
  expect_equal(rows[[2]]$id, 2L)
})

test_that(".as_row_list turns NA fields into NULL (JSON null) and keeps list-columns", {
  df <- tibble::tibble(id = 1, a = NA_character_, l = list(c(1, 2)))
  rows <- .as_row_list(df)
  expect_true("a" %in% names(rows[[1]]))
  expect_null(rows[[1]]$a)
  expect_equal(rows[[1]]$l, c(1, 2))
})

test_that(".row_payload builds plain and GeoJSON Feature payloads", {
  row <- list(id = 1, name = "A", .lon = -121.5, .lat = 38.5)
  expect_equal(.row_payload(row, "plain"), list(id = 1, name = "A"))

  feat <- .row_payload(row, "feature")
  expect_equal(feat$type, "Feature")
  expect_equal(feat$geometry, list(type = "Point", coordinates = c(-121.5, 38.5)))
  expect_equal(feat$properties, list(id = 1, name = "A"))
  expect_equal(feat$id, 1)

  expect_null(.row_payload(list(name = "B", .lon = NA_real_, .lat = 1), "feature")$geometry)
})

test_that("sf POINT input is converted; other geometries are rejected", {
  skip_if_not_installed("sf")
  pts <- sf::st_as_sf(data.frame(name = c("A", "B"), lon = c(-121.5, -121.6), lat = c(38.5, 38.6)),
                      coords = c("lon", "lat"), crs = 4326)
  rows <- .as_row_list(pts)
  expect_equal(rows[[2]]$.lon, -121.6)
  expect_equal(.pick_style("auto", pts), "feature")

  poly <- sf::st_sf(name = "P", geometry = sf::st_sfc(sf::st_polygon(list(rbind(c(0, 0), c(1, 0), c(1, 1), c(0, 0))))))
  expect_error(.as_row_list(poly), "Only POINT geometries")
})

test_that("dry_run prints a preview and sends nothing", {
  local_clean_env()
  api <- local_api(function(req) stop("no request expected"))
  df <- data.frame(id = c(1, NA), v = c("a", "b"))
  expect_output(suppressMessages(create("x/", df, dry_run = TRUE)), "DRY RUN: CREATE")
  expect_output(suppressMessages(update("x/", df, dry_run = TRUE)), "Records: 1")
  expect_output(suppressMessages(create("x/", df[0, ], dry_run = TRUE)), "Records: 0")
  expect_length(api$calls, 0)
})

test_that("create() POSTs every row and reports row-level failures without aborting", {
  local_clean_env()
  api <- local_api(function(req) {
    if (identical(req$body$data$v, "bad")) json_resp(list(v = "invalid value"), 400L)
    else json_resp(list(ok = TRUE), 201L)
  })
  df <- data.frame(v = c("a", "bad", "c"))

  suppressMessages(expect_message(ok <- create("x/", df, chunk_size = 2), "Row 2: HTTP 400"))
  expect_false(ok)
  expect_length(api$calls, 3)
  expect_true(all(vapply(api$calls, `[[`, character(1), "method") == "POST"))
  expect_setequal(vapply(api$calls, function(c) c$body$v, character(1)), c("a", "bad", "c"))
})

test_that("create() treats a 404 as a failure", {
  local_clean_env()
  local_api(function(req) json_resp(list(detail = "Not found."), 404L))
  suppressMessages(expect_message(ok <- create("x/", data.frame(v = 1)), "404"))
  expect_false(ok)
})

test_that("update() PATCHes detail URLs and skips rows without an id", {
  local_clean_env()
  api <- local_api(function(req) json_resp(list(), 200L))
  df <- data.frame(id = c(1, NA, 3), v = c("a", "b", "c"))

  expect_true(update("seine/event/", df))
  urls <- vapply(api$calls, `[[`, character(1), "url")
  expect_setequal(urls, c("https://api.test/rest/seine/event/1/",
                          "https://api.test/rest/seine/event/3/"))
  expect_true(all(vapply(api$calls, `[[`, character(1), "method") == "PATCH"))
  expect_error(update("x/", data.frame(v = 1)), "'id' column is required")
})

test_that("upsert(): 200 updates, 404 falls back to POST, 500 fails without POST (regression)", {
  local_clean_env()
  api <- local_api(function(req) {
    m <- req_method_of(req)
    if (m == "POST") return(json_resp(list(), 201L))
    if (grepl("/1/$", req$url)) return(json_resp(list(), 200L))
    if (grepl("/2/$", req$url)) return(json_resp(list(detail = "Not found."), 404L))
    json_resp(list(detail = "boom"), 500L)
  })
  df <- data.frame(id = c(1, 2, 3, NA), v = c("upd", "new-by-404", "err", "new"))

  suppressMessages(expect_message(ok <- upsert("x/", df), "Row 3: HTTP 500"))
  expect_false(ok)

  posts <- Filter(function(c) c$method == "POST", api$calls)
  expect_setequal(vapply(posts, function(c) c$body$v, character(1)), c("new-by-404", "new"))
  expect_false(any(vapply(posts, function(c) identical(c$body$v, "err"), logical(1))))
})

test_that("upsert() reports created/updated counts when verbose", {
  local_clean_env()
  withr::local_options(cramerdb.verbose = TRUE)
  local_api(function(req) json_resp(list(), if (req_method_of(req) == "POST") 201L else 200L))
  df <- data.frame(id = c(1, NA), v = c("a", "b"))
  expect_output(upsert("x/", df), "created: 1, updated: 1")
})
