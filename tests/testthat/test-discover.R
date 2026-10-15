test_that("endpoints() lists root and sub-path endpoints", {
  local_clean_env()
  api <- local_api(function(req) {
    if (grepl("/seine/$", req$url)) {
      json_resp(list(net = "https://api.test/rest/seine/net/", event = "https://api.test/rest/seine/event/"))
    } else {
      json_resp(list(authenticated = TRUE, user = "me",
                     endpoints = list(seine = "https://api.test/rest/seine/")))
    }
  })

  expect_output(body <- endpoints(), "seine")
  expect_true(body$authenticated)

  out <- capture.output(endpoints("seine"))
  expect_true(grep("event", out)[1] < grep("net", out)[1]) # sorted
  expect_false(any(grepl("authenticated", out)))
  expect_equal(api$calls[[2]]$url, "https://api.test/rest/seine/")
})

test_that("endpoints() reports HTTP errors and returns NULL", {
  local_clean_env()
  local_api(function(req) json_resp(list(detail = "nope"), 403L))
  expect_message(capture.output(out <- endpoints()), "Error fetching")
  expect_null(out)
})

test_that("whoami() reports authentication status", {
  local_clean_env()
  local_api(function(req) json_resp(list(authenticated = TRUE, user = "conner")))
  expect_output(whoami(), "User: conner")
})

options_body <- list(actions = list(POST = list(
  id         = list(type = "string", required = FALSE),
  size_class = list(type = "choice", required = TRUE,
                    choices = list(list(value = 1, display_name = "< 2 mm"),
                                   list(value = 2, display_name = "2-7 mm"))),
  lifestage  = list(type = "choice",
                    choices = list(list(value = "L", display_name = "Larva")))
)))

test_that("fields() reads the OPTIONS schema", {
  local_clean_env()
  local_api(function(req) json_resp(options_body))
  expect_output(f <- fields("macro/x/"), "size_class\\s+choice \\(required\\) \\[choices\\]")
  expect_equal(f, c("id", "size_class", "lifestage"))
})

test_that("fields() falls back to the first record when OPTIONS gives nothing", {
  local_clean_env()
  api <- local_api(function(req) {
    if (req_method_of(req) == "OPTIONS") return(json_resp(list(), 405L))
    json_resp(list(count = 1, results = list(list(id = 1, name = "x"))))
  })
  expect_output(f <- fields("x/"), "name")
  expect_equal(f, c("id", "name"))
  expect_match(api$calls[[2]]$url, "page_size=1")
})

test_that("choices() returns a lookup table and coerces whole-number codes", {
  local_clean_env()
  local_api(function(req) json_resp(options_body))

  capture.output(out <- choices("macro/x/", field = "size_class"))
  expect_equal(out$field, c("size_class", "size_class"))
  expect_equal(out$value, 1:2)
  expect_equal(out$label, c("< 2 mm", "2-7 mm"))

  capture.output(all <- choices("macro/x/"))
  expect_type(all$value, "character") # "L" can't be an integer
  expect_equal(nrow(all), 3)

  expect_message(capture.output(choices("macro/x/", field = "id")), "Not a choice field: id")
})

test_that("test_connection() stops after a network failure (regression)", {
  local_clean_env()
  withr::local_options(cramerdb.token = "tok")
  api <- local_api(function(req) stop("could not resolve host"))
  expect_message(capture.output(ok <- test_connection()), "Cannot reach API server")
  expect_false(ok)
  expect_length(api$calls, 1)
})

test_that("test_connection() passes with a valid token", {
  local_clean_env()
  withr::local_options(cramerdb.token = "tok")
  local_api(function(req) json_resp(list(authenticated = TRUE, user = "me")))
  expect_output(ok <- test_connection(), "Connection test passed")
  expect_true(ok)
})

test_that(".parse_description_version reads the Version field", {
  expect_equal(.parse_description_version("Package: x\nVersion: 1.2.3\n"), package_version("1.2.3"))
  expect_null(.parse_description_version("nothing here"))
})
