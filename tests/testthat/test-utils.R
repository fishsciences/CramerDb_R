test_that(".normalize_url prepends base_url to relative paths", {
  base <- "https://api.example.com/rest/"
  expect_equal(.normalize_url("seine/event/", base), "https://api.example.com/rest/seine/event/")
  expect_equal(.normalize_url("/seine/event/", base), "https://api.example.com/rest/seine/event/")
  expect_equal(.normalize_url("seine/event/", "https://api.example.com/rest"),
               "https://api.example.com/rest/seine/event/")
})

test_that(".normalize_url leaves absolute URLs alone", {
  expect_equal(.normalize_url("https://other.org/x/", "https://api.example.com/rest/"),
               "https://other.org/x/")
  expect_equal(.normalize_url("http://other.org/x", "https://api.example.com/rest/"),
               "http://other.org/x")
})

test_that(".build_endpoint_url handles NULL, empty and slashed paths", {
  base <- "https://api.example.com/rest"
  expect_equal(.build_endpoint_url(base), "https://api.example.com/rest/")
  expect_equal(.build_endpoint_url(base, ""), "https://api.example.com/rest/")
  expect_equal(.build_endpoint_url(base, "seine"), "https://api.example.com/rest/seine/")
  expect_equal(.build_endpoint_url(base, "/seine/event/"), "https://api.example.com/rest/seine/event/")
})

test_that(".join_url builds detail URLs and encodes ids", {
  expect_equal(.join_url("https://a.org/x/", 5), "https://a.org/x/5/")
  expect_equal(.join_url("https://a.org/x", "abc"), "https://a.org/x/abc/")
  expect_equal(.join_url("https://a.org/x/", "a b/c"), "https://a.org/x/a%20b%2Fc/")
})

test_that(".prepare_query collapses vectors to CSV", {
  q <- .prepare_query(list(a = 1, b = c("x", "y"), c = "z"))
  expect_equal(q, list(a = 1, b = "x,y", c = "z"))
})

test_that(".has_query_param detects parameters case-insensitively", {
  expect_true(.has_query_param("https://a.org/?labels=1", "labels"))
  expect_true(.has_query_param("https://a.org/?x=1&LABELS=0", "labels"))
  expect_true(.has_query_param("https://a.org/?labels", "labels"))
  expect_false(.has_query_param("https://a.org/?mylabels=1", "labels"))
  expect_false(.has_query_param("https://a.org/", "labels"))
})

test_that(".chunk_indices covers edge cases", {
  expect_equal(.chunk_indices(0, 5), list())
  expect_equal(.chunk_indices(3, 10), list(1:3))
  expect_equal(.chunk_indices(5, 2), list(1:2, 3:4, 5L))
})
