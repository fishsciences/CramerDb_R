test_that("get_token() prefers options, then keyring, then env var", {
  local_clean_env()
  expect_null(get_token())

  withr::local_envvar(CRAMERDB_TOKEN = "from-env")
  expect_equal(get_token(), "from-env")

  local_mocked_bindings(.has_keyring = function() TRUE,
                        .get_token_from_keyring = function() "from-keyring")
  expect_equal(get_token(), "from-keyring")

  withr::local_options(cramerdb.token = "from-option")
  expect_equal(get_token(), "from-option")
})

test_that("get_token(error_if_missing = TRUE) errors with guidance", {
  local_clean_env()
  expect_error(get_token(error_if_missing = TRUE), "set_token")
})

test_that("set_token() validates input and stores session token", {
  local_clean_env()
  expect_error(set_token(""), "non-empty")
  expect_error(set_token(c("a", "b")), "non-empty")
  suppressMessages(expect_message(set_token("abc", persist = TRUE), "keyring"))
  expect_equal(get_token(), "abc")
  suppressMessages(clear_token())
  expect_null(get_token())
})

test_that(".auth_headers() adds the stored token but never overrides a supplied one", {
  local_clean_env()
  expect_equal(.auth_headers(list()), list())

  withr::local_options(cramerdb.token = "tok")
  expect_equal(.auth_headers(list()), list(Authorization = "Token tok"))
  expect_equal(.auth_headers(list(Authorization = "Token other")),
               list(Authorization = "Token other"))
})
