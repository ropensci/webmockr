test_that("request_count: new stub has zero calls", {
  stub_registry_clear()
  stub <- stub_request("get", "https://example.com/a")

  expect_equal(suppressMessages(request_count(stub)), 0L)
})

test_that("request_count: counts matching requests (crul)", {
  skip_if_not_installed("crul")
  stub_registry_clear()
  request_registry_clear()
  enable(adapter = "crul", quiet = TRUE)

  stub <- stub_request("get", "https://example.com/a")
  cli <- crul::HttpClient$new(url = "https://example.com")

  cli$get("a")
  expect_equal(suppressMessages(request_count(stub)), 1L)

  cli$get("a")
  cli$get("a")
  expect_equal(suppressMessages(request_count(stub)), 3L)

  disable(quiet = TRUE)
  stub_registry_clear()
  request_registry_clear()
})

test_that("request_count: counts matching requests (httr)", {
  skip_if_not_installed("httr")
  stub_registry_clear()
  request_registry_clear()
  enable(adapter = "httr", quiet = TRUE)

  stub <- stub_request("get", "https://example.com/a")

  httr::GET("https://example.com/a")
  expect_equal(suppressMessages(request_count(stub)), 1L)

  disable(quiet = TRUE)
  stub_registry_clear()
  request_registry_clear()
})

test_that("request_count: counts matching requests (httr2)", {
  skip_if_not_installed("httr2")
  stub_registry_clear()
  request_registry_clear()
  enable(adapter = "httr2", quiet = TRUE)

  stub <- stub_request("get", "https://example.com/a")

  httr2::req_perform(httr2::request("https://example.com/a"))
  expect_equal(suppressMessages(request_count(stub)), 1L)

  disable(quiet = TRUE)
  stub_registry_clear()
  request_registry_clear()
})

test_that("request_count: only counts requests matching the stub", {
  skip_if_not_installed("crul")
  stub_registry_clear()
  request_registry_clear()
  enable(adapter = "crul", quiet = TRUE)

  stub_a <- stub_request("get", "https://example.com/a")
  stub_b <- stub_request("get", "https://example.com/b")
  cli <- crul::HttpClient$new(url = "https://example.com")

  cli$get("a")
  cli$get("a")
  cli$get("b")

  expect_equal(suppressMessages(request_count(stub_a)), 2L)
  expect_equal(suppressMessages(request_count(stub_b)), 1L)

  disable(quiet = TRUE)
  stub_registry_clear()
  request_registry_clear()
})

test_that("request_count: overlapping stubs are both counted", {
  skip_if_not_installed("crul")
  stub_registry_clear()
  request_registry_clear()
  enable(adapter = "crul", quiet = TRUE)

  stub_a <- stub_request("get", "https://example.com/a")
  stub_any <- stub_request("any", uri_regex = ".+")
  cli <- crul::HttpClient$new(url = "https://example.com")

  cli$get("a")

  expect_equal(suppressMessages(request_count(stub_a)), 1L)
  expect_equal(suppressMessages(request_count(stub_any)), 1L)

  disable(quiet = TRUE)
  stub_registry_clear()
  request_registry_clear()
})

test_that("request_count: defaults to the last stub created", {
  skip_if_not_installed("crul")
  stub_registry_clear()
  request_registry_clear()
  enable(adapter = "crul", quiet = TRUE)

  stub_request("get", "https://example.com/a")
  stub_request("get", "https://example.com/b")
  cli <- crul::HttpClient$new(url = "https://example.com")

  cli$get("b")
  cli$get("b")

  expect_equal(suppressMessages(request_count()), 2L)

  disable(quiet = TRUE)
  stub_registry_clear()
  request_registry_clear()
})

test_that("request_count: prints count and stub description, returns invisibly", {
  stub_registry_clear()
  stub <- stub_request("get", "https://example.com/a")

  expect_message(request_count(stub), "0 --- GET: https://example.com/a")
  expect_invisible(suppressMessages(request_count(stub)))
})

test_that("request_count: stubs with braces in their description print fine", {
  stub_registry_clear()
  stub <- stub_request("get", "https://example.com/{id}")

  expect_no_error(suppressMessages(request_count(stub)))
})

test_that("request_count: errors when there are no stubs", {
  stub_registry_clear()

  expect_error(request_count(), "No stubs found")
})

test_that("request_count: errors on non-stub input", {
  expect_error(request_count("a"), "must be of class")
  expect_error(request_count(mtcars), "must be of class")
})

test_that("request_count: count is dropped when stubs are cleared", {
  stub_registry_clear()
  stub <- stub_request("get", "https://example.com/a")
  stub_registry_clear()

  expect_error(request_count(), "No stubs found")
})

test_that("request_counts: no stubs gives message and empty data frame", {
  stub_registry_clear()

  expect_message(res <- request_counts(), "No stubs found")
  expect_s3_class(res, "data.frame")
  expect_equal(nrow(res), 0)
  expect_named(res, c("count", "stub"))
  expect_type(res$count, "integer")
})

test_that("request_counts: returns counts for all stubs in order", {
  skip_if_not_installed("crul")
  stub_registry_clear()
  request_registry_clear()
  enable(adapter = "crul", quiet = TRUE)

  stub_request("get", "https://example.com/a")
  stub_request("get", "https://example.com/b")
  stub_request("get", "https://example.com/c")
  cli <- crul::HttpClient$new(url = "https://example.com")

  cli$get("a")
  cli$get("a")
  cli$get("b")

  res <- suppressMessages(request_counts())
  expect_s3_class(res, "data.frame")
  expect_named(res, c("count", "stub"))
  expect_equal(res$count, c(2L, 1L, 0L))
  expect_match(res$stub[1], "example.com/a", fixed = TRUE)
  expect_match(res$stub[2], "example.com/b", fixed = TRUE)
  expect_match(res$stub[3], "example.com/c", fixed = TRUE)

  disable(quiet = TRUE)
  stub_registry_clear()
  request_registry_clear()
})

test_that("request_counts: prints header and a line per stub, returns invisibly", {
  stub_registry_clear()
  stub_request("get", "https://example.com/a")
  stub_request("post", "https://example.com/b")

  msgs <- capture_messages(request_counts())
  expect_match(msgs[1], "count --- stub")
  expect_match(msgs[2], "0 --- GET: https://example.com/a", fixed = TRUE)
  expect_match(msgs[3], "0 --- POST: https://example.com/b", fixed = TRUE)

  expect_invisible(suppressMessages(request_counts()))

  stub_registry_clear()
})

test_that("request_counts: agrees with request_count", {
  stub_registry_clear()
  stub <- stub_request("get", "https://example.com/a")

  res <- suppressMessages(request_counts())
  expect_equal(res$count, suppressMessages(request_count(stub)))

  stub_registry_clear()
})

test_that("request_counts: stubs with braces in their description print fine", {
  stub_registry_clear()
  stub_request("get", "https://example.com/{id}")

  expect_no_error(suppressMessages(request_counts()))

  stub_registry_clear()
})

test_that("request_count: quiet = TRUE prints nothing and returns count visibly", {
  stub_registry_clear()
  stub <- stub_request("get", "https://example.com/a")

  expect_no_message(res <- request_count(stub, quiet = TRUE))
  expect_equal(res, 0L)
  expect_visible(request_count(stub, quiet = TRUE))

  stub_registry_clear()
})

test_that("request_count: quiet = TRUE works with the default stub", {
  skip_if_not_installed("crul")
  stub_registry_clear()
  request_registry_clear()
  enable(adapter = "crul", quiet = TRUE)

  stub_request("get", "https://example.com/a")
  crul::HttpClient$new(url = "https://example.com")$get("a")

  expect_no_message(expect_equal(request_count(quiet = TRUE), 1L))

  disable(quiet = TRUE)
  stub_registry_clear()
  request_registry_clear()
})

test_that("request_count: quiet = TRUE still errors when there are no stubs", {
  stub_registry_clear()

  expect_error(request_count(quiet = TRUE), "No stubs found")
})

test_that("request_count: quiet must be TRUE or FALSE", {
  stub_registry_clear()
  stub <- stub_request("get", "https://example.com/a")

  expect_error(request_count(stub, quiet = "yes"), "must be")
  expect_error(request_count(stub, quiet = NA), "must be")
  expect_error(request_count(stub, quiet = c(TRUE, FALSE)), "must be")

  stub_registry_clear()
})

test_that("request_counts: quiet = TRUE prints nothing and returns df visibly", {
  stub_registry_clear()
  stub_request("get", "https://example.com/a")
  stub_request("post", "https://example.com/b")

  expect_no_message(res <- request_counts(quiet = TRUE))
  expect_s3_class(res, "data.frame")
  expect_equal(res$count, c(0L, 0L))
  expect_visible(request_counts(quiet = TRUE))

  stub_registry_clear()
})

test_that("request_counts: quiet = TRUE with no stubs is silent and empty", {
  stub_registry_clear()

  expect_no_message(res <- request_counts(quiet = TRUE))
  expect_equal(nrow(res), 0)
  expect_named(res, c("count", "stub"))
})

test_that("request_counts: quiet must be TRUE or FALSE", {
  expect_error(request_counts(quiet = "yes"), "must be")
  expect_error(request_counts(quiet = NULL), "must be")
})
