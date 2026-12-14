#' Count requests that matched stubs
#'
#' Get the number of requests that matched a stub, for one stub
#' (`request_count()`) or for every stub in the stub registry
#' (`request_counts()`). Useful for asserting how many requests were made
#' in a test.
#'
#' @export
#' @param stub an object of class `StubbedRequest`, as returned by
#' [stub_request()]. default: [last_stub()], the last stub created
#' @param quiet (logical) suppress printing? default: `FALSE`
#' @return
#' `request_count()` returns an integer: the number of requests that matched
#' `stub`. By default the count is printed along with a description of the
#' stub, and returned invisibly.
#'
#' `request_counts()` returns a data frame with one row per stub, in the order
#' the stubs were created, and columns:
#' * `count` (integer) number of requests that matched the stub
#' * `stub` (character) description of the stub, from `stub$to_s()`
#'
#' By default a summary is printed and the data frame is returned invisibly.
#' If there are no stubs the data frame has zero rows (and, unless
#' `quiet = TRUE`, a message is printed).
#'
#' For both functions, if `quiet = TRUE` nothing is printed and the result is
#' returned visibly.
#' @details A request is counted against every stub that it matches. If more
#' than one registered stub matches a request, each of them is counted, even
#' though only the first matching stub is used to build the response. So
#' don't add up counts across stubs and expect the total number of requests;
#' see the catch-all stub use case below for that.
#'
#' The count lives on the stub, so removing the stub (e.g., with
#' [remove_request_stub()] or [stub_registry_clear()]) discards its count.
#' [request_registry_clear()] does not reset stub counts. If a stub outlives a
#' `test_that()` block its count carries over, so clear stubs at the start
#' or end of each test (e.g., [stub_registry_clear()] or [webmockr_reset()]).
#'
#' Requests are only counted while \pkg{webmockr} is enabled, and requests
#' that match no stub are not counted by these functions. To inspect those
#' use [request_registry_filter()] or [last_request()].
#'
#' `request_registry_filter()` also returns counts, but per unique request
#' and regardless of stubs.
#'
#' @section Use cases:
#' The printed output is handy interactively. Use `quiet = TRUE` when you
#' want to use the result in code, e.g., in a test.
#'
#' **Assert how many requests a stub received**
#'
#' ```
#' stub <- stub_request("get", "https://api.example.com/users")
#' fetch_users_twice()
#' expect_equal(request_count(stub, quiet = TRUE), 2L)
#' ```
#'
#' This also covers the "not called" case: a count of `0L` checks that,
#' for example, a cache hit or a feature flag avoided the request.
#'
#' **Verify retry logic**
#'
#' Each attempt a retry loop makes hits the stub, so the count shows how
#' many attempts were actually made. This works with [to_return()],
#' [to_timeout()] and [to_raise()].
#'
#' ```
#' stub <- stub_request("get", "https://api.example.com/flaky") %>%
#'   to_return(status = 503, times = 2) %>%
#'   to_return(status = 200, body = "ok")
#' my_client_with_retries()
#' expect_equal(request_count(stub, quiet = TRUE), 3L)
#' ```
#'
#' **Count all requests with a catch-all stub**
#'
#' Because every matching stub is counted, a stub that matches everything
#' gives the total number of requests, whatever other stubs exist.
#'
#' ```
#' all <- stub_request("any", uri_regex = ".+")
#' run_workflow()
#' expect_equal(request_count(all, quiet = TRUE), 5L)
#' ```
#'
#' **Check that every stub was used**
#'
#' A stub that never matches usually means the code under test stopped making
#' a request, or the stub is wrong.
#'
#' ```
#' run_workflow()
#' expect_true(all(request_counts(quiet = TRUE)$count > 0))
#' ```
#'
#' **Check the distribution across endpoints**
#'
#' Useful for pagination, batching and fan-out code, e.g., one list request,
#' ten detail requests, and no deletes.
#'
#' ```
#' expect_equal(request_counts(quiet = TRUE)$count, c(1L, 10L, 0L))
#' ```
#'
#' **Outside of tests**
#'
#' Call `request_counts()` at the end of a script, or from `browser()`, to see
#' which stubs matched and which did not, e.g., to check caching or
#' rate limiting.
#'
#' @seealso [last_stub()], [stub_registry()], [request_registry_filter()],
#' [last_request()]
#' @examplesIf interactive()
#' library(crul)
#' enable(adapter = "crul", quiet = TRUE)
#'
#' stub1 <- stub_request("get", "https://hb.cran.dev/get")
#' stub2 <- stub_request("post", "https://hb.cran.dev/post")
#'
#' # no requests made yet
#' request_count(stub1)
#'
#' x <- crul::HttpClient$new(url = "https://hb.cran.dev")
#' x$get("get")
#' x$get("get")
#' x$post("post")
#'
#' # one stub
#' request_count(stub1)
#'
#' # the default is the last stub created
#' request_count()
#'
#' # all stubs
#' request_counts()
#'
#' # use the results in code, without printing
#' request_count(stub1, quiet = TRUE)
#' res <- request_counts(quiet = TRUE)
#' res$count
#'
#' # a catch-all stub counts every request, alongside other stubs
#' all <- stub_request("any", uri_regex = ".+")
#' x$get("get")
#' x$post("post")
#' request_count(all)
#' request_counts()
#'
#' # cleanup
#' disable(quiet = TRUE)
#' stub_registry_clear()
#' request_registry_clear()
request_count <- function(stub = last_stub(), quiet = FALSE) {
  assert_quiet(quiet)
  if (is_null(stub)) {
    cli_abort(c(
      "No stubs found",
      "i" = "Create one with {.fn stub_request}, or pass a stub to {.arg stub}"
    ))
  }
  assert_is(stub, "StubbedRequest")

  n <- as.integer(stub$counter$count())
  if (quiet) {
    return(n)
  }
  desc <- stub$to_s()
  cli_alert_info("{.strong {n}} --- {desc}")
  invisible(n)
}

#' @export
#' @rdname request_count
request_counts <- function(quiet = FALSE) {
  assert_quiet(quiet)
  stubs <- webmockr_stub_registry$request_stubs
  counts <- vapply(stubs, function(z) as.integer(z$counter$count()), 1L)
  descs <- vapply(stubs, function(z) z$to_s(), "")
  out <- data.frame(
    count = unname(counts),
    stub = unname(descs),
    stringsAsFactors = FALSE
  )

  if (quiet) {
    return(out)
  }

  if (!length(stubs)) {
    cli_alert_info("No stubs found")
    return(invisible(out))
  }

  header <- cli::style_bold(cli::style_underline("count --- stub"))
  cli_text("{header}")
  for (i in seq_along(stubs)) {
    n <- out$count[i]
    desc <- out$stub[i]
    cli_alert_info("{.strong {n}} --- {desc}")
  }
  invisible(out)
}

assert_quiet <- function(x, arg = caller_arg(x)) {
  if (!(is.logical(x) && length(x) == 1 && !is.na(x))) {
    msg <- format_error("{.arg {arg}} must be {.code TRUE} or {.code FALSE}")
    webmockr_abort(msg)
  }
}
