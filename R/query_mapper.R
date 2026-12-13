# query mapper for BodyPattern
#
# Converts a url-encoded query string (e.g., a form-encoded request body like
# "a=1&b[c]=two%20words") into a named list so that it can be compared to a
# list body pattern. Anything that isn't a query string is returned as is.
#
# This is a trimmed port of WebMock's QueryMapper
# (https://github.com/bblimke/webmock/blob/master/lib/webmock/util/query_mapper.rb)
# that only does what's needed for request bodies: the default "subscript"
# notation of `query_to_values()`.
query_mapper <- function(x) {
  if (is.null(x)) {
    return(NULL)
  }
  if (!is_query_string(x)) {
    return(x)
  }
  query_to_values(x)
}

is_query_string <- function(x) {
  is.character(x) &&
    length(x) == 1 &&
    !is.na(x) &&
    grepl("=", x, fixed = TRUE)
}

# "one=1&two[three]=4" -> list(one = "1", two = list(three = "4"))
#
# - `a[b][c]=1` makes nested lists
# - `a[]=1&a[]=2` and repeated keys (`a=1&a=2`, which is how R encodes a
#   vector in a form) make a character vector
# - a key without a value (`a`) gets the value ""
query_to_values <- function(query) {
  parts <- strsplit(query, "&", fixed = TRUE)[[1]]
  parts <- parts[nzchar(parts)]

  out <- list()
  for (part in parts) {
    # split on the first "=" only, as values can contain "="
    eq <- regexpr("=", part, fixed = TRUE)
    if (eq == -1) {
      key <- part
      value <- ""
    } else {
      key <- substr(part, 1, eq - 1)
      value <- substring(part, eq + 1)
    }
    key <- query_unescape(key)
    if (!nzchar(key)) {
      next
    }
    value <- query_unescape(gsub("+", " ", value, fixed = TRUE))

    pk <- parse_query_key(key)
    out <- fill_query_list(out, pk, value)
  }

  # like WebMock, only values are "dehashed", not the top level
  lapply(out, dehash)
}

query_unescape <- function(x) {
  if (!nzchar(x)) {
    return(x)
  }
  curl::curl_unescape(x)
}

# "a" -> "a"; "a[b][c]" -> c("a", "b", "c"); "a[b][]" -> c("a", "b")
# keys that don't fit this pattern (e.g., "[a]", "a[][b]") are kept as is
parse_query_key <- function(key) {
  flat <- key
  brackets <- regmatches(key, regexpr("(\\[[^\\[\\]]*\\])+$", key, perl = TRUE))
  if (length(brackets) == 0) {
    return(flat)
  }
  base <- substr(key, 1, nchar(key) - nchar(brackets))
  if (!nzchar(base)) {
    return(flat)
  }
  inner <- regmatches(
    brackets,
    gregexpr("\\[[^\\[\\]]*\\]", brackets, perl = TRUE)
  )[[1]]
  inner <- substr(inner, 2, nchar(inner) - 1)
  # a trailing [] just marks an array, values are collected by fill_query_list()
  if (inner[length(inner)] == "") {
    inner <- inner[-length(inner)]
  }
  if (any(!nzchar(inner))) {
    return(flat)
  }
  c(base, inner)
}

fill_query_list <- function(acc, path, value) {
  key <- path[1]
  if (length(path) == 1) {
    existing <- acc[[key]]
    if (!is.null(existing) && !is.list(existing)) {
      # repeated key, or key[]
      acc[[key]] <- c(existing, value)
    } else {
      acc[[key]] <- value
    }
    return(acc)
  }
  child <- acc[[key]]
  # if a plain value is in the way, as in x=5&x[a]=1, the nested one wins
  if (!is.list(child)) {
    child <- list()
  }
  acc[[key]] <- fill_query_list(child, path[-1], value)
  acc
}

# a list with keys that are all integers (from a[0]=x&a[1]=y) is an array
dehash <- function(x) {
  if (!is.list(x)) {
    return(x)
  }
  x <- lapply(x, dehash)
  nms <- names(x)
  if (length(x) > 0 && !is.null(nms) && all(grepl("^[0-9]+$", nms))) {
    x <- unname(x[order(as.integer(nms), nms)])
  }
  x
}
