# Mock that gives the responses one after the other, and counts the requests
mockSequence = function(log, responses) {
  function(req) {
    log$n = (log$n %||% 0) + 1
    out = responses[[log$n]]
    if (inherits(out, "condition")) stop(out)
    out
  }
}
errorResponse = function(status, headers = list()) {
  httr2::response_json(status_code = status, headers = headers, body = list(message = "Try later."))
}
ok = function() httr2::response_json(body = list(id = 1))
noConnection = structure(
  class = c("httr2_failure", "httr2_error", "rlang_error", "error", "condition"),
  list(message = "Connection was reset", call = NULL)
)
url = paste0(base, "/api/records/1")

test_that("requests are tried again after passing errors", {
  skip_if_not_installed("httr2")
  waited = numeric(0)
  local_mocked_bindings(.zenodoWait = function(seconds) waited <<- c(waited, seconds))

  log = new.env()
  httr2::local_mocked_responses(mockSequence(log, list(noConnection, errorResponse(503), ok())))
  expect_message(
    expect_message(result <- birdscanR:::.zenodoRequest(url, NULL), "no connection.*in 2 s \\(1 of 3\\)"),
    "HTTP 503.*in 10 s \\(2 of 3\\)"
  )
  expect_identical(result$id, 1L)
  expect_identical(waited, c(2, 10))

  # Gives up after 3 new tries, with the original error
  log = new.env()
  httr2::local_mocked_responses(mockSequence(log, rep(list(errorResponse(502)), 5)))
  expect_error(suppressMessages(birdscanR:::.zenodoRequest(url, NULL)), "502.*Try later", class = "httr2_http_502")
  expect_identical(log$n, 4)

  # Waits as long as Zenodo asks for, unless that is very long
  waited = numeric(0)
  log = new.env()
  httr2::local_mocked_responses(mockSequence(log, list(
    errorResponse(429, list("Retry-After" = "60")), errorResponse(429, list("Retry-After" = "3600"))
  )))
  expect_error(suppressMessages(birdscanR:::.zenodoRequest(url, NULL)), class = "httr2_http_429")
  expect_identical(waited, 60)
})

test_that("other errors, and requests that may have been carried out, are not tried again", {
  skip_if_not_installed("httr2")
  local_mocked_bindings(.zenodoWait = function(seconds) NULL)
  tries = function(method, response) {
    log = new.env()
    httr2::local_mocked_responses(mockSequence(log, list(response, ok())))
    suppressMessages(try(birdscanR:::.zenodoRequest(url, NULL, method = method), silent = TRUE))
    log$n
  }
  expect_identical(tries("GET", errorResponse(400)), 1)
  expect_identical(tries("GET", errorResponse(404)), 1)
  expect_identical(tries("POST", errorResponse(504)), 1)
  expect_identical(tries("POST", noConnection), 1)
  expect_identical(tries("DELETE", noConnection), 1)
  expect_identical(tries("PUT", noConnection), 2)
  expect_identical(tries("POST", errorResponse(429)), 2)
})

test_that("downloads only replace a file when they are complete", {
  skip_if_not_installed("httr2")
  dir = withr::local_tempdir()
  path = file.path(dir, "data.csv")
  source = withr::local_tempfile()
  writeLines("complete", source)
  checksum = paste0("md5:", unname(tools::md5sum(source)))
  writeLines("old", path)

  local_mocked_bindings(.zenodoPerform = function(req, path) writeLines("comp", path))
  expect_error(birdscanR:::.zenodoDownload(url, NULL, path, checksum), "incomplete or damaged")
  expect_identical(readLines(path), "old")

  local_mocked_bindings(.zenodoPerform = function(req, path) {
    writeLines("comp", path)
    stop("Connection was reset")
  })
  expect_error(birdscanR:::.zenodoDownload(url, NULL, path, checksum), "Connection was reset")
  expect_identical(readLines(path), "old")

  local_mocked_bindings(.zenodoPerform = function(req, path) file.copy(source, path))
  birdscanR:::.zenodoDownload(url, NULL, path, checksum)
  expect_identical(readLines(path), "complete")
  expect_identical(list.files(dir), "data.csv")

  expect_true(birdscanR:::.hasZenodoChecksum(path, checksum))
  expect_true(birdscanR:::.hasZenodoChecksum(path, sub("md5:", "", checksum)))
  expect_false(birdscanR:::.hasZenodoChecksum(path, NULL))
  expect_false(birdscanR:::.hasZenodoChecksum(file.path(dir, "missing.csv"), checksum))
})
