# How the server presents itself, and the only site it talks to. Requests are
# built or answered by httr2's mocks: nothing leaves the computer.

test_that("only the CIS's site is contacted, over HTTPS", {
  bad <- c(
    "http://www.cis.es/x", "https://cis.es/x", "https://www.cis.es.example.com/x",
    "https://example.com/?https://www.cis.es/", "https://user@www.cis.es/x", "https://www.cis.es:8443/x"
  )
  for (url in bad) expect_error(http_request(url), "unexpected address")
  expect_s3_class(http_request("https://www.cis.es/estudios"), "httr2_request")
})

test_that("requests carry the server's own name and nothing about the user", {
  req <- http_request("https://www.cis.es/estudios")
  expect_match(req$options$useragent, "^cis-mcp/[0-9.]+ \\(R package\\)$")
  expect_no_match(req$options$useragent, "Mozilla|@|http")
  expect_named(req$headers, "Accept-Language")
})

test_that("answers are read, and errors and redirects to other sites stop", {
  answer <- function(...) function(req) httr2::response(url = req$url, ...)
  json <- list("Content-Type" = "application/json")
  httr2::with_mocked_responses(answer(200, headers = json, body = charToRaw("{\"code\":\"1\"}")), {
    expect_equal(http_get_json(paste0(API_URL, "/surveys/1"), list(nestedFields = "documents"))$code, "1")
  })
  # The site of cislongitudinal does not declare that its description is JSON.
  binary <- answer(200, headers = list("Content-Type" = "application/octet-stream"), body = charToRaw("{\"version\":\"v1\"}"))
  httr2::with_mocked_responses(binary, expect_equal(http_get_json(MERGED_MANIFEST_URL)$version, "v1"))
  httr2::with_mocked_responses(answer(403), expect_error(http_get_json(API_URL), "refused the request.*does not insist"))
  httr2::with_mocked_responses(answer(404), expect_null(http_get_json(API_URL)))
  httr2::with_mocked_responses(answer(500), expect_error(http_get_json(API_URL), "HTTP 500"))
  httr2::with_mocked_responses(answer(200, headers = list("Content-Type" = "text/html"), body = charToRaw("<html>")), {
    expect_error(http_get_json(API_URL), "did not answer as expected")
    expect_equal(http_get_page("https://www.cis.es/estudios"), list(status = 200L, text = "<html>"))
  })
  httr2::with_mocked_responses(answer(403, body = charToRaw("no")), {
    expect_equal(http_get_page("https://www.cis.es/estudios")$status, 403)
    expect_equal(http_download("https://www.cis.es/documents/1", tempfile())$status, 403)
  })
  elsewhere <- function(req) httr2::response(200, url = "https://example.com/login")
  httr2::with_mocked_responses(elsewhere, expect_error(http_get_page("https://www.cis.es/estudios"), "redirected"))
  httr2::with_mocked_responses(function(req) stop("sin red"), expect_error(http_get_page("https://www.cis.es/"), "Could not reach the CIS"))
})

test_that("searches are sent as JSON", {
  sent <- NULL
  httr2::with_mocked_responses(function(req) {
    sent <<- req
    httr2::response(200, url = req$url, headers = list("Content-Type" = "application/json"), body = charToRaw("{\"totalCount\":3}"))
  }, {
    expect_equal(http_post_json(paste0(API_URL, "/surveys/search"), list(search = "+voto", page = 1))$totalCount, 3)
  })
  expect_equal(sent$body$data, list(search = "+voto", page = 1))
  expect_match(sent$options$useragent, "^cis-mcp/")
})

test_that("a site that says there are too many requests gets no more for a while", {
  withr::defer(.http$paused <- list())
  asked <- 0
  busy <- function(req) {
    asked <<- asked + 1
    httr2::response(429, url = req$url)
  }
  httr2::with_mocked_responses(busy, {
    expect_error(http_get_json(API_URL), "^BLOCKED.*too many requests.*do not retry")
    expect_error(http_get_page("https://www.cis.es/estudios"), "^BLOCKED.*too many requests")
  })
  expect_equal(asked, 1)
  # The other site is not affected, and the pause ends.
  expect_s3_class(http_request(MERGED_MANIFEST_URL), "httr2_request")
  .http$paused[[CIS_HOST]] <- Sys.time() - 1
  expect_s3_class(http_request(API_URL), "httr2_request")
})

test_that("a redirect from one of the sites to the other stops too", {
  other <- function(req) httr2::response(200, url = API_URL)
  httr2::with_mocked_responses(other, expect_error(http_get_json(MERGED_MANIFEST_URL), "redirected to an unexpected"))
})
