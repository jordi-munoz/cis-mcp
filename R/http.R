# Network access, kept to four functions so that tests can replace them.
#
# Requests go to the CIS at one per second on average, with bursts of up to ten,
# under the server's own name.
# If the CIS answers with a challenge or a refusal, the request stops there:
# the server never solves a challenge or presents itself as a browser.

http_request <- function(url, timeout = http_timeout()) {
  if (!startsWith(url, "https://") || !identical(url_host(url), CIS_HOST)) {
    stop("Refusing to contact an unexpected address: ", url, call. = FALSE)
  }
  req <- httr2::request(url)
  req <- httr2::req_user_agent(req, paste0("cis-mcp/", utils::packageVersion("cismcp"), " (R package)"))
  req <- httr2::req_headers(req, "Accept-Language" = "es-ES")
  req <- httr2::req_error(req, is_error = function(resp) FALSE)
  req <- httr2::req_throttle(req, capacity = 10, fill_time_s = 10, realm = CIS_HOST)
  httr2::req_timeout(req, timeout)
}

url_host <- function(url) tolower(sub("^https?://([^/?#]+).*$", "\\1", url))

http_perform <- function(req, ...) {
  tryCatch(httr2::req_perform(req, ...), error = function(e) {
    stop("Could not reach the CIS: ", conditionMessage(e), call. = FALSE)
  }) |> check_final_host()
}

# A redirect must not lead to another site.
check_final_host <- function(resp) {
  if (!identical(url_host(httr2::resp_url(resp)), CIS_HOST)) {
    stop("The CIS website redirected to an unexpected address: ", httr2::resp_url(resp), call. = FALSE)
  }
  resp
}

# GET a JSON resource; returns the parsed body, or NULL if it does not exist.
http_get_json <- function(url, query = list()) {
  req <- httr2::req_url_query(http_request(url), !!!query)
  read_json(http_perform(httr2::req_headers(req, Accept = "application/json")))
}

# POST a search to the API; returns the parsed body.
http_post_json <- function(url, body) {
  req <- httr2::req_body_json(http_request(url), body)
  read_json(http_perform(httr2::req_headers(req, Accept = "application/json")))
}

read_json <- function(resp) {
  status <- httr2::resp_status(resp)
  if (status == 404) {
    return(NULL)
  }
  if (status == 403) {
    stop("The CIS website refused the request (HTTP 403), and the server does not insist.", call. = FALSE)
  }
  if (status != 200 || !grepl("json", httr2::resp_content_type(resp) %||% "", fixed = TRUE)) {
    stop("The CIS API did not answer as expected (HTTP ", status, ").", call. = FALSE)
  }
  httr2::resp_body_json(resp, simplifyVector = FALSE)
}

# GET a web page: its status and text.
http_get_page <- function(url) {
  resp <- http_perform(http_request(url))
  list(status = httr2::resp_status(resp), text = httr2::resp_body_string(resp, encoding = "UTF-8"))
}

# Download a file to `path`: its status.
http_download <- function(url, path) {
  # curl aborts as soon as the size is known to exceed the limit.
  req <- httr2::req_options(http_request(url, download_timeout()), maxfilesize_large = max_download_bytes())
  resp <- http_perform(req, path = path)
  list(status = httr2::resp_status(resp))
}
