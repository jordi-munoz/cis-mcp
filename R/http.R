# Network access, kept to four functions so that tests can replace them.
#
# Requests go to the CIS, and to the site of cislongitudinal, at one per second on
# average, with bursts of up to ten, under the server's own name.
# If the CIS answers with a challenge or a refusal, the request stops there:
# the server never solves a challenge or presents itself as a browser. If a site
# says that there are too many requests, it gets no more for some minutes.

ALLOWED_HOSTS <- c(CIS_HOST, MERGED_HOST)

.http <- new.env(parent = emptyenv())
.http$paused <- list()

PAUSE_SECONDS <- 900

http_request <- function(url, timeout = http_timeout()) {
  if (!startsWith(url, "https://") || !url_host(url) %in% ALLOWED_HOSTS) {
    stop("Refusing to contact an unexpected address: ", url, call. = FALSE)
  }
  check_pause(url_host(url))
  req <- httr2::request(url)
  req <- httr2::req_user_agent(req, paste0("cis-mcp/", utils::packageVersion("cismcp"), " (R package)"))
  req <- httr2::req_headers(req, "Accept-Language" = "es-ES")
  req <- httr2::req_error(req, is_error = function(resp) FALSE)
  req <- httr2::req_throttle(req, capacity = 10, fill_time_s = 10, realm = url_host(url))
  httr2::req_timeout(req, timeout)
}

url_host <- function(url) tolower(sub("^https?://([^/?#]+).*$", "\\1", url))

site_name <- function(host) if (identical(host, CIS_HOST)) "the CIS" else host

check_pause <- function(host) {
  until <- .http$paused[[host]]
  if (!is.null(until) && Sys.time() < until) {
    blocked(
      paste(
        "The website of %s said that there were too many requests. The server will not send it any more until %s.",
        "Tell the user, and do not retry before."
      ),
      site_name(host), format(until, "%H:%M")
    )
  }
}

http_perform <- function(req, ...) {
  host <- url_host(req$url)
  resp <- tryCatch(httr2::req_perform(req, ...), error = function(e) {
    stop("Could not reach ", site_name(host), ": ", conditionMessage(e), call. = FALSE)
  })
  # A redirect must not lead to another site.
  if (!identical(url_host(httr2::resp_url(resp)), host)) {
    stop("The website of ", site_name(host), " redirected to an unexpected address: ", httr2::resp_url(resp), call. = FALSE)
  }
  if (httr2::resp_status(resp) == 429) {
    wait <- tryCatch(httr2::resp_retry_after(resp), error = function(e) NA)
    .http$paused[[host]] <- Sys.time() + max(PAUSE_SECONDS, wait, na.rm = TRUE)
    check_pause(host)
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
    stop("The website refused the request (HTTP 403), and the server does not insist.", call. = FALSE)
  }
  # Not every site declares the type of its JSON files, so the content decides.
  body <- if (status == 200) tryCatch(httr2::resp_body_json(resp, check_type = FALSE, simplifyVector = FALSE), error = function(e) NULL)
  if (!is.list(body)) {
    stop("The website did not answer as expected (HTTP ", status, ").", call. = FALSE)
  }
  body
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
