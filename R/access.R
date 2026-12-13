# Finding and downloading microdata.
#
# The catalogue API describes each study but, for its microdata, links to the
# study's web page, where a form asks for an email address and acceptance of
# the reuse conditions before offering the file. The address of the file is in
# the source of that page. Following opencis (Héctor Meleiro, GPL-3), this
# module reads it from there, with three limits:
#
# * The user must first accept the CIS's reuse conditions, once, by running
#   accept_cis_terms() in R. No MCP tool can do it on the user's behalf.
# * Requests carry the server's own name (see http.R).
# * If the CIS answers with a challenge or a refusal, the download stops and
#   the user is told how to get the file by hand.
#
# Files the user has downloaded (CIS_MCP_DATA_DIR) are used first and need
# none of this.

# -------------------------------------------------------- reuse conditions

# Change when the conditions below are reviewed against the CIS's website, so
# that users are asked again.
TERMS_VERSION <- "2026-12"

TERMS_SUMMARY <- c(
  "The CIS allows free reuse of its data, for commercial and non-commercial purposes, if you:",
  "  * cite the source: \"Origen de los datos: Centro de Investigaciones Sociol\u00f3gicas\";",
  "  * give the date of the last update of the data, when the original has one;",
  "  * do not distort the meaning of the information;",
  "  * do not suggest that the CIS takes part in, sponsors or supports your use of it.",
  "You are responsible for the use you make of the data.",
  "",
  "On its website the CIS also asks for an email address, for its statistics and to tell users about",
  "changes to a file. This package downloads files without that form: the CIS will not have your address",
  "and cannot notify you. To register, download the file from the study's page instead."
)

terms_file <- function() file.path(cache_dir(), "cis-terms.json")

#' Accept the CIS's conditions for the reuse of its data
#'
#' Needed once before the package downloads microdata. Run it yourself in R: it
#' shows the conditions and asks for confirmation. An AI assistant must not run
#' it for you. `revoke_cis_terms()` withdraws the acceptance; files already
#' downloaded are kept.
#'
#' @param accept `TRUE` accepts without asking, for use outside an interactive
#'   session.
#' @return `accept_cis_terms()` returns whether the conditions were accepted, and
#'   `revoke_cis_terms()` whether the record was removed, both invisibly.
#' @export
accept_cis_terms <- function(accept = NULL) {
  cat(TERMS_SUMMARY, "", paste("Full text:", TERMS_URL), "", sep = "\n")
  if (is.null(accept)) {
    if (!interactive()) {
      stop("Run this in an interactive R session, or pass accept = TRUE if you accept the conditions.", call. = FALSE)
    }
    accept <- tolower(trimws(readline("Do you accept these conditions? (yes/no) "))) %in% c("yes", "y", "si", "s\u00ed", "s")
  }
  if (!isTRUE(accept)) {
    cat("Not accepted. The server will use only files you download yourself.\n")
    return(invisible(FALSE))
  }
  dir.create(cache_dir(), recursive = TRUE, showWarnings = FALSE)
  record <- list(version = TERMS_VERSION, url = TERMS_URL, accepted_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
  writeLines(jsonlite::toJSON(record, auto_unbox = TRUE, pretty = TRUE), terms_file())
  cat("Accepted. Recorded in ", terms_file(), "\n", sep = "")
  invisible(TRUE)
}

#' @rdname accept_cis_terms
#' @export
revoke_cis_terms <- function() {
  unlink(terms_file())
  invisible(!file.exists(terms_file()))
}

terms_accepted <- function() {
  record <- tryCatch(jsonlite::fromJSON(terms_file()), error = function(e) NULL, warning = function(w) NULL)
  identical(record$version, TERMS_VERSION)
}

# ------------------------------------------------------- locating the file

by_hand <- function(page) {
  sprintf(
    paste(
      "The user can download the ZIP from %s, put it in a folder without changing its name, and set",
      "CIS_MCP_DATA_DIR to that folder."
    ),
    page %||% paste0("https://", CIS_HOST, "/es/estudios")
  )
}

# A page or file that stands between the server and the data. Nothing is
# solved, retried or disguised.
is_challenge <- function(status, text = "") {
  status %in% c(401, 403, 429, 503) ||
    any(grepl("__cis_antibot|captcha|cf-challenge|name\\s*=\\s*[\"']challenge[\"']", text, ignore.case = TRUE, perl = TRUE))
}

stop_at_challenge <- function(status, text, page) {
  if (is_challenge(status, text)) {
    blocked("The CIS website did not let the server through (HTTP %s), and the server does not try to get around it. %s", status, by_hand(page))
  }
}

is_document_url <- function(url) startsWith(url, paste0("https://", CIS_HOST, "/documents/"))

# Microdata files are called MD and the code, sometimes with a suffix: MD3505,
# MD3117_A, MD2739_mod, MD3088zip. A few studies also list the file of another
# study, which has other digits after "MD" and is left out.
own_file_pattern <- function(code) paste0("^MD0*", code, "([^0-9/][^/]*)?$")

latest_date <- function(texts) {
  dates <- unlist(regmatches(texts, gregexpr("[0-9]{2}/[0-9]{2}/[0-9]{4}", texts)))
  if (length(dates)) dates[which.max(as.Date(dates, "%d/%m/%Y"))]
}

# The study's microdata as the catalogue lists them: the study's page, or the
# file itself when the link is direct, and the date of the last update. NULL
# if none are published.
microdata_entry <- function(record) {
  entries <- Filter(function(d) grepl(own_file_pattern(record$code), d$name %||% "", ignore.case = TRUE), record$documents)
  if (!length(entries)) {
    return(NULL)
  }
  links <- vapply(entries, function(d) d$downloadURL %||% "", character(1))
  direct <- is_document_url(links)
  list(
    file = if (all(direct)) links[1],
    page = record$surveyURL,
    updated = latest_date(vapply(entries, function(d) d$description %||% "", character(1)))
  )
}

# The address of the ZIP in the source of the study's page, which offers one file
# even when the catalogue lists several. Only a file of this very study, on the
# CIS's own document store, is accepted.
zip_url_in_page <- function(html, code) {
  pattern <- paste0("https://", gsub(".", "[.]", CIS_HOST, fixed = TRUE), "/documents/[^\"'<>\\s]+")
  urls <- unique(regmatches(html, gregexpr(pattern, html, perl = TRUE))[[1]])
  urls <- gsub("&amp;", "&", urls, fixed = TRUE)
  urls <- urls[grepl(own_file_pattern(code), zip_name(urls), ignore.case = TRUE)]
  # The same file can appear with and without its version.
  urls <- urls[order(-nchar(urls))]
  urls[!duplicated(sub("[?#].*$", "", urls))]
}

# "MD3505.zip" in ".../MD3505.zip/<identifier>?version=1.1", or "" if not a ZIP.
zip_name <- function(url) {
  path <- sub("[?#].*$", "", url)
  ifelse(grepl("/[^/]+[.]zip(/[^/]*)?$", path, ignore.case = TRUE), sub("^.*/([^/]+[.]zip)(/[^/]*)?$", "\\1", path, ignore.case = TRUE), "")
}

microdata_url <- function(entry, code) {
  if (!is.null(entry$file)) {
    return(entry$file)
  }
  if (is.null(entry$page)) blocked("The catalogue gives no page for study %s. %s", code, by_hand(NULL))
  page <- http_get_page(entry$page)
  stop_at_challenge(page$status, page$text, entry$page)
  if (page$status != 200) blocked("The page of study %s answered HTTP %s. %s", code, page$status, by_hand(entry$page))
  urls <- zip_url_in_page(page$text, code)
  if (length(urls) != 1) {
    blocked("Found %d addresses for the microdata of study %s on its page instead of one. %s", length(urls), code, by_hand(entry$page))
  }
  urls
}

# ------------------------------------------------------ files on this computer

# A file the user has downloaded: MD3505.zip (or with the CIS's suffixes) or
# 3505.sav, in the data folder or a folder inside it.
user_file <- function(code) {
  dir <- data_dir()
  if (is.null(dir)) {
    return(NULL)
  }
  if (!dir.exists(dir)) blocked("The folder set in CIS_MCP_DATA_DIR does not exist: %s", dir)
  pattern <- sprintf("^((MD)?0*%s[.]sav|MD0*%s([^0-9].*)?[.]zip)$", code, code)
  files <- list.files(dir, pattern = pattern, recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  if (!length(files)) {
    return(NULL)
  }
  files[order(tolower(tools::file_ext(files)) != "sav", nchar(files))][1]
}

study_dir <- function(code) file.path(cache_dir(), "microdata", code)

read_meta <- function(code) {
  tryCatch(jsonlite::fromJSON(file.path(study_dir(code), "meta.json")), error = function(e) NULL, warning = function(w) NULL)
}

write_meta <- function(code, meta) {
  meta <- Filter(Negate(is.null), meta)
  json <- jsonlite::toJSON(meta, auto_unbox = TRUE, pretty = TRUE, digits = NA)
  writeLines(enc2utf8(as.character(json)), file.path(study_dir(code), "meta.json"), useBytes = TRUE)
}

# A ZIP of the user's own is extracted once, into a folder named after its
# path, size and date, so that a newer file is never mistaken for an old one.
extract_own_zip <- function(zip, code) {
  info <- file.info(zip)
  key <- substr(digest::digest(list(normalizePath(zip), info$size, as.numeric(info$mtime))), 1, 10)
  dir <- file.path(study_dir(code), paste0("own-", key))
  done <- list.files(dir, pattern = "\\.sav$", full.names = TRUE, ignore.case = TRUE)
  if (length(done)) done[1] else extract_sav(zip, dir)
}

# The contents of a ZIP, or NULL if it cannot be read: its path, and the names
# and sizes of its members.
#
# Some CIS archives have accented names in the encoding of old Windows
# computers, which R cannot extract. They are read from a temporary copy with
# "_" for each of those characters; names keep their length, so the rest of the
# archive does not change.
open_zip <- function(path, dir) {
  read <- function(path) tryCatch(utils::unzip(path, list = TRUE), error = function(e) NULL, warning = function(w) NULL)
  listing <- read(path)
  bad <- if (!is.null(listing)) listing$Name[!validUTF8(listing$Name)]
  if (length(bad)) {
    bytes <- readBin(path, "raw", file.size(path))
    for (name in lapply(bad, charToRaw)) {
      high <- which(name > as.raw(0x7f))
      for (at in grepRaw(name, bytes, fixed = TRUE, all = TRUE)) bytes[at - 1 + high] <- charToRaw("_")
    }
    path <- tempfile("names", tmpdir = dir, fileext = ".zip")
    writeBin(bytes, path)
    listing <- read(path)
  }
  if (!is.null(listing)) list(path = path, members = listing$Name, sizes = listing$Length)
}

# Extract the only .sav file of a CIS archive. Members are written by their
# base name, whatever path the archive gives them, and the size they declare is
# checked first. Without one, the raw data file is converted.
extract_sav <- function(zip, target_dir) {
  tmp <- tempfile("zip")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  archive <- open_zip(zip, tmp)
  if (is.null(archive)) blocked("%s is not a readable ZIP file.", basename(zip))
  members <- archive$members
  sav <- members[grepl("\\.sav$", members, ignore.case = TRUE)]
  if (!length(sav)) {
    converted <- convert_raw(archive, target_dir)
    if (!is.null(converted)) {
      return(converted)
    }
  }
  if (length(sav) != 1) {
    blocked(
      paste(
        "The archive %s has %s .sav file, so the server cannot choose one. It contains: %s.",
        "The user can extract the right file, name it <study code>.sav and put it in the CIS_MCP_DATA_DIR folder."
      ), basename(zip),
      if (length(sav)) "more than one" else "no", paste(utils::head(basename(members), 15), collapse = ", ")
    )
  }
  if (archive$sizes[members == sav] > 10 * max_download_bytes()) {
    blocked("The file %s inside %s is too large to extract.", basename(sav), basename(zip))
  }
  dir.create(target_dir, recursive = TRUE, showWarnings = FALSE)
  out <- utils::unzip(archive$path, files = sav, exdir = target_dir, junkpaths = TRUE, overwrite = TRUE)
  if (length(out) != 1 || !file.exists(out)) blocked("Could not extract %s.", basename(sav))
  file.path(target_dir, basename(out))
}

# Download a study's ZIP, check it and keep only the .sav file.
download_microdata <- function(code, record, entry) {
  url <- microdata_url(entry, code)
  dir <- study_dir(code)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(pattern = ".part-", tmpdir = dir, fileext = ".zip")
  on.exit(unlink(tmp), add = TRUE)
  result <- http_download(url, tmp)
  start <- if (file.exists(tmp)) readBin(tmp, "raw", 4) else raw()
  if (result$status != 200 || !identical(start[1:2], charToRaw("PK"))) {
    text <- if (length(start)) rawToChar(Filter(function(b) b != 0, readBin(tmp, "raw", 50000))) else ""
    stop_at_challenge(result$status, text, entry$page)
    blocked("The CIS did not return a ZIP file for study %s (HTTP %s). %s", code, result$status, by_hand(entry$page))
  }
  if (file.size(tmp) > max_download_bytes()) {
    stop(sprintf("The file exceeds the download limit of %d MB.", max_download_bytes() %/% 1024^2), call. = FALSE)
  }
  sav <- extract_sav(tmp, dir)
  write_meta(code, list(
    title = record$title, file = basename(sav), archive = zip_name(url), url = entry$page %||% url, updated = entry$updated,
    checked_at = as.numeric(Sys.time())
  ))
  invisible(sav)
}

# The study's .sav file: the user's own copy, the one in the cache, or a new
# download.
locate_microdata <- function(code) {
  own <- user_file(code)
  if (!is.null(own)) {
    path <- if (tolower(tools::file_ext(own)) == "zip") extract_own_zip(own, code) else own
    return(list(path = path, url = basename(own), notes = "File downloaded by the user; its update date is not known to the server."))
  }
  meta <- read_meta(code)
  if (!is.null(meta$file) && file.exists(file.path(study_dir(code), meta$file))) {
    return(cached_microdata(code, meta))
  }
  if (!terms_accepted()) {
    blocked(
      paste(
        "The microdata of study %s are not on this computer. To let the server download files from the CIS, the",
        "user must read and accept the CIS's reuse conditions once, by running cismcp::accept_cis_terms() in R.",
        "Do not run it for them. %s"
      ), code, by_hand(NULL)
    )
  }
  record <- catalogue_record(code)
  entry <- microdata_entry(record)
  if (is.null(entry)) {
    blocked("The CIS publishes no microdata for study %s (%s).", code, record$title %||% "untitled")
  }
  download_microdata(code, record, entry)
  stored_file(code, read_meta(code))
}

stored_file <- function(code, meta, notes = character()) {
  path <- file.path(study_dir(code), meta$file)
  list(path = path, title = meta$title, url = meta$url, archive = meta$archive, updated = meta$updated, notes = notes)
}

# The CIS corrects published files, so a cached copy is checked against the
# date in the catalogue every microdata_refresh() seconds. If it cannot be
# checked or replaced, it is used with a note that says so.
cached_microdata <- function(code, meta) {
  if (as.numeric(Sys.time()) - (meta$checked_at %||% 0) < microdata_refresh()) {
    return(stored_file(code, meta))
  }
  entry <- tryCatch(microdata_entry(record <- catalogue_record(code)), error = function(e) NULL)
  if (is.null(entry)) {
    return(stored_file(code, meta, "Could not check whether the CIS has updated this file since it was downloaded."))
  }
  if (identical(entry$updated, meta$updated)) {
    meta$checked_at <- as.numeric(Sys.time())
    write_meta(code, meta)
    return(stored_file(code, meta))
  }
  outdated <- sprintf("The CIS updated this file on %s; this is an earlier copy. ", entry$updated %||% "an unknown date")
  if (!terms_accepted()) {
    needed <- "Downloading the new one needs cismcp::accept_cis_terms(), run by the user."
    return(stored_file(code, meta, paste0(outdated, needed)))
  }
  problem <- tryCatch(
    {
      download_microdata(code, record, entry)
      NULL
    },
    error = function(e) conditionMessage(e)
  )
  if (is.null(problem)) stored_file(code, read_meta(code)) else stored_file(code, meta, paste0(outdated, problem))
}

#' Load the microdata of a CIS study
#'
#' The file comes from the folder in the environment variable `CIS_MCP_DATA_DIR`
#' if it is there, and otherwise from the CIS, once [accept_cis_terms()] has been
#' run.
#'
#' @param code Code of the study, such as `"3505"`, or `"cislongitudinal"` for the
#'   file with the answers of more than 300 studies since 1984.
#' @return A dataset for [svy_frequencies()] and the other estimates.
#' @export
load_study <- function(code) {
  if (is_merged_id(code)) {
    return(load_merged())
  }
  code <- normalise_code(code)
  found <- locate_microdata(code)
  items <- .datasets$items
  cached <- items[[code]]
  if (!is.null(cached) && identical(cached$path, found$path) && identical(cached$mtime, file.mtime(found$path))) {
    .datasets$items <- c(items[code], items[setdiff(names(items), code)])
    return(cached)
  }
  ds <- read_microdata(found$path, "sav", code, found$title, found$url)
  ds$path <- found$path
  ds$updated <- found$updated
  ds$archive <- found$archive
  ds$notes <- c(ds$notes, if (endsWith(found$path, RAW_FILE_SUFFIX)) RAW_NOTE, found$notes)
  .datasets$items <- utils::head(c(stats::setNames(list(ds), code), items[setdiff(names(items), code)]), max_datasets())
  ds
}
