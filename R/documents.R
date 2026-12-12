# Reading the documents of a study: questionnaire, technical sheet, results,
# crosstabs, vote estimate and notes. Adapted from ceo-mcp.

# Types, by the start of the name the CIS gives each document, in this order.
DOCUMENT_PATTERNS <- c(
  microdata = "^md[0-9]",
  vote_estimate = "estimaci",
  technical_sheet = "^ft",
  questionnaire = "^cues",
  crosstabs = "^(cru|es[0-9]+[a-z_]*cru)",
  tables = "^[0-9]+([-_][0-9]+)?[-_]multi",
  results = "^es?[0-9]",
  transcripts = "^cl[0-9]",
  note = "^nota",
  report = "^(im|icc|informe)"
)

DOCUMENT_ALIASES <- c(
  cuestionario = "questionnaire", "ficha tecnica" = "technical_sheet", resultados = "results", marginales = "results",
  cruces = "crosstabs", tabulaciones = "crosstabs", tablas = "tables", estimacion = "vote_estimate",
  "estimacion de voto" = "vote_estimate", nota = "note", informe = "report", transcripciones = "transcripts",
  microdatos = "microdata"
)

document_type <- function(name, description = "") {
  hit <- vapply(DOCUMENT_PATTERNS, grepl, logical(1), x = normalise_text(name), perl = TRUE)
  if (any(hit)) {
    return(names(DOCUMENT_PATTERNS)[which(hit)[1]])
  }
  words <- c("cuestionario", "ficha tecnica", "resultados")
  hit <- vapply(words, grepl, logical(1), x = normalise_text(description), fixed = TRUE)
  if (any(hit)) DOCUMENT_ALIASES[[words[which(hit)[1]]]] else "other"
}

# Names come with and without the extension ("cues3505", "Cues3580.pdf",
# "cues2283pdf"), so the address decides.
document_format <- function(url, mime = "") {
  path <- tolower(sub("[?#].*$", "", url))
  ext <- regmatches(path, regexpr("[.](pdf|html?|xlsx?|zip|docx?|csv)(?=/|$)", path, perl = TRUE))
  if (length(ext)) {
    return(sub("^htm$", "html", substring(ext, 2)))
  }
  if (grepl("pdf", mime, fixed = TRUE)) "pdf" else if (grepl("html", mime, fixed = TRUE)) "html" else "other"
}

study_documents <- function(record) {
  lapply(record$documents, function(d) {
    name <- d$name %||% ""
    url <- d$downloadURL %||% ""
    list(
      name = name, type = document_type(name, d$description %||% ""), format = document_format(url, d$mimeType %||% ""),
      # Pages that only link to other documents.
      links_page = grepl("enlace|mapa", normalise_text(name)),
      url = url, updated = d$updatedAt %||% ""
    )
  })
}

field_of <- function(documents, field, type = character(1)) vapply(documents, `[[`, type, field)

# Names without the differences between the catalogue ("es3505marpdf") and the
# file ("es3505mar.pdf").
plain_name <- function(x) gsub("[^a-z0-9]", "", normalise_text(x))

# The document with a name, or the main one of a type: not a page of links, PDF
# before HTML, and the shortest name, since longer ones are for subsamples.
pick_document <- function(documents, wanted) {
  names <- field_of(documents, "name")
  types <- field_of(documents, "type")
  hit <- which(plain_name(names) == plain_name(wanted))
  if (!length(hit)) {
    key <- gsub("_", " ", normalise_text(wanted), fixed = TRUE)
    type <- if (key %in% names(DOCUMENT_ALIASES)) DOCUMENT_ALIASES[[key]] else gsub(" ", "_", key, fixed = TRUE)
    hit <- which(types == type)
    formats <- match(field_of(documents[hit], "format"), c("pdf", "html", "xlsx", "xls", "zip"))
    # Es2693mar_A is a preliminary release ("avance de resultados").
    preliminary <- grepl("mar_a([.]?(pdf|html?))?$", normalise_text(names[hit]))
    hit <- hit[order(field_of(documents[hit], "links_page", logical(1)), preliminary, formats, nchar(names[hit]))]
  }
  if (!length(hit)) {
    shown <- names[types != "microdata"]
    blocked(
      "The study has no document '%s'. Available: %s.", wanted,
      if (length(shown)) paste(utils::head(shown, 40), collapse = ", ") else "none"
    )
  }
  documents[[hit[1]]]
}

# ------------------------------------------------------------------- download

# Bytes as UTF-8 text. Older pages are in Windows-1252, and some do not say so.
bytes_to_text <- function(bytes) {
  text <- rawToChar(bytes[bytes != 0])
  if (!validUTF8(text)) text <- iconv(text, "windows-1252", "UTF-8", sub = " ")
  Encoding(text) <- "UTF-8"
  sub("^\ufeff", "", text)
}

fetch_document <- function(code, doc) {
  if (!is_document_url(doc$url)) {
    blocked("The document '%s' has no address the server can use. The user can look for it on the study's page.", doc$name)
  }
  key <- substr(digest::digest(paste(doc$url, doc$updated), serialize = FALSE), 1, 10)
  path <- file.path(cache_dir(), "documents", code, paste0(key, ".", doc$format))
  if (file.exists(path)) {
    return(path)
  }
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(pattern = ".part-", tmpdir = dirname(path))
  on.exit(unlink(tmp), add = TRUE)
  status <- http_download(doc$url, tmp)$status
  size <- if (file.exists(tmp)) file.size(tmp) else 0
  start <- if (size > 0) bytes_to_text(readBin(tmp, "raw", 50000)) else ""
  got_page <- grepl("^\\s*<(!doctype html|html)", start, ignore.case = TRUE, perl = TRUE)
  # The CIS's own pages can speak of anything, so in them only its mark counts.
  if (is_challenge(status, if (doc$format != "html") start) || grepl("__cis_antibot", start, fixed = TRUE)) {
    blocked(
      "The CIS website did not let the server through (HTTP %s), and the server does not try to get around it. The user can open %s.",
      status, doc$url
    )
  }
  # Some documents of the previous website were not moved to the current one.
  if (size < 1000 && grepl("http-equiv=\"refresh\"", start, fixed = TRUE)) {
    blocked("The CIS website no longer has '%s': its address only leads to a page of the previous website.", doc$name)
  }
  if (status != 200 || size == 0 || (got_page && doc$format != "html")) {
    blocked("Could not download '%s' (HTTP %s). The user can open %s.", doc$name, status, doc$url)
  }
  if (size > max_download_bytes()) blocked("The document '%s' is over the size limit.", doc$name)
  if (!file.rename(tmp, path)) stop("Could not save the document in the cache.", call. = FALSE)
  path
}

# ----------------------------------------------------------------- extraction

TABLE_ROWS_PER_PAGE <- 60

# Text of a file in pages, kept next to it.
extract_pages <- function(path) {
  cache <- paste0(path, ".pages.json")
  if (file.exists(cache)) {
    return(as.character(jsonlite::fromJSON(cache)))
  }
  pages <- switch(tolower(tools::file_ext(path)),
    pdf = pdf_pages(path),
    html = table_pages(html_lines(bytes_to_text(readBin(path, "raw", file.size(path)))), "page"),
    xls = ,
    xlsx = spreadsheet_pages(path),
    zip = zip_pages(path),
    blocked("The server reads PDF, HTML, Excel and ZIP documents, not .%s.", tools::file_ext(path))
  )
  writeLines(enc2utf8(as.character(jsonlite::toJSON(pages))), cache, useBytes = TRUE)
  pages
}

pdf_pages <- function(path) {
  pages <- tryCatch(suppressMessages(pdftools::pdf_text(path)), error = function(e) blocked("Could not read the PDF: %s", conditionMessage(e)))
  gsub("[ \t]+\n", "\n", enc2utf8(pages))
}

# Several questionnaires come as a ZIP with one PDF for each.
zip_pages <- function(path) {
  dir <- tempfile("zip")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  archive <- open_zip(path, dir)
  if (is.null(archive)) blocked("Could not read the ZIP file.")
  pdfs <- grepl("[.]pdf$", archive$members, ignore.case = TRUE)
  if (!any(pdfs)) blocked("The ZIP file has no PDF documents.")
  if (sum(archive$sizes[pdfs]) > max_download_bytes()) blocked("The documents in the ZIP file are too large.")
  unlist(lapply(which(pdfs), function(i) {
    # Each file in its own folder, since two can have the same name.
    file <- utils::unzip(archive$path, files = archive$members[i], exdir = file.path(dir, i), junkpaths = TRUE)
    pages <- pdf_pages(file)
    # Scanned pages stay empty.
    ifelse(nzchar(trim(pages)), paste0("[", basename(archive$members[i]), "]\n", pages), "")
  }), use.names = FALSE)
}

# HTML as lines of text: one for each paragraph or table row, with cells
# separated by " | ". The HTML parser decodes the entities.
html_lines <- function(html) {
  x <- gsub("(?is)<(script|style|head)\\b.*?</\\1>|<!--.*?-->", " ", html, perl = TRUE)
  x <- gsub("\\s+", " ", x, perl = TRUE)
  x <- gsub("(?i)</t[dh]>", " | ", x, perl = TRUE)
  x <- gsub("(?i)</(p|div|h[1-6]|li)>|<br\\b[^>]*>", "\n", x, perl = TRUE)
  x <- gsub("(?i)</?(tr|table)\\b[^>]*>", "\r", x, perl = TRUE)
  x <- gsub("<[^>]*>", " ", x, perl = TRUE)
  # A paragraph inside a cell does not end the row.
  x <- gsub("\r", "\n", gsub("[ \n]*\n[ \n]*\\|", " |", x, perl = TRUE), fixed = TRUE)
  options <- c("RECOVER", "NOERROR", "NOWARNING", "NONET", "HUGE")
  x <- xml2::xml_text(xml2::read_html(charToRaw(enc2utf8(paste0("<pre>", x, "</pre>"))), encoding = "UTF-8", options = options))
  x <- gsub("\u00a0", " ", x, fixed = TRUE)
  trim(gsub("[ \t]+", " ", strsplit(x, "\n", fixed = TRUE)[[1]], perl = TRUE))
}

# Lines in pages of TABLE_ROWS_PER_PAGE, without the empty ones.
table_pages <- function(rows, where) {
  rows <- rows[nzchar(trim(gsub("|", "", rows, fixed = TRUE)))]
  if (!length(rows)) {
    return(character())
  }
  starts <- seq(1, length(rows), by = TABLE_ROWS_PER_PAGE)
  vapply(starts, function(s) {
    e <- min(length(rows), s + TABLE_ROWS_PER_PAGE - 1)
    sprintf("[%s, rows %d-%d]\n%s", where, s, e, paste(rows[s:e], collapse = "\n"))
  }, character(1))
}

spreadsheet_pages <- function(path) {
  sheets <- tryCatch(readxl::excel_sheets(path), error = function(e) blocked("Could not read the spreadsheet: %s", conditionMessage(e)))
  unlist(lapply(sheets, function(sheet) {
    data <- readxl::read_excel(path, sheet = sheet, col_names = FALSE, col_types = "list", .name_repair = "minimal")
    if (!nrow(data) || !ncol(data)) {
      return(character())
    }
    cells <- vapply(data, function(column) vapply(column, cell_text, character(1)), character(nrow(data)))
    cells <- matrix(cells, nrow = nrow(data))
    rows <- apply(cells, 1, function(r) sub("( \\| )+$", "", paste(r, collapse = " | ")))
    table_pages(enc2utf8(rows), paste0("sheet: ", sheet))
  }), use.names = FALSE)
}

# A spreadsheet cell as text; numbers without binary noise (3.9, not 3.8999999999999999).
cell_text <- function(value) {
  if (is.null(value) || !length(value) || is.na(value)) {
    return("")
  }
  if (is.numeric(value)) {
    return(format(signif(value, 12), scientific = FALSE, trim = TRUE, drop0trailing = TRUE))
  }
  trim(gsub("\\s+", " ", as.character(value), perl = TRUE))
}

# The documents of the study that a page of links leads to.
linked_documents <- function(path, documents) {
  html <- bytes_to_text(readBin(path, "raw", file.size(path)))
  links <- regmatches(html, gregexpr("(?i)(?<=href=\")[^\"]+", html, perl = TRUE))[[1]]
  # Some go through a viewer: /visor?fichero=cru1981sexohtml-html
  links <- sub("[?#].*$", "", sub("^.*[?&]fichero=([^&]+)-[a-z]+(&.*)?$", "\\1", links))
  files <- sub("^.*/([^/]+[.][A-Za-z]{3,4})(/[^/]*)?$", "\\1", links)
  names <- unique(field_of(documents, "name"))
  # The catalogue's name may or may not include the extension.
  files <- plain_name(c(files, sub("[.][A-Za-z]{3,4}$", "", files)))
  names[plain_name(names) %in% files]
}

# -------------------------------------------------------------------- reading

PDF_TABLE_WARNING <- paste(
  "Text extracted from a PDF does not keep the layout of tables: values can be attached to the wrong row or column.",
  "Check figures against the Excel or HTML tables or the microdata, if the study has them."
)

SCANNED_WARNING <- paste(
  "This document is a scanned image without text, as are most CIS questionnaires before 2020. For the wording of the",
  "questions use cis_search_questions with study=\"%s\"; the results document also has it."
)

read_pages <- function(pages, start_page = 1, max_chars = 12000) {
  start_page <- suppressWarnings(as.integer(start_page))
  if (length(start_page) != 1 || is.na(start_page) || start_page < 1 || start_page > length(pages)) {
    blocked("start_page must be between 1 and %d.", length(pages))
  }
  out <- character()
  used <- 0
  last <- start_page - 1
  for (i in seq(start_page, length(pages))) {
    text <- pages[[i]]
    if (used > 0 && used + nchar(text) > max_chars) break
    if (nchar(text) > max_chars) text <- paste0(substr(text, 1, max_chars), "\n[page truncated]")
    out <- c(out, sprintf("--- page %d ---\n%s", i, text))
    used <- used + nchar(text)
    last <- i
  }
  result <- list(pages_total = length(pages), pages_returned = c(start_page, last), text = paste(out, collapse = "\n"))
  if (last < length(pages)) result$next_start_page <- last + 1
  result
}

# Accent- and case-insensitive search returning snippets of the original text.
# normalise_text() maps one character to one character, so positions in the
# normalised text are positions in the original.
search_pages <- function(pages, query, context_chars = 400, max_hits = 15) {
  needle <- normalise_text(query)
  hits <- list()
  for (i in seq_along(pages)) {
    text <- pages[[i]]
    positions <- gregexpr(needle, normalise_text_keep_length(text), fixed = TRUE)[[1]]
    for (pos in positions[positions > 0]) {
      if (length(hits) >= max_hits) break
      a <- max(1, pos - context_chars %/% 2)
      b <- min(nchar(text), pos + nchar(needle) - 1 + context_chars %/% 2)
      hits[[length(hits) + 1]] <- list(page = i, snippet = trim(substr(text, a, b)))
    }
  }
  hits
}

read_document <- function(study, document = "questionnaire", search = NULL, start_page = 1, max_chars = 12000) {
  code <- normalise_code(study)
  record <- catalogue_record(code)
  documents <- study_documents(record)
  doc <- pick_document(documents, document)
  if (doc$type %in% c("microdata", "transcripts")) blocked("'%s' is a data file, not a document to read.", doc$name)
  path <- fetch_document(code, doc)
  out <- list(
    study = code, study_title = trim(record$title %||% ""), document = doc$name, type = doc$type, format = doc$format, url = doc$url
  )
  others <- Filter(function(d) d$type == doc$type && d$name != doc$name, documents)
  if (length(others)) out$others_of_this_type <- utils::head(field_of(others, "name"), 30)
  if (doc$links_page && doc$format == "html") {
    out$leads_to <- linked_documents(path, documents)
    out$note <- if (length(out$leads_to)) {
      "This is a page of links. Read one of the documents in leads_to."
    } else {
      paste(
        "This is a page of links to documents that are not in the catalogue, so the server cannot read them. The user can",
        "look for them on the study's page."
      )
    }
    return(out)
  }
  pages <- extract_pages(path)
  if (!any(nzchar(trim(pages)))) {
    out$warning <- sprintf(SCANNED_WARNING, code)
    return(out)
  }
  if (!is.null(search) && nzchar(trim(search))) {
    out$pages_total <- length(pages)
    out$hits <- search_pages(pages, search)
    if (!length(out$hits)) out$note <- "Not found. The search looks for the exact words, ignoring accents and case."
  } else {
    out <- c(out, read_pages(pages, start_page, max_chars))
  }
  if (doc$format == "pdf" && !doc$type %in% c("questionnaire", "note")) out$table_warning <- PDF_TABLE_WARNING
  out
}
