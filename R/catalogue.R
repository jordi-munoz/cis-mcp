# Studies, questions and time series of the CIS catalogue.

day <- function(x) if (!is.null(x) && nzchar(x)) substr(x, 1, 10)

shorten <- function(x, n) {
  x <- trim(gsub("\\s+", " ", x %||% "", perl = TRUE))
  if (nchar(x) > n) paste0(substr(x, 1, n - 3), "...") else x
}

# A study's record with the relations asked for: documents, questions, series.
catalogue_record <- function(code, nested = "documents") {
  record <- http_get_json(paste0(API_URL, "/surveys/", code), list(nestedFields = paste(nested, collapse = ",")))
  if (is.null(record)) blocked("Study %s is not in the CIS catalogue.", code)
  record
}

# -------------------------------------------------------------------- studies

STUDY_LIST_DAYS <- 30

# Code, title and date of every study, to date the questions: asking the API for
# the study of each question makes a search fifteen times slower. The list is
# read in full once a month, and its newest studies once a day.
study_list <- function() {
  path <- file.path(cache_dir(), "studies.json")
  saved <- if (file.exists(path)) tryCatch(jsonlite::fromJSON(path), error = function(e) NULL)
  today <- Sys.Date()
  age <- function(x) if (is.null(x)) Inf else as.numeric(today - as.Date(x))
  if (age(saved$updated) < 1) {
    return(saved$studies)
  }
  full <- age(saved$complete) >= STUDY_LIST_DAYS
  fields <- c("code", "title", "dateBdeCreated")
  res <- tryCatch(
    api_search("surveys", sort = "dateBdeCreated:desc", fields = fields, max_items = if (full) Inf else 100),
    # An old list is better than none.
    error = function(e) if (is.null(saved)) stop(e) else NULL
  )
  if (is.null(res)) {
    return(saved$studies)
  }
  studies <- data.frame(
    code = item_codes(res$items),
    title = vapply(res$items, function(s) trim(s$title %||% ""), character(1)),
    date = vapply(res$items, function(s) day(s$dateBdeCreated) %||% NA_character_, character(1))
  )
  if (!full) studies <- rbind(studies, saved$studies[!saved$studies$code %in% studies$code, ])
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  saved <- list(updated = today, complete = if (full) today else saved$complete, studies = studies)
  writeLines(enc2utf8(as.character(jsonlite::toJSON(saved, auto_unbox = TRUE))), path, useBytes = TRUE)
  studies
}

study_summary <- function(record) {
  list(
    code = record$code, title = trim(record$title %||% ""), date = day(record$dateBdeCreated),
    sample_size = if (isTRUE(record$sampleSize > 0)) record$sampleSize,
    has_microdata = !is.null(microdata_entry(record)),
    summary = if (nzchar(record$summary %||% "")) shorten(record$summary, 300)
  )
}

STUDY_FIELDS <- c("code", "title", "dateBdeCreated", "sampleSize", "summary", "documents")

NO_RESULTS_NOTE <- paste(
  "Nothing found. The catalogue is in Spanish and is searched by words, not by meaning: try other words, with their",
  "accents, through alternative_queries."
)

search_studies <- function(query = NULL, alternatives = NULL, year_from = NULL, year_to = NULL, order = "relevance", limit = 20) {
  limit <- clean_limit(limit)
  filter <- year_filter(year_from, year_to)
  by_text <- !is.null(query) && nzchar(trim(query))
  if (!by_text && is.null(filter)) blocked("Give words to search for, or a range of years.")
  if (by_text && identical(order, "relevance")) {
    # The list of documents is slow to read, and titles of studies are short.
    res <- fused_search("surveys", query, alternatives, filter, STUDY_FIELDS, "documents", candidates = rep(60, MAX_QUERIES))
    studies <- lapply(utils::head(seq_along(res$items), limit), function(i) {
      c(study_summary(res$items[[i]]), list(found_by = if (length(res$searches) > 1) res$found_by[[i]]))
    })
    out <- list(searches = res$searches)
  } else {
    sort <- if (identical(order, "oldest")) "dateBdeCreated:asc" else "dateBdeCreated:desc"
    terms <- if (by_text) query_terms(query)
    res <- api_search("surveys", if (length(terms)) api_query(terms), filter, sort, STUDY_FIELDS, "documents", max_items = limit)
    studies <- lapply(res$items, study_summary)
    out <- list(matches = res$total)
  }
  if (!length(studies)) out$note <- NO_RESULTS_NOTE
  c(list(returned = length(studies), studies = studies), out)
}

get_study <- function(code) {
  code <- normalise_code(code)
  record <- catalogue_record(code, c("documents", "questions", "series"))
  entry <- microdata_entry(record)
  readable <- Filter(function(d) d$type != "microdata", study_documents(record))
  types <- vapply(readable, `[[`, character(1), "type")
  age <- c(record$sampleMinAge %||% 0, record$sampleMaxAge %||% 999)
  list(
    code = code, title = trim(record$title %||% ""), date = day(record$dateBdeCreated),
    date_note = "Start of fieldwork according to the catalogue; the technical sheet gives the exact dates.",
    summary = shorten(record$summary, 2000),
    collections = unlist(record$collections), subjects = unlist(record$subjectIndexes),
    commissioned_by = unlist(record$orders), methodology = record$methodology,
    sample_size = if (isTRUE(record$sampleSize > 0)) record$sampleSize,
    ages = if (age[1] > 0) paste0(age[1], if (age[2] < 120) paste0("-", age[2]) else " and over"),
    url = record$surveyURL,
    microdata = list(published = !is.null(entry), file_updated = entry$updated, on_this_computer = has_microdata_here(code)),
    documents = lapply(split(readable, types), function(docs) vapply(docs, `[[`, character(1), "name")),
    questions_in_catalogue = length(record$questions),
    series = vapply(record$series, function(s) paste(s$code, trim(s$title %||% "")), character(1))
  )
}

has_microdata_here <- function(code) {
  own <- tryCatch(user_file(code), error = function(e) NULL)
  meta <- read_meta(code)
  !is.null(own) || (!is.null(meta$file) && file.exists(file.path(study_dir(code), meta$file)))
}

# ------------------------------------------------------------------ questions

# Repeated questions have the same title in every study, apart from notes such
# as "CUEST/2" or "[recodificada]".
question_group <- function(title) {
  x <- gsub("^cuest/\\d+\\s*|[\\[(]recodificad[ao][\\])]", "", normalise_text(title), perl = TRUE)
  trim(gsub("[^a-z0-9]+", " ", x))
}

# Some questions have their code as their title.
question_title <- function(item) {
  title <- trim(item$title %||% "")
  if (!nzchar(title) || endsWith(title, item$code)) shorten(item$text, 120) else title
}

# "3505" in "3505/0/0008".
question_study <- function(code) sub("/.*$", "", code)

item_codes <- function(items) vapply(items, `[[`, character(1), "code")

search_questions <- function(query = NULL, alternatives = NULL, study = NULL, year_from = NULL, year_to = NULL, limit = 15) {
  limit <- clean_limit(limit)
  if (!is.null(study)) {
    return(study_questions(study, query, alternatives))
  }
  res <- fused_search("questions", query, alternatives, year_filter(year_from, year_to), c("code", "title", "text"))
  titles <- vapply(res$items, question_title, character(1))
  keys <- question_group(titles)
  groups <- split(seq_along(titles), factor(keys, levels = unique(keys)))
  times <- vapply(groups, function(m) length(unique(question_study(item_codes(res$items[m])))), integer(1))
  best <- vapply(groups, function(m) max(res$scores[m]), numeric(1))
  groups <- groups[order(-(best + often_bonus(times)))]
  studies <- if (length(groups)) study_list()
  questions <- lapply(utils::head(groups, limit), function(members) question_summary(res$items[members], studies))
  out <- list(returned = length(questions), questions = unname(questions), searches = res$searches)
  if (!length(questions)) {
    out$note <- NO_RESULTS_NOTE
  } else if (any(vapply(res$searches, function(s) s$matches > s$read, logical(1)))) {
    out$note <- paste(
      "Only part of the matches were read (see searches), so studies_found is a minimum and the question can have been",
      "asked before first_date or after last_date. Narrow the years, or use cis_search_series, which gives the dates of",
      "repeated questions."
    )
  }
  out
}

# The same question in several studies: its latest wording and where it was asked.
question_summary <- function(items, studies) {
  codes <- item_codes(items)
  rows <- studies[match(question_study(codes), studies$code), ]
  newest <- order(rows$date, decreasing = TRUE, na.last = TRUE)
  dates <- rows$date[!is.na(rows$date)]
  list(
    title = question_title(items[[newest[1]]]), wording = shorten(items[[newest[1]]]$text, 700),
    studies_found = length(unique(question_study(codes))),
    first_date = if (length(dates)) min(dates), last_date = if (length(dates)) max(dates),
    newest_studies = lapply(utils::head(newest, 5), function(i) {
      list(
        question = codes[i], study = question_study(codes[i]),
        date = if (!is.na(rows$date[i])) rows$date[i], study_title = if (!is.na(rows$title[i])) rows$title[i]
      )
    })
  )
}

# Every question of one study, or those with all the words of any phrasing.
study_questions <- function(study, query = NULL, alternatives = NULL) {
  code <- normalise_code(study)
  record <- catalogue_record(code, "questions")
  items <- record$questions[order(item_codes(record$questions))]
  queries <- Filter(length, lapply(c(query, unlist(alternatives)), query_terms))
  if (length(queries)) {
    items <- Filter(function(i) {
      any(vapply(queries, function(terms) term_share(terms, paste(i$title, i$text)) == 1, logical(1)))
    }, items)
  }
  out <- list(
    study = code, study_title = trim(record$title %||% ""), date = day(record$dateBdeCreated),
    questions_in_study = length(record$questions), returned = length(items),
    questions = lapply(items, function(i) {
      list(question = i$code, title = question_title(i), wording = shorten(i$text, if (length(queries)) 1500 else 200))
    })
  )
  if (!length(record$questions)) {
    out$note <- "The catalogue has no questions for this study. Read its questionnaire with cis_read_document."
  } else if (!length(items)) {
    out$note <- "No question of this study has all the words. Call again without query to list them all."
  }
  out
}

# --------------------------------------------------------------------- series

# The API gives the values of a series only through an address that the CIS's
# robots.txt closes to programs, so the server links to the page instead.
SERIES_VALUES_NOTE <- paste(
  "The server cannot read the values of CIS series; the user can see them on the page in url. Values computed from",
  "microdata may differ from them."
)

# The API lists at most this many studies of a series, the most recent.
SERIES_STUDIES_MAX <- 200

series_summary <- function(s, question_length = 300) {
  list(
    code = s$code, title = trim(s$title %||% ""), question = shorten(s$question, question_length),
    from = day(s$dateStart), to = day(s$dateEnd), points = s$points, sample = trim(s$sample %||% ""), url = s$seriesURL
  )
}

search_series <- function(query, alternatives = NULL, limit = 15) {
  limit <- clean_limit(limit)
  fields <- c("code", "title", "question", "dateStart", "dateEnd", "points", "sample", "seriesURL")
  res <- fused_search("series", query, alternatives, fields = fields)
  points <- vapply(res$items, function(s) as.numeric(s$points %||% 0), numeric(1))
  series <- lapply(utils::head(res$items[order(-(res$scores + often_bonus(points)))], limit), series_summary)
  out <- list(returned = length(series), series = series, searches = res$searches)
  if (length(series)) out$values_note <- SERIES_VALUES_NOTE else out$note <- NO_RESULTS_NOTE
  out
}

get_series <- function(code) {
  code <- toupper(trim(code))
  if (!grepl("^[A-Z]([.][0-9]+)+$", code)) blocked("'%s' is not a series code, such as A.3.06.01.087.", code)
  record <- http_get_json(paste0(API_URL, "/series/", code), list(nestedFields = "surveys"))
  if (is.null(record)) blocked("Series %s is not in the CIS catalogue.", code)
  out <- series_summary(record, 1500)
  if (length(record$stages)) {
    out$stages <- trim(paste(unlist(record$stages), collapse = "\n"))
    out$stages_note <- paste(
      "Each stage is a way of collecting the data. Differences between stages can come from that and not from a",
      "change in opinion."
    )
  }
  dates <- vapply(record$surveys, function(s) day(s$dateBdeCreated) %||% "", character(1))
  # One line for each, since there can be 200: number, date and title.
  lines <- vapply(record$surveys, function(s) trim(paste(s$code, day(s$dateBdeCreated) %||% "", trim(s$title %||% ""))), character(1))
  out$studies <- lines[order(dates, decreasing = TRUE)]
  if (length(record$surveys) >= SERIES_STUDIES_MAX) {
    out$studies_note <- sprintf("The API gives only the %d most recent studies of a series; earlier ones are missing here.", SERIES_STUDIES_MAX)
  }
  out$values_note <- SERIES_VALUES_NOTE
  out
}
