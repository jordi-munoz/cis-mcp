# Searching the CIS catalogue through its public API.
#
# The API ranks by text relevance, accepts Lucene-style queries and covers
# 2,600 studies, 176,000 questions and 4,000 series, so there is no local copy.
# By default it returns records with any of the words, which for "confianza en
# los partidos" is most of the catalogue. Here every word is required, several
# phrasings are combined, and matches in titles come first.

# Words that say nothing about the topic.
STOPWORDS <- c(
  "a", "al", "ante", "con", "de", "del", "desde", "e", "el", "en", "entre", "es", "esta", "este", "esto", "ha", "hacia",
  "hasta", "la", "las", "le", "les", "lo", "los", "mas", "me", "mi", "muy", "no", "o", "para", "pero", "por", "que", "se",
  "sin", "sobre", "su", "sus", "u", "un", "una", "unas", "unos", "y", "ya"
)

MAX_QUERIES <- 7

# Records read for the main query and for each alternative. The title that fits
# best can be far down the API's order: for "confianza partidos políticos" it is
# number 377.
CANDIDATES <- c(500, rep(200, MAX_QUERIES - 1))

# The words of a query, keeping "quoted phrases" together.
query_terms <- function(query) {
  parts <- regmatches(query, gregexpr("\"[^\"]*\"|[^\\s\"]+", query, perl = TRUE))[[1]]
  quoted <- startsWith(parts, "\"")
  # Whatever the API's query language would read as an operator is dropped.
  parts <- trim(gsub("[^\\p{L}\\p{N}\\s-]+", " ", parts, perl = TRUE))
  keep <- nzchar(gsub("[\\s-]+", "", parts, perl = TRUE)) & (quoted | !normalise_text(parts) %in% STOPWORDS)
  unique(trim(gsub("^-+|-+$", "", parts[keep], perl = TRUE)))
}

api_query <- function(terms, all = TRUE) {
  terms <- ifelse(grepl("[\\s-]", terms, perl = TRUE), paste0("\"", terms, "\""), terms)
  paste0(if (all) "+", terms, collapse = " ")
}

# Catalogue dates are the start of fieldwork.
year_filter <- function(year_from = NULL, year_to = NULL) {
  year <- function(x, name) {
    if (is.null(x)) {
      return(NULL)
    }
    x <- suppressWarnings(as.integer(x))
    if (length(x) != 1 || is.na(x) || x < 1900 || x > 2100) blocked("%s must be a year, such as 2024.", name)
    x
  }
  from <- year(year_from, "year_from")
  to <- year(year_to, "year_to")
  if (!is.null(from) && !is.null(to) && from > to) blocked("year_from cannot be later than year_to.")
  conditions <- c(
    if (!is.null(from)) sprintf("dateBdeCreated ge %d-01-01", from),
    if (!is.null(to)) sprintf("dateBdeCreated lt %d-01-01", to + 1L)
  )
  if (length(conditions)) paste(conditions, collapse = " and ")
}

# One search, page by page up to `max_items` records.
api_search <- function(resource, search = NULL, filter = NULL, sort = NULL, fields = NULL, nested = NULL, max_items = 100) {
  items <- list()
  total <- 0
  page <- 1
  repeat {
    body <- list(
      search = search, filter = filter, sort = sort, page = page, pageSize = min(100, max_items),
      fields = as.list(fields), nestedFields = as.list(nested)
    )
    result <- http_post_json(paste0(API_URL, "/", resource, "/search"), Filter(length, body))
    items <- c(items, result[[resource]])
    total <- result$totalCount %||% length(items)
    if (length(items) >= max_items || !length(result[[resource]]) || page >= (result$lastPage %||% 1)) break
    page <- page + 1
  }
  list(total = total, items = utils::head(items, max_items))
}

clean_limit <- function(limit, max = 100) {
  limit <- suppressWarnings(as.integer(limit))
  if (length(limit) != 1 || is.na(limit)) blocked("limit must be a number.")
  min(max(1L, limit), max)
}

# The beginning of a word, so that "inmigrante" finds "inmigración".
word_stem <- function(word) {
  word <- normalise_text(word)
  substr(word, 1, max(4, nchar(word) - 3))
}

# Share of the terms found in a text.
term_share <- function(terms, text) {
  words <- paste0(" ", gsub("[^a-z0-9]+", " ", normalise_text(text)), " ")
  has_term <- function(term) {
    stems <- vapply(strsplit(term, "[\\s-]+", perl = TRUE)[[1]], word_stem, character(1))
    all(vapply(stems, function(s) grepl(paste0(" ", s), words, fixed = TRUE), logical(1)))
  }
  mean(vapply(terms, has_term, logical(1)))
}

# Search for a query and its alternative phrasings, and merge the results.
#
# A record scores by the share of the words in its title and by its position in
# each search, so those found by several phrasings rise. Returns the records in
# order with their scores, the phrasings that found each one, and the total of
# each search.
fused_search <- function(resource, query, alternatives = NULL, filter = NULL, fields = NULL, nested = NULL, candidates = CANDIDATES) {
  queries <- unique(trim(c(query, unlist(alternatives))))
  queries <- utils::head(queries[nzchar(queries)], MAX_QUERIES)
  found <- list()
  by <- list()
  scores <- numeric()
  searches <- list()
  for (k in seq_along(queries)) {
    q <- queries[k]
    terms <- query_terms(q)
    if (!length(terms)) next
    words <- "all"
    result <- api_search(resource, api_query(terms), filter, fields = fields, nested = nested, max_items = candidates[k])
    if (!result$total && length(terms) > 1) {
      words <- "any"
      result <- api_search(resource, api_query(terms, all = FALSE), filter, fields = fields, nested = nested)
    }
    searches[[length(searches) + 1]] <- list(query = q, matches = result$total, read = length(result$items), words_required = words)
    for (rank in seq_along(result$items)) {
      item <- result$items[[rank]]
      score <- (term_share(terms, item$title %||% "") + 10 / (19 + rank)) * (if (words == "any") 0.5 else 1)
      before <- scores[item$code]
      # The best search counts in full, and the others a quarter.
      scores[item$code] <- if (is.na(before)) score else max(before, score) + 0.25 * min(before, score)
      found[[item$code]] <- item
      by[[item$code]] <- c(by[[item$code]], q)
    }
  }
  if (!length(searches)) blocked("Give at least one word to search for.")
  order <- names(sort(-scores))
  list(items = unname(found[order]), scores = unname(scores[order]), found_by = unname(by[order]), searches = searches)
}

# Questions and series asked more often come first among similar ones.
often_bonus <- function(n) 0.05 * log2(pmax(1, n))
