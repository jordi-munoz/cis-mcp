# Do the server's percentages agree with the results the CIS publishes?
#
#   Rscript dev/published-tables/compare.R        (from the package folder)
#
# For each question of each study, the percentages of svy_frequencies() with the
# default settings are looked up, as a sequence, in the published results. It
# downloads the microdata, so the user must have accepted the CIS's terms.

suppressWarnings(pkgload::load_all(".", quiet = TRUE))

STUDIES <- c(
  "1119" = "results", "1483" = "es1483marhtml", "1695" = "results", "1857" = "es1857marhtml", "2398" = "e239800html",
  "2555" = "Es2555marpdf", "2693" = "results", "2757" = "e275700html", "2941" = "e294100html", "3082" = "results", "3205" = "results",
  "3242" = "es3242marhtml", "3505" = "results"
)
MIN_CATEGORIES <- 4

# The published percentages, in order, with one decimal.
published <- function(code, document) {
  documents <- study_documents(catalogue_record(code))
  pages <- extract_pages(fetch_document(code, pick_document(documents, document)))
  lines <- unlist(strsplit(pages, "\n", fixed = TRUE))
  lines <- lines[!grepl("^\\W*(TOTAL|\\(N\\))", lines)]
  # "Mucho | 12.5 | (30) |" in HTML, "Mucho     12,5   (30)" in PDF.
  lines <- gsub("\\([0-9.,]+\\)", " ", lines)
  hit <- unlist(regmatches(lines, gregexpr("(?<=[\\s|])[0-9]{0,3}[.,][0-9](?=[\\s|]|$)", lines, perl = TRUE)))
  as.numeric(sub(",", ".", hit, fixed = TRUE))
}

# The largest difference with the stretch of the published list that fits best.
# In a table with several items side by side, the percentages of one item are
# every second, third... number.
best_fit <- function(x, list) {
  best <- Inf
  for (step in 1:15) {
    last <- length(list) - step * (length(x) - 1)
    if (last < 1) break
    gap <- 0
    for (i in seq_along(x)) gap <- pmax(gap, abs(list[seq_len(last) + step * (i - 1)] - x[i]))
    best <- min(best, gap)
  }
  best
}

compare_study <- function(code) {
  ds <- load_study(code)
  list <- published(code, STUDIES[[code]])
  # Some files have the questions by number, and others by name.
  vars <- grep("^P[0-9]", ds$variables, value = TRUE, ignore.case = TRUE)
  if (length(vars) < 40) vars <- ds$variables
  # Each answer of a question with several has no table of its own.
  vars <- Filter(function(v) is.null(answer_set(ds, v)), vars)
  gaps <- vapply(vars, function(var) {
    labels <- value_labels(ds, var)
    if (length(labels) < MIN_CATEGORIES || length(labels) > 40) {
      return(NA_real_)
    }
    # Codes with a declared missing value are in the published tables.
    res <- tryCatch(svy_frequencies(ds, var), error = function(e) NULL)
    percent <- unlist(lapply(res$rows, function(r) r$percent))
    if (length(percent) < MIN_CATEGORIES || length(percent) != length(res$rows)) NA_real_ else best_fit(percent, list)
  }, numeric(1))
  gaps <- gaps[!is.na(gaps)]
  data.frame(
    study = code, date = substr(ds$title, 1, 45), weight = detect_weight(ds) %||% "none", raw = endsWith(ds$path, RAW_FILE_SUFFIX),
    questions = length(gaps), equal = sum(gaps <= 0.1001), not_found = paste(utils::head(names(gaps)[gaps > 0.1001], 8), collapse = " ")
  )
}

results <- do.call(rbind, lapply(names(STUDIES), function(code) {
  tryCatch(compare_study(code), error = function(e) {
    data.frame(study = code, date = "", weight = "", raw = NA, questions = 0, equal = 0, not_found = substr(conditionMessage(e), 1, 120))
  })
}))
print(results, right = FALSE, row.names = FALSE)
cat(sprintf("\n%d of %d questions agree with the published ones within 0.1 points.\n", sum(results$equal), sum(results$questions)))
