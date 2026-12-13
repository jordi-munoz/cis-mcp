# cislongitudinal: a file with the answers of more than 300 CIS studies since
# 1984, under common names. It is made by Héctor Meleiro (Spain Electoral
# Project), not by the CIS, and is the source of the trends.
#
# The file has texts and no SPSS codes or labels. Reading it once gives an index
# with a code for each category, the studies that asked each question, and the
# studies with problems; columns are then read when an analysis needs them.

MERGED_ID <- "cislongitudinal"
MERGED_MANIFEST_URL <- paste0("https://", MERGED_HOST, "/cis-longitudinal/v1.0.0/manifest.json")
MERGED_FILE <- "cis-longitudinal.parquet"
MERGED_TITLE <- "cislongitudinal, de H\u00e9ctor Meleiro, Spain Electoral Project"

MERGED_NOTE <- paste(
  "cislongitudinal is not an official CIS file. Its author grouped parties and categories under common names, and the",
  "original wording is in the variables that end in _raw."
)

is_merged_id <- function(code) length(code) == 1 && tolower(trimws(as.character(code))) == MERGED_ID

# -------------------------------------------------------------- finding the file

merged_dir <- function() file.path(cache_dir(), "merged")
merged_path <- function() file.path(merged_dir(), MERGED_FILE)

merged_manifest <- function() {
  manifest <- http_get_json(MERGED_MANIFEST_URL)
  url <- manifest$parquet_url %||% ""
  if (!startsWith(url, paste0("https://", MERGED_HOST, "/")) || !grepl("^[0-9a-f]{64}$", tolower(manifest$sha256 %||% ""))) {
    stop("The description of cislongitudinal is not as expected.", call. = FALSE)
  }
  list(url = url, sha256 = tolower(manifest$sha256), updated = day(manifest$updated_at), version = manifest$version)
}

download_merged <- function(manifest) {
  dir.create(merged_dir(), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(pattern = ".part-", tmpdir = merged_dir(), fileext = ".parquet")
  on.exit(unlink(tmp), add = TRUE)
  result <- http_download(manifest$url, tmp)
  if (result$status != 200) stop("Could not download cislongitudinal (HTTP ", result$status, ").", call. = FALSE)
  if (!identical(digest::digest(file = tmp, algo = "sha256"), manifest$sha256)) {
    stop("The downloaded file of cislongitudinal is damaged: its checksum is not the published one.", call. = FALSE)
  }
  if (!file.copy(tmp, merged_path(), overwrite = TRUE)) stop("Could not save ", merged_path(), call. = FALSE)
}

read_merged_meta <- function() {
  tryCatch(jsonlite::fromJSON(file.path(merged_dir(), "meta.json")), error = function(e) NULL, warning = function(w) NULL)
}

write_merged_meta <- function(manifest) {
  meta <- c(manifest, list(checked_at = as.numeric(Sys.time())))
  writeLines(jsonlite::toJSON(meta, auto_unbox = TRUE, pretty = TRUE, digits = NA), file.path(merged_dir(), "meta.json"))
  meta
}

# The user's own copy, the one in the cache, or a new download. The cached one is
# checked against the published description once a day.
locate_merged <- function() {
  dir <- data_dir()
  own <- if (!is.null(dir)) list.files(dir, paste0("^", MERGED_FILE, "$"), recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  if (length(own)) {
    return(list(path = own[1], notes = "Copy of cislongitudinal given by the user; the server does not check if there is a newer one."))
  }
  meta <- read_merged_meta()
  here <- !is.null(meta) && file.exists(merged_path())
  if (here && as.numeric(Sys.time()) - (meta$checked_at %||% 0) < 86400) {
    return(list(path = merged_path(), updated = meta$updated))
  }
  if (!here && !terms_accepted()) {
    blocked(
      paste(
        "The merged file cislongitudinal (about 40 MB) is not on this computer. It has data of the CIS, so before the server",
        "downloads it the user must read and accept the CIS's reuse conditions once, by running cismcp::accept_cis_terms()",
        "in R. Do not run it for them. The user can also put %s in the CIS_MCP_DATA_DIR folder."
      ), MERGED_FILE
    )
  }
  manifest <- tryCatch(merged_manifest(), error = function(e) if (here) NULL else stop(e))
  notes <- NULL
  if (is.null(manifest)) {
    notes <- "Could not check whether there is a newer version of cislongitudinal."
  } else if (here && identical(manifest$sha256, meta$sha256)) {
    write_merged_meta(manifest)
  } else {
    problem <- if (here && !terms_accepted()) {
      "the user has not accepted the CIS's conditions"
    } else {
      tryCatch(
        {
          download_merged(manifest)
          NULL
        },
        error = function(e) if (here) conditionMessage(e) else stop(e)
      )
    }
    if (is.null(problem)) {
      meta <- write_merged_meta(manifest)
    } else {
      notes <- paste0("There is a newer version of cislongitudinal, which could not be downloaded: ", problem)
    }
  }
  list(path = merged_path(), updated = meta$updated, notes = notes)
}

# ----------------------------------------------------------------------- index

# Change when the index is built in another way, so that saved ones are not used.
MERGED_INDEX_VERSION <- 2L

# Not useful, or the same as another variable.
MERGED_LEFT_OUT <- c("id", "codigo_ccaa", "codigo_provincia")

merged_index <- function(path) {
  info <- file.info(path)
  key <- digest::digest(list(MERGED_INDEX_VERSION, info$size, as.numeric(info$mtime), normalizePath(path)))
  saved <- file.path(merged_dir(), "index.rds")
  index <- if (file.exists(saved)) tryCatch(readRDS(saved), error = function(e) NULL)
  if (identical(index$key, key)) {
    return(index)
  }
  index <- c(list(key = key), build_merged_index(path))
  dir.create(merged_dir(), recursive = TRUE, showWarnings = FALSE)
  saveRDS(index, saved)
  index
}

build_merged_index <- function(path) {
  columns <- nanoparquet::read_parquet_schema(path)
  columns <- columns$name[!is.na(columns$r_col)]
  needed <- c("estudio", "fecha", "ccaa", "peso", "tipo_estudio")
  if (!all(needed %in% columns)) {
    blocked("%s is not a file of cislongitudinal: it has no %s.", basename(path), paste(setdiff(needed, columns), collapse = ", "))
  }
  base <- as.data.frame(nanoparquet::read_parquet(path, col_select = needed))
  studies <- merged_studies(base)
  row_study <- match(base$estudio, studies$name)
  labels <- merged_labels()
  variables <- list()
  # A few columns at a time, to use little memory.
  for (group in split(setdiff(columns, MERGED_LEFT_OUT), seq_along(setdiff(columns, MERGED_LEFT_OUT)) %/% 20)) {
    data <- nanoparquet::read_parquet(path, col_select = group)
    for (name in group) {
      asked <- which(tabulate(row_study[!is.na(data[[name]])], nrow(studies)) > 0)
      if (!length(asked)) next
      variables[[name]] <- c(
        merged_variable(name, data[[name]], row_study),
        list(label = labels[[name]] %||% merged_default_label(name), asked = studies$code[asked])
      )
    }
  }
  # The answers to one question need the same codes in all its variables.
  for (stem in unique(sub("_[1-9]_raw$", "", grep("_[1-9]_raw$", names(variables), value = TRUE)))) {
    set <- grep(paste0("^", stem, "_[1-9]_raw$"), names(variables), value = TRUE)
    data <- nanoparquet::read_parquet(path, col_select = set)
    texts <- unlist(lapply(data, as.character), use.names = FALSE)
    codes <- merged_variable(stem, texts, rep(row_study, length(set)))
    for (name in set) variables[[name]][c("labels", "map")] <- codes[c("labels", "map")]
  }
  variables$estudio <- list(
    labels = stats::setNames(studies$code, studies$name), map = stats::setNames(studies$code, studies$name),
    label = labels$estudio, asked = studies$code
  )
  year <- list(anyo = list(label = labels$anyo, asked = studies$code))
  list(n_rows = nrow(base), studies = studies, variables = c(variables["estudio"], year, variables[setdiff(names(variables), "estudio")]))
}

merged_labels <- function() {
  rows <- utils::read.csv(system.file("extdata", "cislongitudinal-variables.csv", package = "cismcp"), encoding = "UTF-8")
  stats::setNames(as.list(rows$label), rows$name)
}

merged_default_label <- function(name) {
  if (startsWith(name, "val_min_")) {
    return(paste("Valoraci\u00f3n de un ministro o ministra:", sub("val_min_", "", name, fixed = TRUE)))
  }
  if (startsWith(name, "val_")) paste("Valoraci\u00f3n de", sub("val_", "", name, fixed = TRUE)) else NA_character_
}

# Codes of the CIS for non-answers in scales, checked in its own files.
merged_scale_labels <- function(name, values) {
  high <- sort(unique(values[values > 10 & !is.na(values)]))
  if (!length(high)) {
    return(list())
  }
  known <- c("88" = "N.S.", "98" = "N.S.", "99" = "N.C.")
  if (name == "prob_voto") {
    known[c("77", "96", "97")] <- "No procede"
  } else if (name %in% c("ideol", "ideol_raw")) {
    known["97"] <- "N.C. (\"Ninguna\")"
  } else {
    known[c("77", "97")] <- "No conoce"
  }
  # A code that is not known is not an answer either.
  unknown <- high[!as.character(high) %in% names(known)]
  known[as.character(unknown)] <- paste("C\u00f3digo", unknown, "(sin documentar)")
  list(labels = stats::setNames(high, known[as.character(high)]), na_values = if (length(unknown)) unknown)
}

is_merged_scale <- function(name) grepl("^(ideol|val_|prob_voto)", name)

# How to turn a column into codes. Texts that only differ in capitals, accents,
# full stops or "(NO LEER)", or that were cut short, are one category. The harmonised variables keep the
# order of their categories; in the others, codes follow the date on which each
# category was first used, so that new studies do not change them.
merged_variable <- function(name, x, date_rank) {
  if (inherits(x, "Date")) {
    return(list(date = TRUE))
  }
  if (is.numeric(x) || is.logical(x)) {
    return(if (is_merged_scale(name)) merged_scale_labels(name, x) else list())
  }
  harmonised <- is.factor(x)
  x <- as.factor(x)
  counts <- tabulate(x, nlevels(x))
  at <- if (harmonised) seq_along(counts) else order(tapply(date_rank, x, min), levels(x))
  texts <- levels(x)[at]
  # "Superiores {Sup.}" has the long and the short name.
  labels <- sub("\\s*\\{[^}]*\\}$", "", repair_text(texts), perl = TRUE)
  own_key <- clean_answer_label(labels)
  key <- whole_key(own_key)
  # Zero is the CIS's code for questions that did not apply.
  labels[key == "0"] <- "No procede"
  labels[key == "np"] <- "N.P."
  codes <- match(key, unique(key))
  # Regions and provinces keep the codes of the CIS.
  if (name %in% c("ccaa", "prov")) codes <- at
  # The label is the most common text, among those that are whole.
  best <- order(codes, own_key != key, -counts[at])
  best <- best[!duplicated(codes[best])]
  list(labels = stats::setNames(codes[best], labels[best]), map = stats::setNames(codes, texts))
}

# SPSS cut some labels at 60 characters: they take the key of the whole one.
whole_key <- function(key) {
  for (i in which(nchar(key) >= 50)) {
    longer <- key[startsWith(key, key[i]) & nchar(key) > nchar(key[i])]
    if (length(longer)) key[i] <- longer[which.max(nchar(longer))]
  }
  key
}

# Some texts were read in the wrong encoding.
repair_text <- function(x) {
  broken <- grepl("[\u00c2\u00c3]", x)
  fixed <- suppressWarnings(iconv(x[broken], "UTF-8", "latin1"))
  Encoding(fixed) <- "UTF-8"
  x[broken] <- ifelse(!is.na(fixed) & validUTF8(fixed), fixed, x[broken])
  x
}

# --------------------------------------------------------- studies with problems

# The regions of a sample that is proportional to the population, or well
# weighted, differ from those of the studies nearest in time by less than 3
# points. Above this, something is wrong.
REGION_DISTANCE <- 0.05

# One row for each study, the oldest first: code, name, date, type, interviews,
# whether it has weights, and its problem:
#
# * "weights": the sample gives more interviews to some regions than their
#   population, and the file has no weights to correct it. National figures are
#   wrong.
# * "regions": the shares of the regions are the right ones, but with other
#   names. Only figures by region are wrong.
merged_studies <- function(base) {
  first <- which(!duplicated(base$estudio))
  first <- first[order(base$fecha[first], base$estudio[first])]
  studies <- data.frame(
    code = merged_study_codes(base$estudio[first]), name = base$estudio[first], date = format(base$fecha[first]),
    type = as.character(base$tipo_estudio[first])
  )
  study <- factor(base$estudio, levels = studies$name)
  studies$n <- as.vector(table(study))
  studies$weighted <- as.vector(tapply(base$peso, study, function(w) max(w) - min(w) > 1e-6))
  shares <- stats::xtabs(base$peso ~ study + base$ccaa)
  shares <- shares / rowSums(shares)
  days <- as.numeric(as.Date(studies$date))
  studies$problem <- vapply(seq_len(nrow(studies)), function(i) {
    if (studies$weighted[i]) {
      return("")
    }
    near <- utils::head(order(abs(days - days[i])), 41)
    usual <- apply(shares[near, , drop = FALSE], 2, stats::median, na.rm = TRUE)
    usual <- usual / sum(usual)
    distance <- function(a, b) sum(abs(a - b)) / 2
    if (!isTRUE(distance(shares[i, ], usual) > REGION_DISTANCE)) {
      ""
    } else if (distance(sort(shares[i, ]), sort(usual)) < REGION_DISTANCE / 2) {
      "regions"
    } else {
      "weights"
    }
  }, character(1))
  studies
}

# Two studies are called EM001_3326 and EM001_3330, and there are also a 3326 and
# a 3330: their code is 13326 and 13330.
merged_study_codes <- function(names) {
  codes <- as.numeric(sub("^.*_", "", names))
  codes + ifelse(grepl("_", names, fixed = TRUE), 10000, 0)
}

# ---------------------------------------------------------------------- dataset

load_merged <- function() {
  found <- locate_merged()
  cached <- .datasets$items[[MERGED_ID]]
  if (!is.null(cached) && identical(cached$path, found$path) && identical(cached$mtime, file.mtime(found$path))) {
    return(cached)
  }
  ds <- merged_dataset(found$path, merged_index(found$path))
  ds$path <- found$path
  ds$updated <- found$updated
  ds$notes <- c(MERGED_NOTE, found$notes)
  items <- .datasets$items
  .datasets$items <- utils::head(c(stats::setNames(list(ds), MERGED_ID), items[setdiff(names(items), MERGED_ID)]), max_datasets())
  ds
}

merged_dataset <- function(path, index) {
  meta <- lapply(index$variables, function(v) {
    out <- numeric(0)
    attr(out, "label") <- v$label
    attr(out, "labels") <- v$labels
    attr(out, "na_values") <- v$na_values
    out
  })
  reader <- function(columns) {
    source <- ifelse(columns == "anyo", "fecha", columns)
    data <- nanoparquet::read_parquet(path, col_select = unique(source))
    out <- lapply(seq_along(columns), function(i) merged_codes(data[[source[i]]], index$variables[[columns[i]]], columns[i]))
    stats::setNames(out, columns)
  }
  ds <- new_dataset(MERGED_ID, MERGED_TITLE, paste0("https://", MERGED_HOST, "/cis-longitudinal"), meta, index$n_rows,
    reader = reader, merged = TRUE, mtime = file.mtime(path)
  )
  # "estu" in this file is schooling, and not the study as in the CIS's files.
  ds$wave <- "estudio"
  ds$studies <- index$studies
  ds$asked <- lapply(index$variables, `[[`, "asked")
  ds
}

merged_codes <- function(x, variable, name) {
  if (name == "anyo") {
    return(date_number(x, "%Y"))
  }
  if (isTRUE(variable$date)) {
    return(date_number(x, "%Y%m%d"))
  }
  if (is.null(variable$map)) {
    return(as.numeric(x))
  }
  x <- as.factor(x)
  unname(variable$map[levels(x)])[as.integer(x)]
}

# Dates as numbers. There are over a million, but few are different.
date_number <- function(x, format) {
  days <- unique(x)
  as.numeric(format(days, format))[match(x, days)]
}

# The studies that asked a question, for the descriptions of variables.
variable_coverage <- function(ds, var) {
  if (is.null(ds$asked)) {
    return(NULL)
  }
  rows <- ds$studies[ds$studies$code %in% ds$asked[[var]], ]
  list(studies = nrow(rows), first_date = rows$date[1], last_date = rows$date[nrow(rows)])
}

# Stop if the cases come from studies whose figures would be wrong.
check_merged_studies <- function(ds, kept, variables, filters) {
  if (is.null(ds$studies)) {
    return(invisible(TRUE))
  }
  problems <- ds$studies[nzchar(ds$studies$problem), ]
  codes <- unique(codes_of(ds_col(ds, wave_variable(ds)))[kept])
  named <- function(problem) problems$name[problems$problem == problem & problems$code %in% codes]
  by_region <- any(toupper(c(variables, names(filters))) %in% REGION_VARIABLES)
  if (by_region && length(named("regions"))) {
    blocked(
      "In cislongitudinal the regions of these studies have wrong names, so figures by region would be wrong: %s. Leave them out.",
      paste(named("regions"), collapse = ", ")
    )
  }
  # Within a province, the sample does not need these weights.
  if (analysis_scope(filters) != "province" && length(named("weights"))) {
    blocked(
      paste(
        "These studies gave more interviews to some regions than their population, and cislongitudinal has no weights to",
        "correct it: %s. Leave them out with a filter on estudio, or analyse the CIS's own file of each, by its number."
      ), paste(named("weights"), collapse = ", ")
    )
  }
  invisible(TRUE)
}
