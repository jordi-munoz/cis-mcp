# Reading microdata files and their metadata. Adapted from ceo-mcp.
#
# SPSS files are read lazily: the metadata come from the file header, and each
# column is read the first time an analysis needs it. What is specific to the
# CIS (weights, missing-value labels, vote variables) is in conventions.R;
# finding and downloading files is in access.R.

.datasets <- new.env(parent = emptyenv())
.datasets$items <- list()

# A dataset is an environment so that columns read later are kept.
new_dataset <- function(code, title, url, meta, n_rows, reader = NULL, loaded = list(),
                        merged = FALSE, mtime = NA, notes = character(), updated = NULL) {
  ds <- new.env(parent = emptyenv())
  ds$code <- as.character(code)
  ds$title <- title
  ds$url <- url
  ds$meta <- meta
  ds$variables <- names(meta)
  ds$n_rows <- n_rows
  ds$reader <- reader
  ds$loaded <- loaded
  ds$merged <- merged
  ds$mtime <- mtime
  ds$notes <- notes
  ds$updated <- updated
  class(ds) <- "cis_dataset"
  ds
}

#' Use a data frame as a CIS dataset
#'
#' @param data Data frame read with haven, with `user_na = TRUE`.
#' @param code Code of the study, or a name for a file that pools several.
#' @param title Title for the citation.
#' @param url Address or name of the file, for the method block.
#' @param merged Whether the file pools several studies, identified by `ESTU` or
#'   `ESTUDIO`.
#' @return A dataset for [svy_frequencies()] and the other estimates.
#' @export
as_cis_dataset <- function(data, code, title = NULL, url = NA_character_, merged = FALSE) {
  meta <- data[0, , drop = FALSE]
  # Subsetting a data frame drops the variable label of plain vectors.
  for (var in names(data)) {
    label <- attr(data[[var]], "label", exact = TRUE)
    if (!is.null(label)) attr(meta[[var]], "label") <- label
  }
  new_dataset(code, title, url, meta, nrow(data), loaded = as.list(data), merged = merged)
}

# The given columns as a named list, reading from the file those not yet in memory.
ds_frame <- function(ds, columns) {
  columns <- unique(columns)
  missing <- setdiff(columns, names(ds$loaded))
  if (length(missing)) {
    new <- ds$reader(missing)
    for (col in missing) ds$loaded[[col]] <- new[[col]]
  }
  ds$loaded[columns]
}

# A copy of the dataset with one more variable, under a name not yet in use,
# which is kept in `added`.
with_variable <- function(ds, name, values, label) {
  while (name %in% ds$variables) name <- paste0(name, "_")
  meta <- ds$meta
  meta[[name]] <- structure(numeric(0), label = label)
  out <- new_dataset(ds$code, ds$title, ds$url, meta, ds$n_rows,
    reader = ds$reader, loaded = c(ds$loaded, stats::setNames(list(values), name)),
    merged = ds$merged, mtime = ds$mtime, notes = ds$notes, updated = ds$updated
  )
  out$added <- name
  copy_details(ds, out)
}

# What else is known about the file.
copy_details <- function(from, to) {
  for (name in c("archive", "studies", "asked", "wave")) to[[name]] <- from[[name]]
  to
}

ds_col <- function(ds, name) ds_frame(ds, name)[[1]]

source_label <- function(ds) if (isTRUE(ds$merged)) paste("merged dataset", ds$code) else paste("study", ds$code)

# Some CIS files hold malformed interview dates, which the reader reports on
# the standard output, the channel of the MCP protocol.
quiet_read <- function(expr) {
  utils::capture.output(result <- expr)
  result
}

read_spss_header <- function(path) {
  meta <- tryCatch(quiet_read(haven::read_sav(path, n_max = 0, user_na = TRUE)), error = function(e) NULL)
  if (!is.null(meta)) return(list(meta = meta))
  meta <- tryCatch(
    quiet_read(haven::read_sav(path, n_max = 0, user_na = TRUE, encoding = "latin1")),
    error = function(e) blocked("Could not read SPSS file: %s", conditionMessage(e))
  )
  list(meta = meta, encoding = "latin1")
}

read_microdata <- function(path, format, code, title, url, merged = FALSE) {
  if (format %in% c("sav", "zsav")) {
    header <- read_spss_header(path)
    meta <- header$meta
    encoding <- header$encoding
    notes <- if (is.null(encoding)) character() else "File read with encoding latin1."
    reader <- function(columns) {
      quiet_read(haven::read_sav(path, col_select = tidyselect::all_of(columns), user_na = TRUE, encoding = encoding))
    }
    # haven reports no row count without reading data; one column gives it.
    first <- reader(names(meta)[1])
    return(new_dataset(code, title, url, meta, nrow(first),
      reader = reader, loaded = as.list(first), merged = merged, mtime = file.mtime(path), notes = notes
    ))
  }
  if (format %in% c("dta", "csv")) {
    data <- if (format == "dta") haven::read_dta(path) else read_csv_file(path)
    ds <- as_cis_dataset(data, code, title, url, merged = merged)
    ds$mtime <- file.mtime(path)
    if (format == "csv") ds$notes <- "CSV file: no variable labels, value labels or declared missing values are available."
    return(ds)
  }
  blocked("Microdata format '%s' is not supported; a .sav file is needed.", format)
}

read_csv_file <- function(path) {
  sep <- csv_separator(path)
  for (encoding in c("UTF-8-BOM", "latin1")) {
    data <- tryCatch(
      utils::read.csv(path, sep = sep, fileEncoding = encoding, check.names = FALSE, stringsAsFactors = FALSE),
      error = function(e) NULL
    )
    if (!is.null(data)) return(data)
  }
  blocked("Could not read CSV file.")
}

csv_separator <- function(path) {
  first <- readLines(path, n = 1, warn = FALSE, encoding = "UTF-8")
  if (lengths(regmatches(first, gregexpr(";", first))) > lengths(regmatches(first, gregexpr(",", first)))) ";" else ","
}

# ------------------------------------------------------------------ variables

resolve_var <- function(ds, name, role) {
  cols <- ds$variables
  if (name %in% cols) {
    return(name)
  }
  hit <- cols[tolower(cols) == tolower(name)]
  if (length(hit)) {
    return(hit[1])
  }
  similar <- similar_variables(ds, name)
  hint <- if (length(similar)) paste0(" Similar names: ", paste(similar, collapse = ", "), ".") else ""
  blocked(
    "%s variable '%s' does not exist in %s.%s Call cis_list_variables to find the exact name.",
    role, name, source_label(ds), hint
  )
}

similar_variables <- function(ds, name, n = 8) {
  cols <- ds$variables
  distance <- drop(utils::adist(tolower(name), tolower(cols)))
  close <- cols[order(distance)][sort(distance) <= max(1, nchar(name) %/% 5)]
  prefix <- if (nchar(name) >= 3) cols[startsWith(tolower(cols), tolower(name))] else character()
  utils::head(unique(c(close, prefix)), n)
}

# Codes as plain numbers, keeping SPSS user-missing values (haven reports them as NA).
codes_of <- function(x) {
  if (is.character(x)) {
    return(x)
  }
  as.numeric(unclass(x))
}

# Metadata come from the zero-row header, which keeps haven's attributes.
value_labels <- function(ds, var) {
  labs <- attr(ds$meta[[var]], "labels", exact = TRUE)
  if (is.null(labs)) {
    return(stats::setNames(character(), character()))
  }
  stats::setNames(clean_label(names(labs)), as.character(as.numeric(labs)))
}

variable_label <- function(ds, var) {
  lab <- attr(ds$meta[[var]], "label", exact = TRUE)
  if (is.null(lab)) NA_character_ else clean_label(lab)
}

# A few CIS labels have HTML entities.
clean_label <- function(label) gsub("&amp;", "&", gsub("&euro;", "\u20ac", label, fixed = TRUE), fixed = TRUE)

is_numeric_var <- function(ds, var) is.numeric(codes_of(ds$meta[[var]]))

declared_missing <- function(ds, var) {
  na_values <- attr(ds$meta[[var]], "na_values", exact = TRUE)
  na_range <- attr(ds$meta[[var]], "na_range", exact = TRUE)
  c(
    lapply(na_values, function(v) list(lo = v, hi = v)),
    if (!is.null(na_range)) list(list(lo = na_range[1], hi = na_range[2]))
  )
}

is_declared_missing <- function(ds, var, values) {
  out <- rep(FALSE, length(values))
  na_values <- attr(ds$meta[[var]], "na_values", exact = TRUE)
  na_range <- attr(ds$meta[[var]], "na_range", exact = TRUE)
  if (!is.null(na_values)) out <- out | values %in% na_values
  if (!is.null(na_range)) out <- out | (!is.na(values) & values >= na_range[1] & values <= na_range[2])
  out
}

format_code <- function(v) {
  ifelse(is.na(v), NA_character_, format(v, scientific = FALSE, trim = TRUE, drop0trailing = TRUE))
}

# Codes in the order of their labels, or in numeric order if some have none, as
# in scales with labels only at the ends.
sorted_codes <- function(values, labels) {
  present <- unique(values[!is.na(values)])
  labelled <- suppressWarnings(as.numeric(names(labels)))
  if (all(present %in% labelled)) labelled[labelled %in% present] else sort(present)
}

search_variables <- function(ds, query = NULL, include_value_labels = FALSE) {
  terms <- if (is.null(query)) character() else strsplit(normalise_text(query), "\\s+")[[1]]
  terms <- terms[nzchar(terms)]
  out <- list()
  for (var in ds$variables) {
    label <- variable_label(ds, var)
    labels <- value_labels(ds, var)
    haystack <- paste(normalise_text(var), normalise_text(if (is.na(label)) "" else label))
    if (include_value_labels) haystack <- paste(haystack, paste(normalise_text(labels), collapse = " "))
    if (all(vapply(terms, function(t) grepl(t, haystack, fixed = TRUE), logical(1)))) {
      out[[length(out) + 1]] <- c(
        list(name = var, label = if (is.na(label)) NULL else label, n_value_labels = length(labels)), variable_coverage(ds, var)
      )
    }
  }
  out
}

describe_variable <- function(ds, var, max_labels = 60) {
  x <- ds_col(ds, var)
  v <- codes_of(x)
  labels <- value_labels(ds, var)
  measure <- attr(ds$meta[[var]], "measure", exact = TRUE)
  info <- list(
    name = var,
    label = variable_label(ds, var),
    measure = measure,
    type = if (is.character(v)) "text" else "numeric",
    n_nonmissing = sum(!is.na(v) & (if (is.character(v)) nzchar(trimws(v)) else TRUE))
  )
  if (length(labels)) {
    shown <- utils::head(seq_along(labels), max_labels)
    types <- missing_code_type(labels)
    info$value_labels <- lapply(shown, function(i) {
      list(
        code = as.numeric(names(labels)[i]), label = unname(labels[i]), dk_na = unname(is_dk_na_label(labels[i])),
        missing_type = if (!is.na(types[i])) types[i]
      )
    })
    if (length(labels) > max_labels) info$value_labels_truncated <- length(labels) - max_labels
    if (any(!is.na(types))) {
      info$missing_codes_note <- paste(
        "Codes with missing_type 'structural' (\"No procede\": the question did not apply) are always excluded."
      )
    }
  } else if (is.numeric(v) && any(!is.na(v))) {
    info$range <- range(v, na.rm = TRUE)
    info$n_distinct <- length(unique(v[!is.na(v)]))
  }
  missing <- declared_missing(ds, var)
  if (length(missing)) info$declared_missing <- missing
  info$asked_in <- variable_coverage(ds, var)
  related <- related_versions(ds, var)
  if (length(related)) info <- c(info, related)
  info$multiple_answers <- multiple_answers_note(ds, var)
  vote <- vote_type(ds, var)
  if (!is.null(vote)) info$vote_notice <- VOTE_NOTICES[[vote]]
  if (is_design_only(var)) info$design_variable <- TRUE
  info
}

# A variable ending in R can be a recoding (grouped categories) of the variable
# with the same name without it: INTENCIONGR of INTENCIONG. Their labels say
# "[recodificada]", which tells them from names that just end in R.
related_versions <- function(ds, var) {
  out <- list()
  recoded <- function(v) grepl("recodificad", normalise_text(variable_label(ds, v)), fixed = TRUE)
  raw <- sub("_?R$", "", var)
  if (raw != var && raw %in% ds$variables && recoded(var)) out$raw_version <- raw
  for (v in intersect(paste0(var, c("R", "_R")), ds$variables)) if (recoded(v)) out$recoded_version <- v
  out
}

is_design_only <- function(var) grepl(DESIGN_ONLY_PATTERN, var)

# Refuse sampling-design and identifier variables where an analytic variable is expected.
analytic_var <- function(ds, name, role) {
  var <- resolve_var(ds, name, role)
  if (is_design_only(var)) {
    blocked(paste(
      "'%s' describes the sample design or identifies respondents and cannot be used as %s variable:",
      "it has no analytic meaning and gives tiny cells. Design variables are used through the cluster",
      "and strata arguments."
    ), var, role)
  }
  var
}

# The variable that identifies the person across waves of a merged panel file,
# or NULL when waves are independent samples.
panel_id <- function(ds) {
  if (!isTRUE(ds$merged)) {
    return(NULL)
  }
  for (var in intersect(PANEL_ID_VARIABLES, ds$variables)) {
    id <- codes_of(ds_col(ds, var))
    if (anyDuplicated(id[!is.na(id)])) {
      return(var)
    }
  }
  NULL
}
