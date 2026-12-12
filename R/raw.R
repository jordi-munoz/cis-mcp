# Archives without an SPSS file.
#
# About a fifth of the CIS's archives, mostly from 1995 to 2015, have the data
# as a text file with fixed columns (DA2941) and the SPSS script that reads it
# (ES2941). The script is only parsed as text, never run: the instructions that
# say where each variable is, its labels, its missing values and the weight. Any
# other instruction that could change the data stops the reading.

RAW_FILE_SUFFIX <- "_from_raw.sav"

RAW_NOTE <- paste(
  "The CIS publishes this study without an SPSS file. It was read from the raw data file with the columns, labels and",
  "missing values of the CIS's own SPSS script."
)

# Convert the raw files of an archive to a .sav in `target_dir`. NULL if the
# archive does not have them.
convert_raw <- function(archive, target_dir) {
  one <- function(prefix) {
    hit <- grepl(paste0("^", prefix, "[0-9]+(_[a-z]+)?([.](zip|txt|dat|sps))?$"), basename(archive$members), ignore.case = TRUE)
    if (sum(hit) == 1) archive$members[hit]
  }
  members <- c(one("DA"), one("ES"))
  if (length(members) < 2) {
    return(NULL)
  }
  if (sum(archive$sizes[archive$members %in% members]) > max_download_bytes()) blocked("The raw data file is too large to read.")
  tmp <- tempfile("raw")
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  files <- vapply(members, function(m) {
    dir <- file.path(tmp, basename(m))
    file <- utils::unzip(archive$path, files = m, exdir = dir, junkpaths = TRUE)
    # Each file can be in a ZIP of its own.
    if (grepl("[.]zip$", file, ignore.case = TRUE)) raw_in_zip(file, dir) else file
  }, character(1))
  script <- parse_spss_script(bytes_to_text(readBin(files[2], "raw", file.size(files[2]))))
  data <- read_fixed_columns(files[1], script)
  code <- gsub("[^0-9]", "", basename(members[1]))
  path <- file.path(target_dir, paste0(code, RAW_FILE_SUFFIX))
  dir.create(target_dir, recursive = TRUE, showWarnings = FALSE)
  haven::write_sav(data, path)
  path
}

raw_in_zip <- function(zip, dir) {
  inner <- tryCatch(utils::unzip(zip, list = TRUE), error = function(e) NULL, warning = function(w) NULL)
  if (is.null(inner) || nrow(inner) != 1) {
    blocked("%s should have a single file, so the server cannot choose one. It has: %s.", basename(zip), paste(inner$Name, collapse = ", "))
  }
  if (inner$Length > max_download_bytes()) blocked("The raw data file is too large to read.")
  utils::unzip(zip, exdir = file.path(dir, "inner"), junkpaths = TRUE)
}

# ------------------------------------------------------------------- script

# Instructions that only show results or save files.
HARMLESS_COMMANDS <- "^(FREQ\\w*|EXE\\w*|SAVE|SET|TITLE|SUBTITLE|FORMATS?|PRINT FORMATS?|LIST|DESCRIPTIVES|DISPLAY|CROSSTABS|FINISH)\\b"

SCRIPT_COMMANDS <- c(
  data = "^DATA\\s+LIST\\b", variable_labels = "^VAR\\w*\\s+LAB\\w*\\b", value_labels = "^(ADD\\s+)?VAL\\w*\\s+LAB\\w*\\b",
  missing = "^MIS\\w*\\s+VAL\\w*\\b", weight = "^WEI\\w*(\\s+BY)?\\b"
)

# The variables (name, record, first and last column, decimals, text), their
# labels and missing values, and the weight.
parse_spss_script <- function(text) {
  script <- list(columns = NULL, labels = list(), values = list(), missing = list(), weight = NULL)
  for (command in split_commands(text)) {
    kind <- names(SCRIPT_COMMANDS)[vapply(SCRIPT_COMMANDS, grepl, logical(1), x = command, ignore.case = TRUE, perl = TRUE)]
    if (!length(kind)) {
      if (grepl(HARMLESS_COMMANDS, command, ignore.case = TRUE, perl = TRUE)) next
      blocked("The SPSS script of this study has an instruction that the server does not read: %s.", shorten(command, 60))
    }
    tokens <- script_tokens(sub(SCRIPT_COMMANDS[[kind]], "", command, ignore.case = TRUE, perl = TRUE))
    if (kind != "data" && is.null(script$columns)) blocked("The SPSS script of this study does not start with the columns of the data.")
    script <- switch(kind,
      data = parse_columns(script, tokens),
      variable_labels = parse_variable_labels(script, tokens),
      value_labels = parse_value_labels(script, tokens),
      missing = parse_missing(script, tokens),
      weight = {
        script$weight <- script_variables(script, tokens)[1]
        script
      }
    )
  }
  if (is.null(script$columns)) blocked("The SPSS script of this study does not say where the variables are.")
  script
}

# An instruction ends with a full stop at the end of a line. Some scripts
# forget it, so the known ones also start a new instruction.
split_commands <- function(text) {
  lines <- trim(strsplit(text, "\r\n|\r|\n", perl = TRUE)[[1]])
  lines <- lines[nzchar(lines)]
  known <- Reduce(`|`, lapply(SCRIPT_COMMANDS, grepl, x = lines, ignore.case = TRUE, perl = TRUE))
  starts <- known | c(TRUE, endsWith(lines[-length(lines)], "."))
  commands <- vapply(split(lines, cumsum(starts)), paste, character(1), collapse = " ")
  # Comments start with an asterisk.
  commands <- commands[!startsWith(commands, "*") & commands != "."]
  unname(trim(sub("[.]$", "", commands)))
}

# Quoted texts keep a first character that tells them from names and numbers.
TEXT_MARK <- "\001"

script_tokens <- function(text) {
  # Long texts come in pieces: 'one '+'two'.
  text <- gsub("'\\s*[+]\\s*'|\"\\s*[+]\\s*\"", "", text, perl = TRUE)
  pattern <- "'(?:[^']|'')*'|\"(?:[^\"]|\"\")*\"|[(),/=]|-?[0-9]*[.]?[0-9]+(?![\\w])|[^\\s(),/='\"]+"
  tokens <- regmatches(text, gregexpr(pattern, text, perl = TRUE))[[1]]
  tokens <- tokens[tokens != "."]
  quote <- substr(tokens, 1, 1)
  quoted <- quote %in% c("'", "\"") & nchar(tokens) > 1
  inner <- substr(tokens, 2, nchar(tokens) - 1)
  inner <- ifelse(quote == "'", gsub("''", "'", inner, fixed = TRUE), gsub("\"\"", "\"", inner, fixed = TRUE))
  ifelse(quoted, paste0(TEXT_MARK, trim(gsub("\\s+", " ", inner, perl = TRUE))), tokens)
}

is_text <- function(token) startsWith(token, TEXT_MARK)
token_text <- function(token) sub(TEXT_MARK, "", token, fixed = TRUE)
is_number <- function(token) grepl("^-?[0-9]*[.]?[0-9]+$", token)
is_name <- function(token) grepl("^[\\p{L}@#$_]", token, perl = TRUE)

# DATA LIST FILE='DA1' RECORDS=2 /ESTU 1-4 P1 TO P3 5-7 PESO 8-15(5) /2 TXT 1-3(A)
parse_columns <- function(script, tokens) {
  option <- function(name) {
    at <- which(toupper(tokens) == name)[1]
    if (!is.na(at)) tokens[at + 2]
  }
  records <- as.integer(option("RECORDS") %||% 1)
  first <- match("/", tokens)
  if (is.na(first)) blocked("The SPSS script of this study does not say where the variables are.")
  # "1-4" can come as "1" and "-4".
  body <- paste(tokens[first:length(tokens)], collapse = " ")
  body <- gsub("([0-9])\\s*-\\s*([0-9])", "\\1-\\2", body, perl = TRUE)
  items <- regmatches(body, gregexpr("/\\s*[0-9]*(?![0-9-])|\\(\\s*\\w+\\s*\\)|[0-9]+-[0-9]+|[^\\s()/]+", body, perl = TRUE))[[1]]
  record <- 0L
  names <- character()
  rows <- list()
  for (item in items) {
    if (startsWith(item, "/")) {
      given <- suppressWarnings(as.integer(sub("^/\\s*", "", item)))
      record <- if (is.na(given)) record + 1L else given
    } else if (startsWith(item, "(")) {
      format <- toupper(gsub("[()\\s]", "", item, perl = TRUE))
      last <- rows[[length(rows)]]
      if (format == "A") last$text <- TRUE else last$decimals <- suppressWarnings(as.integer(format))
      if (anyNA(last$decimals)) blocked("The SPSS script of this study has a column format that the server does not read: %s.", item)
      rows[[length(rows)]] <- last
    } else if (grepl("^[0-9]+(-[0-9]+)?$", item)) {
      range <- as.integer(strsplit(item, "-", fixed = TRUE)[[1]])
      rows[[length(rows) + 1]] <- column_rows(numbered_names(names), record, range[1], range[length(range)])
      names <- character()
    } else {
      names <- c(names, item)
    }
  }
  columns <- do.call(rbind, rows)
  if (length(names) || is.null(columns) || anyDuplicated(toupper(columns$name)) || max(columns$record) > records) {
    blocked("The server could not make out the columns in the SPSS script of this study.")
  }
  script$columns <- columns
  script$records <- records
  script
}

# Several variables before one range share its columns equally.
column_rows <- function(names, record, from, to) {
  width <- (to - from + 1) / length(names)
  if (!length(names) || width < 1 || width != round(width)) {
    blocked("The server could not make out the columns in the SPSS script of this study.")
  }
  start <- from + width * (seq_along(names) - 1)
  data.frame(name = names, record = record, start = start, end = start + width - 1, decimals = 0L, text = FALSE)
}

# In the column list, P8 TO P11 creates P8, P9, P10 and P11.
numbered_names <- function(names) {
  while (!is.na(at <- match("TO", toupper(names)))) {
    if (at == 1 || at == length(names)) blocked("The server could not make out the variables in the SPSS script of this study.")
    ends <- names[c(at - 1, at + 1)]
    digits <- sub("^.*?([0-9]*)$", "\\1", ends, perl = TRUE)
    prefix <- substr(ends[1], 1, nchar(ends[1]) - nchar(digits[1]))
    numbers <- suppressWarnings(as.integer(digits))
    if (anyNA(numbers) || numbers[1] > numbers[2]) blocked("The server could not make out the variables in the SPSS script of this study.")
    all <- paste0(prefix, formatC(seq(numbers[1], numbers[2]), width = nchar(digits[1]), flag = "0", format = "d"))
    names <- c(utils::head(names, at - 2), all, utils::tail(names, -(at + 1)))
  }
  names
}

# Everywhere else, A TO B is every variable from A to B in the file's order.
script_variables <- function(script, tokens) {
  all <- script$columns$name
  tokens <- tokens[tokens != ","]
  if (identical(toupper(tokens), "ALL")) {
    return(all)
  }
  at <- match(toupper(tokens), toupper(all))
  to <- toupper(tokens) == "TO"
  if (anyNA(at[!to])) blocked("The SPSS script of this study names a variable without columns: %s.", tokens[!to & is.na(at)][1])
  out <- at[!to]
  for (i in which(to)) {
    if (i == 1 || i == length(tokens)) blocked("The server could not make out the variables in the SPSS script of this study.")
    out <- c(out, seq(at[i - 1], at[i + 1]))
  }
  all[sort(unique(out))]
}

parse_variable_labels <- function(script, tokens) {
  tokens <- tokens[!tokens %in% c("/", ",")]
  for (i in which(is_text(tokens))) {
    if (i == 1 || is_text(tokens[i - 1])) next
    script$labels[[script_variables(script, tokens[i - 1])]] <- token_text(tokens[i])
  }
  script
}

# /P1 P2 TO P4 1 'Si' 2 'No' /P5 ...
parse_value_labels <- function(script, tokens) {
  for (block in split_tokens(tokens)) {
    first <- which(!is_name(block) & block != ",")[1]
    # Variables without labels.
    if (is.na(first)) next
    if (first == 1) blocked("The server could not make out the value labels in the SPSS script of this study.")
    rest <- block[seq(first, length(block))]
    rest <- rest[rest != ","]
    odd <- seq_along(rest) %% 2 == 1
    if (length(rest) %% 2 || !all(is_text(rest[!odd])) || !all(is_text(rest[odd]) | is_number(rest[odd]))) {
      blocked("The server could not make out the value labels in the SPSS script of this study: %s.", block[1])
    }
    labels <- stats::setNames(token_text(rest[odd]), token_text(rest[!odd]))
    for (var in script_variables(script, block[seq_len(first - 1)])) script$values[[var]] <- labels
  }
  script
}

# The parts between slashes.
split_tokens <- function(tokens) {
  blocks <- split(tokens, cumsum(tokens == "/"))
  Filter(length, lapply(unname(blocks), function(b) b[b != "/"]))
}

# P1 TO P5 (0) P6 (8,9) P7 (LO THRU 0, 99)
parse_missing <- function(script, tokens) {
  tokens <- tokens[tokens != "/"]
  opens <- which(tokens == "(")
  closes <- which(tokens == ")")
  if (length(opens) != length(closes)) blocked("The server could not make out the missing values in the SPSS script of this study.")
  from <- c(1, closes + 1)
  for (i in seq_along(opens)) {
    values <- tokens[seq_len(closes[i] - opens[i] - 1) + opens[i]]
    values <- ifelse(is_text(values), values, toupper(values))
    values <- values[values != ","]
    missing <- list()
    thru <- match("THRU", values)
    if (!is.na(thru)) {
      ends <- values[c(thru - 1, thru + 1)]
      ends <- ifelse(ends %in% c("LO", "LOWEST"), "-Inf", ifelse(ends %in% c("HI", "HIGHEST"), "Inf", ends))
      missing$range <- suppressWarnings(as.numeric(ends))
      values <- values[-(thru + -1:1)]
    }
    missing$values <- token_text(values)
    if (anyNA(missing$range)) blocked("The server could not make out the missing values in the SPSS script of this study.")
    for (var in script_variables(script, tokens[seq_len(opens[i] - from[i]) + from[i] - 1])) script$missing[[var]] <- missing
  }
  script
}

# --------------------------------------------------------------------- data

read_fixed_columns <- function(path, script) {
  # Columns are bytes, so each byte is read as one character.
  text <- rawToChar(readBin(path, "raw", file.size(path)), multiple = FALSE)
  Encoding(text) <- "latin1"
  lines <- strsplit(text, "\r\n|\n", perl = TRUE)[[1]]
  lines <- lines[nzchar(trim(gsub("\032", "", lines, fixed = TRUE)))]
  if (!length(lines) || length(lines) %% script$records) {
    blocked("The raw data file has %d lines, which do not fit the %d per interview of its SPSS script.", length(lines), script$records)
  }
  bad <- character()
  data <- lapply(seq_len(nrow(script$columns)), function(i) {
    column <- script$columns[i, ]
    record <- lines[seq(column$record, length(lines), by = script$records)]
    x <- trim(substr(record, column$start, column$end))
    if (!column$text) {
      # Dashes fill the columns of questions that were not asked.
      x[grepl("^-+$", x)] <- ""
      number <- suppressWarnings(as.numeric(sub(",", ".", x, fixed = TRUE)))
      if (any(nzchar(x) & is.na(number))) bad <<- c(bad, column$name) # nolint: assignment_linter.
      # Decimals are implied unless the number has its own.
      x <- if (column$decimals > 0) ifelse(grepl("[.,]", x), number, number / 10^column$decimals) else number
    } else {
      x <- enc2utf8(x)
    }
    labelled_column(x, column$name, script)
  })
  if (length(bad)) {
    blocked("The raw data file does not fit the columns of its SPSS script: there is text in %s.", paste(utils::head(bad, 5), collapse = ", "))
  }
  names(data) <- script$columns$name
  as.data.frame(data, check.names = FALSE, optional = TRUE)
}

labelled_column <- function(x, name, script) {
  label <- script$labels[[name]]
  if (identical(name, script$weight) && !grepl(WEIGHT_LABEL_PATTERN, normalise_text(label %||% ""), perl = TRUE)) {
    label <- trim(paste("Ponderaci\u00f3n.", label))
  }
  convert <- if (is.character(x)) identity else as.numeric
  values <- script$values[[name]]
  if (length(values)) {
    values <- values[!duplicated(convert(values), fromLast = TRUE)]
    values <- stats::setNames(convert(values), names(values))
  }
  missing <- script$missing[[name]]
  haven::labelled_spss(
    x,
    labels = if (length(values)) values, label = label,
    na_values = if (length(missing$values)) convert(missing$values), na_range = if (is.numeric(x)) missing$range
  )
}
