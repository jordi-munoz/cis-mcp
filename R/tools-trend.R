# The tool for trends. It uses cislongitudinal, or the CIS's own files of the
# studies given.

# More files than this would take long to download.
MAX_TREND_FILES <- 24

tool_trend <- function(variable, statistic = "proportion", codes = NULL, year_from = NULL, year_to = NULL, by = "study",
                       studies = NULL, original_files = FALSE, weight = "auto", filters = NULL, drop_dk_na = NULL,
                       exclude_codes = NULL, conf_level = 0.95, limit = 40, max_categories = 8) {
  run_tool({
    options <- list(
      statistic = statistic, codes = codes, limit = clean_limit(limit, 400), max_categories = clean_limit(max_categories, 60),
      weight = weight, drop_dk_na = drop_dk_na %||% (statistic == "mean"), exclude_codes = exclude_codes, conf_level = conf_level
    )
    studies <- as.character(unlist(studies))
    result <- if (isTRUE(original_files)) {
      do.call(trend_of_files, c(list(studies, variable, filters), options))
    } else {
      do.call(trend_of_merged, c(list(variable, studies, year_from, year_to, by, filters), options))
    }
    compact_trend(result)
  })
}

trend_of_merged <- function(variable, studies, year_from, year_to, by, filters, ...) {
  ds <- load_study(MERGED_ID)
  list <- ds$studies
  filters <- parse_codes(filters)
  if (length(studies)) {
    wanted <- match(toupper(studies), toupper(list$name))
    if (anyNA(wanted)) {
      blocked(
        "cislongitudinal does not have these studies: %s. With original_files=true the CIS's own files are used.",
        paste(studies[is.na(wanted)], collapse = ", ")
      )
    }
    list <- list[sort(wanted), ]
  }
  years <- as.numeric(substr(list$date, 1, 4))
  list <- list[years >= (year_from %||% 0) & years <= (year_to %||% 9999), ]
  if (!nrow(list)) {
    blocked("cislongitudinal has no studies in those years: it goes from %s to %s.", ds$studies$date[1], utils::tail(ds$studies$date, 1))
  }
  if (nrow(list) < nrow(ds$studies)) {
    filters$estudio <- if (is.null(filters$estudio)) list$code else intersect(filters$estudio, list$code)
    if (identical(by, "year")) filters$anyo <- sort(unique(as.numeric(substr(list$date, 1, 4))))
  }
  result <- svy_trend(ds, variable, wave = if (identical(by, "year")) "anyo", filters = filters, ...)
  # The studies asked for by year are already in the waves.
  if (!length(studies)) result$method$waves_selected <- NULL
  result$method$filters <- Filter(function(f) f$variable != "estudio", result$method$filters)
  if (!length(result$method$filters)) result$method$filters <- NULL
  if (identical(by, "year")) {
    result$method$years_note <- "The studies of each year are pooled, and each interview counts the same."
  }
  result
}

# "ESCIDEOL", or "3505=ESCIDEOL; 3528=ESCIDEOLOGICA" if the name changes.
variable_by_study <- function(variable) {
  variable <- paste(unlist(variable), collapse = ",")
  if (!grepl("=", variable, fixed = TRUE)) {
    return(variable)
  }
  parts <- trimws(strsplit(variable, ";", fixed = TRUE)[[1]])
  pairs <- strsplit(parts[nzchar(parts)], "=", fixed = TRUE)
  if (any(lengths(pairs) != 2)) blocked("Give the names as \"3505=ESCIDEOL; 3528=ESCIDEOLOGICA\".")
  stats::setNames(
    lapply(pairs, function(p) trimws(p[2])),
    vapply(pairs, function(p) normalise_code(trimws(p[1])), character(1))
  )
}

trend_of_files <- function(studies, variable, filters, ...) {
  variable <- variable_by_study(variable)
  codes <- unique(c(vapply(studies, normalise_code, character(1), USE.NAMES = FALSE), if (is.list(variable)) names(variable)))
  if (length(codes) < 2) blocked("Give two or more studies.")
  if (length(codes) > MAX_TREND_FILES) blocked("Give at most %d studies.", MAX_TREND_FILES)
  svy_trend(lapply(codes, load_study), variable, filters = filters, ...)
}

# The design is the same text in every wave: it is said once.
compact_trend <- function(result) {
  designs <- unique(vapply(result$waves, `[[`, character(1), "design"))
  if (length(designs) == 1) {
    result$method$design <- designs
    result$waves <- lapply(result$waves, function(w) w[names(w) != "design"])
  }
  # A long list of studies that did not ask a question is of no use.
  if (length(result$waves_without_data) > 30) {
    result$waves_without_data <- paste(length(result$waves_without_data), "studies")
  }
  result
}

trend_tools <- function() {
  shared <- analysis_arguments()
  string <- function(...) ellmer::type_string(...)
  list(
    ellmer::tool(
      tool_trend,
      name = "cis_trend",
      description = paste(
        "Evolution of an answer or a mean over the CIS's studies, each with its own weight and confidence intervals. By default it uses",
        "cislongitudinal, a file by H\u00e9ctor Meleiro (not an official CIS file) with about 300 questions of more than 300 studies since 1984:",
        "vote intention and recall, ideology, main problems, ratings of leaders and ministers, the economic and political situation,",
        "religion, education... Its variables have their own names: find them with cis_list_variables and",
        "cis_describe_variables with study=\"cislongitudinal\" (ideol, idv, recuerdo, prob_gen_1...). Studies whose figures would be wrong",
        "are left out, and listed in studies_left_out. For a question that is not in it, give the studies and original_files=true.",
        "Mention what breaks says: changes in the interviews or the weights can move a series. To test the difference between two studies",
        "use cis_compare with study=\"cislongitudinal\", by=\"estudio\" and groups. Report the source: print source_note under the chart or table."
      ),
      arguments = list(
        variable = string(paste(
          "Name of the variable. For questions with several answers, all of them separated by commas: \"prob_gen_1,prob_gen_2,prob_gen_3\".",
          "With original_files, if the name changes between studies: \"3505=ESCIDEOL; 3528=ESCIDEOLOGICA\"."
        )),
        statistic = ellmer::type_enum(c("proportion", "mean"), "Percentages of each answer (default), or the mean of a scale.", required = FALSE),
        codes = string("Codes of the answers to show, e.g. \"1,2,3\". By default, the most common.", required = FALSE),
        year_from = ellmer::type_integer("First year.", required = FALSE),
        year_to = ellmer::type_integer("Last year.", required = FALSE),
        by = ellmer::type_enum(c("study", "year"), "One estimate for each study (default) or year, better for long periods.", required = FALSE),
        studies = ellmer::type_array(ellmer::type_string(), "Only these studies. Required with original_files.", required = FALSE),
        original_files = ellmer::type_boolean("Use the CIS's own file of each study, and not cislongitudinal.", required = FALSE),
        weight = shared$weight, filters = shared$filters, drop_dk_na = shared$drop_dk_na, exclude_codes = shared$exclude_codes,
        conf_level = shared$conf_level,
        limit = ellmer::type_integer("Most studies or years to return, the newest (default 40).", required = FALSE),
        max_categories = ellmer::type_integer("Most answers to show, if codes is not given (default 8).", required = FALSE)
      ),
      annotations = do.call(ellmer::tool_annotations, c(list(title = "Trends over CIS studies"), READ_ONLY))
    )
  )
}
