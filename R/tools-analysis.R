# MCP tools that use the microdata. Adapted from ceo-mcp.
#
# None of them can accept the CIS's terms: until the user does it in R, they
# work only with the files the user already has, and say what to do.

ANALYSIS_NOTE <- paste(
  "The weight is chosen automatically and the result says which. \"N.S.\" and \"N.C.\" are kept as categories unless",
  "drop_dk_na is true; \"No procede\" is always left out. Report the weight, the base (n) and the confidence level given in",
  "method, and print source_note under any table or chart. Use the percentages and intervals as they are returned: do not",
  "recalculate them. Mark or leave out estimates with low_base or suppressed."
)

tool_list_variables <- function(study, search = NULL, include_value_labels = FALSE, limit = 200) {
  run_tool({
    limit <- clean_limit(limit, 1000)
    ds <- load_study(study)
    found <- search_variables(ds, search, include_value_labels)
    weights <- weight_candidates(ds)
    list(
      study = ds$code, title = ds$title, cases = ds$n_rows, variables_in_file = length(ds$variables),
      weights = lapply(weights, function(w) w[c("name", "label", "scope", "problem")]),
      weights_note = if (!length(weights)) "The file has no weight. That is right when the sample is proportional: check the technical sheet.",
      matches = length(found), variables = utils::head(found, limit),
      note = if (length(found) > limit) sprintf("Only the first %d are listed. Use search, or a higher limit.", limit),
      file_notes = if (length(ds$notes)) ds$notes,
      studies = merged_summary(ds)
    )
  })
}

tool_describe_variables <- function(study, variables) {
  run_tool({
    ds <- load_study(study)
    variables <- as.character(unlist(variables))
    if (!length(variables)) blocked("Give at least one variable.")
    variables <- utils::head(variables, 30)
    resolved <- lapply(variables, function(v) tryCatch(resolve_var(ds, v, "described"), error = function(e) NULL))
    missing <- variables[vapply(resolved, is.null, logical(1))]
    out <- list(study = ds$code, title = ds$title, variables = lapply(unlist(resolved), function(v) describe_variable(ds, v)))
    if (length(missing)) {
      out$not_found <- lapply(missing, function(v) list(name = v, similar = similar_variables(ds, v)))
      out$hint <- "Use cis_list_variables with a search term to find the exact names."
    }
    out
  })
}

# What cislongitudinal has, and the studies with problems.
merged_summary <- function(ds) {
  if (is.null(ds$studies)) {
    return(NULL)
  }
  problem <- function(p) paste(ds$studies$name[ds$studies$problem == p], collapse = ", ")
  list(
    studies = nrow(ds$studies), first_date = ds$studies$date[1], last_date = utils::tail(ds$studies$date, 1),
    without_the_weights_they_need = problem("weights"), with_wrong_regions = problem("regions"),
    note = paste(
      "Estimates refuse the studies without the weights they need, and those with wrong regions if they are by region. For the",
      "evolution of a question use cis_trend."
    )
  )
}

# Results about vote intention say where the CIS's own estimate is, if the
# study has one. The catalogue is asked only once for each dataset, and the
# result is given without this if it does not answer.
add_vote_estimate <- function(result, ds) {
  variables <- result$vote_notice$variables
  if (isTRUE(ds$merged) || !length(variables) || !any(vapply(variables, function(v) isTRUE(vote_type(ds, v) != "recall"), logical(1)))) {
    return(result)
  }
  if (is.null(ds$vote_estimates)) {
    documents <- tryCatch(study_documents(catalogue_record(ds$code)), error = function(e) NULL)
    ds$vote_estimates <- Filter(function(d) d$type == "vote_estimate" && !d$links_page, documents %||% list())
  }
  if (length(ds$vote_estimates)) {
    result$vote_notice$cis_estimate <- list(
      documents = lapply(ds$vote_estimates, function(d) d[c("name", "url")]),
      note = "The CIS published its own vote estimate for this study. Read it with cis_read_document."
    )
  }
  result
}

# Run one of the estimates on a study.
analyse <- function(study, estimate, ...) {
  run_tool({
    ds <- load_study(study)
    add_vote_estimate(estimate(ds, ...), ds)
  })
}

tool_frequencies <- function(study, variable, weight = "auto", filters = NULL, drop_dk_na = FALSE, exclude_codes = NULL,
                             keep_declared_missing = FALSE, conf_level = 0.95) {
  analyse(study, svy_frequencies, variable,
    weight = weight, filters = filters, drop_dk_na = drop_dk_na, exclude_codes = exclude_codes,
    keep_declared_missing = keep_declared_missing, conf_level = conf_level
  )
}

tool_multiple_response <- function(study, variables, weight = "auto", filters = NULL, drop_dk_na = FALSE, exclude_codes = NULL,
                                   keep_declared_missing = FALSE, conf_level = 0.95) {
  analyse(study, svy_multiple, variables,
    weight = weight, filters = filters, drop_dk_na = drop_dk_na, exclude_codes = exclude_codes,
    keep_declared_missing = keep_declared_missing, conf_level = conf_level
  )
}

tool_crosstab <- function(study, row, column, percent = "column", weight = "auto", filters = NULL, drop_dk_na = FALSE,
                          exclude_codes = NULL, keep_declared_missing = FALSE, conf_level = 0.95) {
  analyse(study, svy_crosstab, row, column,
    percent = percent, weight = weight, filters = filters, drop_dk_na = drop_dk_na, exclude_codes = exclude_codes,
    keep_declared_missing = keep_declared_missing, conf_level = conf_level
  )
}

tool_summarize <- function(study, variable = NULL, by = NULL, index_variables = NULL, index_reverse = NULL, index_min_valid = NULL,
                           weight = "auto", filters = NULL, drop_dk_na = TRUE, exclude_codes = NULL,
                           keep_declared_missing = FALSE, conf_level = 0.95) {
  index <- if (length(index_variables)) {
    list(variables = index_variables, reverse = index_reverse, min_valid = index_min_valid, name = variable)
  }
  analyse(study, svy_mean, if (is.null(index)) variable,
    by = by, index = index, weight = weight, filters = filters, drop_dk_na = drop_dk_na, exclude_codes = exclude_codes,
    keep_declared_missing = keep_declared_missing, conf_level = conf_level
  )
}

tool_compare <- function(study, variable, by, statistic = "proportion", codes = NULL, groups = NULL, reference = NULL,
                         weight = "auto", filters = NULL, drop_dk_na = NULL, exclude_codes = NULL,
                         keep_declared_missing = FALSE, conf_level = 0.95) {
  analyse(study, svy_compare, variable, by,
    statistic = statistic, codes = codes, groups = groups, reference = reference, weight = weight, filters = filters,
    drop_dk_na = drop_dk_na, exclude_codes = exclude_codes, keep_declared_missing = keep_declared_missing, conf_level = conf_level
  )
}

tool_available_datasets <- function() {
  run_tool({
    folder <- data_dir()
    downloaded <- list.files(file.path(cache_dir(), "microdata"))
    downloaded <- Filter(has_microdata_here, downloaded[grepl("^[0-9]+$", downloaded)])
    list(
      downloaded = lapply(downloaded, function(code) {
        meta <- read_meta(code)
        list(study = code, title = meta$title, file_updated = meta$updated)
      }),
      user_folder = if (is.null(folder)) {
        "not set (environment variable CIS_MCP_DATA_DIR)"
      } else {
        list(files = user_files(folder))
      },
      cislongitudinal = if (file.exists(merged_path())) {
        list(file_updated = read_merged_meta()$updated)
      } else {
        "not downloaded yet"
      },
      automatic_download = if (terms_accepted()) {
        "on: other studies are downloaded from the CIS when they are needed"
      } else {
        "off: the user can turn it on by running cismcp::accept_cis_terms() in R. An assistant must not do it for them."
      }
    )
  })
}

# Files in the user's folder named like the CIS's: MD3505.zip, 3505.sav.
user_files <- function(folder) {
  files <- basename(list.files(folder, recursive = TRUE))
  sort(unique(files[grepl("^(MD)?[0-9]+.*[.](zip|sav)$", files, ignore.case = TRUE)]))
}

# Arguments shared by the estimates.
analysis_arguments <- function() {
  list(
    study = ellmer::type_string("Study number, e.g. \"3505\", or \"cislongitudinal\": many studies since 1984 in one file."),
    weight = ellmer::type_string(
      "\"auto\" (default) finds the weight: the national one, or the regional one when filters keep a single CCAA. \"none\", or a variable.",
      required = FALSE
    ),
    filters = ellmer::type_string(
      "Keep only cases with these codes: \"VAR=code,code; VAR2=code\", e.g. \"SEXO=2; CCAA=9\".",
      required = FALSE
    ),
    drop_dk_na = ellmer::type_boolean("Leave out \"N.S.\" and \"N.C.\" (by default only means do).", required = FALSE),
    exclude_codes = ellmer::type_string("Other codes to leave out, e.g. \"P5=7,8\".", required = FALSE),
    keep_declared_missing = ellmer::type_boolean("Keep the values that the SPSS file declares missing.", required = FALSE),
    conf_level = ellmer::type_number("Confidence level (default 0.95).", required = FALSE)
  )
}

analysis_tools <- function() {
  shared <- analysis_arguments()
  options <- shared[-1]
  string <- function(...) ellmer::type_string(...)
  strings <- function(description, ...) ellmer::type_array(ellmer::type_string(), description, ...)
  tool <- function(fun, name, title, description, arguments = list()) {
    ellmer::tool(fun,
      name = name, description = description, arguments = arguments,
      annotations = do.call(ellmer::tool_annotations, c(list(title = title), READ_ONLY))
    )
  }
  list(
    tool(
      tool_list_variables, "cis_list_variables", "List the variables of a CIS study",
      paste(
        "List or search the variables in the microdata of a CIS study, with its weights. The file is the user's own or, if the",
        "user has accepted the CIS's terms, is downloaded the first time. Names change between studies: never assume them.",
        "To know whether a study asked something, without its microdata, use cis_search_questions."
      ),
      list(
        study = shared$study,
        search = string("Words that must all be in the name or label, e.g. \"ideologia\" or \"recuerdo voto\".", required = FALSE),
        include_value_labels = ellmer::type_boolean("Search in the labels of the categories too.", required = FALSE),
        limit = ellmer::type_integer("Variables to return (default 200).", required = FALSE)
      )
    ),
    tool(
      tool_describe_variables, "cis_describe_variables", "Describe CIS variables",
      paste(
        "Label, categories with their codes, missing values and range of variables in a CIS study. Use it before any analysis",
        "that needs codes. It says when a variable is one of several answers to the same question, and when it has a recoded version."
      ),
      list(study = shared$study, variables = strings("Names of variables, up to 30."))
    ),
    tool(
      tool_frequencies, "cis_frequencies", "Frequencies of a CIS question",
      paste(
        "Weighted percentages of a variable of a CIS study, with confidence intervals. For questions with several answers,",
        "such as the main problems of Spain, use cis_multiple_response.", ANALYSIS_NOTE
      ),
      c(shared["study"], list(variable = string("Name of the variable.")), options)
    ),
    tool(
      tool_multiple_response, "cis_multiple_response", "Questions with several answers",
      paste(
        "Percentage of people who gave each answer in a question that allows several, such as the three main problems of Spain,",
        "stored as one variable for each answer (PESPANNA1, PESPANNA2, PESPANNA3). These are the figures the CIS publishes;",
        "they add up to more than 100.", ANALYSIS_NOTE
      ),
      c(shared["study"], list(variables = strings("All the variables of the question, the first answer first.")), options)
    ),
    tool(
      tool_crosstab, "cis_crosstab", "Crosstab of two CIS questions",
      paste(
        "Weighted crosstab of two variables of a CIS study, with confidence intervals and a test of association. Put the",
        "explanatory variable (sex, age, region, past vote) in column. Prefer recoded versions, with fewer categories.", ANALYSIS_NOTE
      ),
      c(
        shared["study"],
        list(
          row = string("Variable in the rows, usually the opinion."), column = string("Variable in the columns, usually the groups."),
          percent = ellmer::type_enum(c("column", "row", "total"), "What adds up to 100 (default column).", required = FALSE)
        ), options
      )
    ),
    tool(
      tool_summarize, "cis_summarize", "Means of a CIS scale",
      paste(
        "Weighted mean of a scale of a CIS study, such as ideology or the rating of a leader, for everyone or by groups, or of",
        "an index of several items. It stops if codes that are not points of the scale would enter the mean.", ANALYSIS_NOTE
      ),
      c(
        shared["study"],
        list(
          variable = string("Variable to average, or the name for the index if index_variables is given.", required = FALSE),
          by = string("Grouping variables, up to three, separated by commas.", required = FALSE),
          index_variables = strings("Items to average for each person.", required = FALSE),
          index_reverse = strings("Items whose scale is reversed first.", required = FALSE),
          index_min_valid = ellmer::type_integer("Valid items a person needs (default all).", required = FALSE)
        ), options
      )
    ),
    tool(
      tool_compare, "cis_compare", "Compare groups in a CIS study",
      paste(
        "Differences between groups of a CIS study in a percentage or a mean, with intervals and tests. Use it, and not",
        "overlapping intervals, to say whether two groups differ.", ANALYSIS_NOTE
      ),
      c(
        shared["study"],
        list(
          variable = string("Variable to compare."), by = string("Variable that defines the groups."),
          statistic = ellmer::type_enum(c("proportion", "mean"), "What to compare (default proportion).", required = FALSE),
          codes = string("For a proportion, the categories that count, e.g. \"1\" or \"1,2\".", required = FALSE),
          groups = string("Codes of by to compare, e.g. \"1,2\" (default all).", required = FALSE),
          reference = string("Code of by the others are compared with (default the first).", required = FALSE)
        ), options
      )
    ),
    tool(
      tool_available_datasets, "cis_available_datasets", "CIS microdata on this computer",
      "The CIS microdata files already on this computer, and whether the user has turned on the automatic download of others."
    )
  )
}
