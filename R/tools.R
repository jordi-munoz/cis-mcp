# MCP tools for the catalogue and the documents; those that use the microdata
# are in tools-analysis.R. Adapted from ceo-mcp.
#
# mcptools does not let a server send its own instructions to the client, so the
# recommended workflow is in the descriptions of the tools that start it.

WORKFLOW <- paste(
  "Workflow: to find who asked about a topic use cis_search_questions (it searches the wording of 176,000 questions);",
  "to find studies by their title or subject use cis_search_studies; to see how long a question has been repeated use",
  "cis_search_series. Then cis_get_study gives the documents and data of a study, and cis_read_document reads them.",
  "For figures use the microdata: cis_list_variables and cis_describe_variables, then cis_frequencies, cis_multiple_response,",
  "cis_crosstab, cis_summarize or cis_compare. For the evolution of a question over time, use cis_trend.",
  "Everything is in Spanish, and the search is by words and not by meaning: translate the topic, write accents, and give",
  "two or three synonyms in alternative_queries. Always give the study number and the date of fieldwork."
)

READ_ONLY <- list(read_only_hint = TRUE, idempotent_hint = TRUE, open_world_hint = TRUE)

# Drop empty fields so that the JSON sent to the client has no nulls or {}.
compact <- function(x) {
  if (!is.list(x) || inherits(x, "data.frame")) {
    return(x)
  }
  x <- lapply(x, compact)
  x[!vapply(x, is.null, logical(1))]
}

# Turn errors into tool results flagged as errors, so the model can read the
# BLOCKED message and act on it.
run_tool <- function(expr) {
  tryCatch(compact(expr), error = function(e) ellmer::ContentToolResult(error = conditionMessage(e)))
}

tool_search_studies <- function(query = NULL, alternative_queries = NULL, year_from = NULL, year_to = NULL,
                                order = "relevance", limit = 20) {
  run_tool(search_studies(query, alternative_queries, year_from, year_to, order, limit))
}

tool_get_study <- function(study) run_tool(get_study(study))

tool_search_questions <- function(query = NULL, alternative_queries = NULL, study = NULL, year_from = NULL,
                                  year_to = NULL, limit = 15) {
  run_tool(search_questions(query, alternative_queries, study, year_from, year_to, limit))
}

tool_search_series <- function(query, alternative_queries = NULL, limit = 15) {
  run_tool(search_series(query, alternative_queries, limit))
}

tool_get_series <- function(series) run_tool(get_series(series))

tool_read_document <- function(study, document = "questionnaire", search = NULL, start_page = 1, max_chars = 12000) {
  run_tool({
    max_chars <- suppressWarnings(as.integer(max_chars))
    if (length(max_chars) != 1 || is.na(max_chars)) blocked("max_chars must be a number.")
    read_document(study, document, search, start_page, max(1000, min(max_chars, 40000)))
  })
}

# Arguments shared by the searches.
search_arguments <- function(example) {
  list(
    alternative_queries = ellmer::type_array(
      ellmer::type_string(),
      paste0(
        "Up to six other ways of saying the same, as separate searches whose results are merged: synonyms, older or more ",
        "formal terms, singular and plural. ", example
      ),
      required = FALSE
    ),
    year_from = ellmer::type_integer("First year of fieldwork, e.g. 2015.", required = FALSE),
    year_to = ellmer::type_integer("Last year of fieldwork, e.g. 2024.", required = FALSE)
  )
}

cis_tools <- function() c(catalogue_tools(), analysis_tools(), trend_tools())

catalogue_tools <- function() {
  list(
    ellmer::tool(
      tool_search_studies,
      name = "cis_search_studies",
      description = paste(
        "Search the surveys of the Spanish CIS (Centro de Investigaciones Sociol\u00f3gicas), from 1963 to today, by title, summary",
        "and subject. Without query, lists the studies of a range of years.", WORKFLOW
      ),
      arguments = c(
        list(query = ellmer::type_string(
          "Words in Spanish, all of them required, e.g. \"bar\u00f3metro abril 2025\" or \"preelectoral Catalu\u00f1a\". Quotes keep phrases.",
          required = FALSE
        )),
        search_arguments("E.g. [\"postelectoral Catalu\u00f1a\", \"elecciones auton\u00f3micas Catalu\u00f1a\"]."),
        list(
          order = ellmer::type_enum(
            c("relevance", "newest", "oldest"),
            "Order of the results (default relevance). With newest or oldest, alternative_queries are not used.",
            required = FALSE
          ),
          limit = ellmer::type_integer("Studies to return (default 20, maximum 100).", required = FALSE)
        )
      ),
      annotations = do.call(ellmer::tool_annotations, c(list(title = "Search CIS studies"), READ_ONLY))
    ),
    ellmer::tool(
      tool_get_study,
      name = "cis_get_study",
      description = paste(
        "Details of one CIS study: date, sample size, who commissioned it, its documents by type (questionnaire, technical",
        "sheet, results, crosstabs, vote estimate), the series it belongs to, and whether its microdata are published and",
        "already on this computer."
      ),
      arguments = list(study = ellmer::type_string("Study number, e.g. \"3505\".")),
      annotations = do.call(ellmer::tool_annotations, c(list(title = "CIS study details"), READ_ONLY))
    ),
    ellmer::tool(
      tool_search_questions,
      name = "cis_search_questions",
      description = paste(
        "Search the wording of the questions of CIS surveys. Repeated questions are grouped, with the number of studies,",
        "the first and last dates found and the newest five studies. With study, lists the questions of that study",
        "(all of them if query is empty): this is the way to read the questionnaire of studies before 2020, whose documents",
        "are scanned images. Compare the wording and the scale before comparing results over time."
      ),
      arguments = c(
        list(query = ellmer::type_string(
          "Words in Spanish, all of them required, e.g. \"confianza partidos pol\u00edticos\". Required unless study is given.",
          required = FALSE
        )),
        search_arguments("E.g. for immigration: [\"inmigrantes\", \"extranjeros\"]."),
        list(
          study = ellmer::type_string("Study number, to look only at its questions, e.g. \"3505\".", required = FALSE),
          limit = ellmer::type_integer("Different questions to return (default 15, maximum 100).", required = FALSE)
        )
      ),
      annotations = do.call(ellmer::tool_annotations, c(list(title = "Search CIS questions"), READ_ONLY))
    ),
    ellmer::tool(
      tool_search_series,
      name = "cis_search_series",
      description = paste(
        "Search the CIS time series: questions asked again and again with the same wording. Gives the dates covered, the",
        "number of points, the territory and a link to the chart on the CIS website. Series exist for Spain and for regions,",
        "provinces and cities: check sample. The values themselves are only on the CIS website."
      ),
      arguments = c(
        list(query = ellmer::type_string("Words in Spanish, all of them required, e.g. \"autoubicaci\u00f3n ideol\u00f3gica\".")),
        search_arguments("E.g. [\"izquierda derecha\"].")["alternative_queries"],
        list(limit = ellmer::type_integer("Series to return (default 15, maximum 100).", required = FALSE))
      ),
      annotations = do.call(ellmer::tool_annotations, c(list(title = "Search CIS time series"), READ_ONLY))
    ),
    ellmer::tool(
      tool_get_series,
      name = "cis_get_series",
      description = paste(
        "One CIS time series: full wording, dates, the studies that asked the question (the 200 most recent) and its stages,",
        "that is, changes in how the data were collected (for example from face to face to telephone), which can break a trend."
      ),
      arguments = list(series = ellmer::type_string("Series code, e.g. \"A.3.06.01.087\".")),
      annotations = do.call(ellmer::tool_annotations, c(list(title = "CIS time series details"), READ_ONLY))
    ),
    ellmer::tool(
      tool_read_document,
      name = "cis_read_document",
      description = paste(
        "Read a document of a CIS study, by pages or searching for words in it. Types: questionnaire, technical_sheet (sample,",
        "dates, margin of error), results (frequencies of every question), crosstabs, tables (Excel file with everything, from",
        "some studies), vote_estimate (the CIS's estimate of the vote), report, note. Use search with large documents, and",
        "call again with next_start_page to go on reading."
      ),
      arguments = list(
        study = ellmer::type_string("Study number, e.g. \"3505\"."),
        document = ellmer::type_string(
          "Type of document (default questionnaire) or the name of one, as given by cis_get_study, e.g. \"cru3480sexohtml\".",
          required = FALSE
        ),
        search = ellmer::type_string(
          "Return only the passages with this text, ignoring accents and case.",
          required = FALSE
        ),
        start_page = ellmer::type_integer("Page to start from (default 1).", required = FALSE),
        max_chars = ellmer::type_integer("Characters to return (default 12000, maximum 40000).", required = FALSE)
      ),
      annotations = do.call(ellmer::tool_annotations, c(list(title = "Read a CIS document"), READ_ONLY))
    )
  )
}
