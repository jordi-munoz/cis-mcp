# Everything that depends on how the CIS codes and labels its files.
#
# The rest of the statistical core (stats.R, compare.R, microdata.R) is shared
# in spirit with ceo-mcp and will move to a common package. Rules about one
# institution belong here and nowhere else.
#
# The guiding rule is to stop rather than guess: a wrong weight or an
# unrecognised "N.C." gives a plausible figure that nobody will question.

# -------------------------------------------------------------- missing values

# CIS files rarely declare "N.S." (no sabe) and "N.C." (no contesta) missing,
# so they are recognised by their label. Labels are compared in lower case,
# without accents, full stops or the interviewer's "(NO LEER)".
DK_NA_PATTERN <- paste0(
  "^\\W*(n/?s|n/?c|n/?r|no consta|no sabe|no lo sabe|no contesta|no responde|no recuerda|no lo recuerda|",
  "no conoce|no (lo|la|le|los|las|les) conoce|no (lo|la)/(lo|la) conoce|prefiere no (contestar|responder))\\b"
)

# The question did not apply to the respondent: never an answer.
STRUCTURAL_LABEL_PATTERN <- "^\\W*(no procede|np|no aplicable|pregunta no realizada|no se pregunta)\\b"

clean_answer_label <- function(label) {
  x <- gsub("(no leer)", " ", normalise_text(label), fixed = TRUE)
  trim(gsub(".", "", x, fixed = TRUE))
}

# NC, without full stops, is also the party Nueva Canarias: "NC/CCa".
NUEVA_CANARIAS_PATTERN <- "^\\s*NC\\s*[-(/]\\s*[^Nn\\s]|Nueva Canarias"

is_dk_na_label <- function(label) {
  !is.na(label) & grepl(DK_NA_PATTERN, clean_answer_label(label), perl = TRUE) & !grepl(NUEVA_CANARIAS_PATTERN, label, perl = TRUE)
}

# Type of a missing-value label: "structural" (the question did not apply) or NA.
missing_code_type <- function(label) {
  out <- rep(NA_character_, length(label))
  out[!is.na(label) & grepl(STRUCTURAL_LABEL_PATTERN, clean_answer_label(label), perl = TRUE)] <- "structural"
  out
}

# Labelled codes that are not answers on the variable's own scale.
non_answer_codes <- function(labels) {
  labels[is_dk_na_label(labels) | !is.na(missing_code_type(labels))]
}

# Codes the CIS reserves for non-answers (77, 88, 96 to 99, 9977...), on a
# variable whose other answers are a short scale. A second line of defence for
# labels that the patterns above do not recognise: means refuse these codes.
reserved_codes <- function(codes) {
  high <- codes[codes >= 77]
  rest <- codes[codes < 77]
  if (length(rest) < 2 || max(rest) > 11) {
    return(numeric())
  }
  high
}

# The labelled codes that are answers on the variable's scale.
scale_answers <- function(labels) {
  codes <- setdiff(as.numeric(names(labels)), as.numeric(names(non_answer_codes(labels))))
  setdiff(codes, reserved_codes(codes))
}

# --------------------------------------------------------------------- weights

# National weights are called PESO, sometimes with a version (PESO_V2). Weights
# for estimates within one autonomous community or province (PESOCCAA,
# PESOPROV) are not valid for national estimates.
WEIGHT_NAME_PATTERN <- "^(peso|pondera|ponderacion|pond)(_?v?[0-9]+)?$"
REGIONAL_WEIGHT_NAME_PATTERN <- "^(peso|pondera|pond)_?(ccaa|aut|prov)\\w*$"
WEIGHT_LABEL_PATTERN <- "^\\W*(pondera\\w*|coeficientes? de pondera\\w*|peso de pondera\\w*|factor de (pondera|eleva)\\w*)\\b"

# Filters on one code of these variables make the analysis regional.
REGION_VARIABLES <- c(ccaa = "CCAA", province = "PROV")

# The CIS stores some weights with a value label for every value ("0.645" or
# ",64517"). Labels that are only numbers do not make a variable categorical.
numeric_labels_only <- function(labels) {
  if (!length(labels)) {
    return(TRUE)
  }
  !anyNA(suppressWarnings(as.numeric(sub(",", ".", trim(names(labels)), fixed = TRUE))))
}

# A weight missing for more cases than this is for a part of the sample.
PARTIAL_WEIGHT_SHARE <- 0.05

weight_scope <- function(name, label) {
  if (grepl("nacional", label)) {
    return("national")
  }
  if (grepl("prov", name) || grepl("provinc", label)) {
    return("province")
  }
  if (grepl("ccaa|aut", name) || grepl("autonom", label)) {
    return("ccaa")
  }
  "national"
}

# Variables that look like weights, best first, each with its scope and, if
# it cannot be used, the problem.
#
# Cached in the dataset, since checking the values reads the columns. PESO is
# also the respondent's body weight in health surveys: without a label about
# weighting it counts only if its values average about 1.
weight_candidates <- function(ds) {
  if (!is.null(ds$weight_candidates)) {
    return(ds$weight_candidates)
  }
  out <- list()
  for (var in ds$variables) {
    name <- normalise_text(var)
    label <- variable_label(ds, var)
    norm_label <- if (is.na(label)) "" else normalise_text(label)
    by_label <- grepl(WEIGHT_LABEL_PATTERN, norm_label, perl = TRUE)
    regional <- grepl(REGIONAL_WEIGHT_NAME_PATTERN, name, perl = TRUE)
    by_name <- regional || grepl(WEIGHT_NAME_PATTERN, name, perl = TRUE)
    if (!by_label && !by_name) next
    values <- codes_of(ds_col(ds, var))
    if (!by_label && is.numeric(values) && any(!is.na(values)) && abs(mean(values, na.rm = TRUE) - 1) > 0.5) next
    scope <- weight_scope(name, norm_label)
    # Some studies have a weight for one part of the sample: PESOA, Andalusia.
    if (scope == "national" && mean(is.na(values)) > PARTIAL_WEIGHT_SHARE) scope <- "part"
    out[[length(out) + 1]] <- list(
      name = var, label = if (!is.na(label)) label, scope = scope,
      reason = if (by_name && by_label) "name and label" else if (by_name) "name" else "label",
      problem = weight_problem(values, attr(ds$meta[[var]], "labels", exact = TRUE))
    )
  }
  rank <- vapply(out, function(c) match(c$reason, c("name and label", "name", "label")), integer(1))
  ds$weight_candidates <- out[order(rank)]
  ds$weight_candidates
}

# Why a variable that looks like a weight cannot be used, or NULL.
weight_problem <- function(values, labels) {
  if (!is.numeric(values)) {
    return("it is a text variable")
  }
  valid <- values[!is.na(values)]
  if (!length(valid)) {
    return("it is empty")
  }
  if (any(valid < 0)) {
    return("it has negative values")
  }
  if (!numeric_labels_only(labels)) {
    return("its values have category labels")
  }
  if (length(unique(valid)) == 1 && valid[1] != 1) {
    return("it has the same value for every case, and it is not 1")
  }
  NULL
}

# "ccaa" or "province" when the filters keep a single region, else "national".
analysis_scope <- function(filters) {
  names(filters) <- toupper(names(filters))
  one_code <- function(var) length(filters[[var]]) == 1
  if (one_code(REGION_VARIABLES[["province"]])) {
    return("province")
  }
  if (one_code(REGION_VARIABLES[["ccaa"]])) "ccaa" else "national"
}

# Whether a regional weight has a value for every case of the region.
covers_region <- function(ds, weight, filters) {
  kept <- rep(TRUE, ds$n_rows)
  for (var in names(filters)[toupper(names(filters)) %in% REGION_VARIABLES]) kept <- kept & codes_of(ds_col(ds, var)) %in% filters[[var]]
  any(kept) && !anyNA(codes_of(ds_col(ds, weight))[kept])
}

# The weight for an analysis: the regional one when the filters keep a single
# autonomous community or province, otherwise the national one.
#
# Returns NULL only when nothing in the file looks like a weight. When
# something does but cannot be used, it stops: running unweighted would give a
# wrong figure without saying so.
detect_weight <- function(ds, filters = list()) {
  candidates <- weight_candidates(ds)
  if (!length(candidates)) {
    return(NULL)
  }
  usable <- Filter(function(c) is.null(c$problem), candidates)
  scopes <- switch(analysis_scope(filters),
    province = c("province", "part", "ccaa", "national"), ccaa = c("ccaa", "part", "national"), "national"
  )
  for (scope in scopes) {
    hit <- Filter(function(c) c$scope == scope && (scope == "national" || covers_region(ds, c$name, filters)), usable)
    if (length(hit)) {
      return(hit[[1]]$name)
    }
  }
  described <- vapply(candidates, function(c) {
    paste0(c$name, " (", c$problem %||% if (c$scope == "part") "weight for a part of the sample" else paste("weight for estimates by", c$scope), ")")
  }, character(1))
  blocked(
    paste(
      "%s seems to have a weight, but none can be used automatically for this analysis: %s.",
      "Check the technical sheet, and pass weight=\"<variable>\", or weight=\"none\" if the study needs no weighting."
    ),
    source_label(ds), paste(described, collapse = "; ")
  )
}

# How the weight was chosen, for the method block.
weight_method <- function(ds, weight, weight_var, filters = list(), variables = character()) {
  automatic <- is.null(weight) || identical(tolower(weight), "auto")
  if (is.null(weight_var)) {
    return(if (automatic) {
      list(weight_note = paste(
        "No weight variable was found. That is right for studies with a proportional sample (the technical",
        "sheet says \"Ponderaci\u00f3n: No procede\"), and wrong otherwise: check the technical sheet."
      ))
    })
  }
  if (!automatic) {
    return(list(weight_detection = "requested"))
  }
  candidates <- weight_candidates(ds)
  chosen <- Filter(function(c) c$name == weight_var, candidates)[[1]]
  out <- list(weight_detection = paste0("automatic, by ", chosen$reason), weight_scope = chosen$scope)
  if (chosen$scope != "national") {
    out$weight_note <- "The filters keep a single region, so the weight for regional estimates is used, not the national one."
  } else if (any(toupper(variables) %in% REGION_VARIABLES) && any(vapply(candidates, function(c) c$scope != "national", logical(1)))) {
    out$weight_note <- paste(
      "The national weight is used for every region. For estimates of one region, filter by it:",
      "the file's regional weight is then used."
    )
  }
  others <- Filter(function(c) c$name != weight_var, candidates)
  if (length(others)) out$weight_alternatives <- lapply(others, function(c) c[c("name", "label")])
  out
}

# ---------------------------------------------------------------------- design

# CIS files do not identify the sampling points, so there are no design
# variables to use automatically. They can be passed by name.
CLUSTER_VARIABLES <- character()
STRATA_VARIABLES <- character()

NO_DESIGN_NOTE <- paste(
  "The file has no sampling points, so standard errors take only the weights into account. CIS samples are",
  "stratified, usually with quotas of sex and age, and face-to-face ones are clustered by municipality and",
  "section: intervals are approximate, and too narrow for clustered samples."
)

# Identifiers of the interview, not answers: refused as filters or groupings.
DESIGN_ONLY_PATTERN <- "^(CUES|REGISTRO|ENTREV|ENTREVISTADOR|SECCION|CUSEC)$"

# The variable that identifies the study in files that pool several.
WAVE_VARIABLES <- c("ESTU", "ESTUDIO")
WAVE_INFO <- c("ANYO", "MES")

# Files that follow the same people are not supported yet.
PANEL_ID_VARIABLES <- character()

wave_variable <- function(ds) {
  if (!is.null(ds$wave)) {
    return(ds$wave)
  }
  hit <- ds$variables[match(tolower(WAVE_VARIABLES), tolower(ds$variables))]
  hit <- hit[!is.na(hit)]
  if (length(hit)) hit[1] else NULL
}

# -------------------------------------------------------------- vote variables

VOTE_NOTICES <- c(
  direct = paste(
    "Direct vote intention, as declared by respondents. It is not the CIS's vote estimate, which is published",
    "separately. Do not present these percentages as an estimate or forecast."
  ),
  sympathy = paste(
    "Vote intention plus party sympathy: respondents without a declared vote are assigned the party they feel",
    "closest to. It is not the CIS's vote estimate, which is published separately."
  ),
  recall = paste(
    "Vote recall, as declared by respondents. It differs from the real result: people forget, hide or change",
    "what they report. Do not present it as the election result."
  )
)

# "direct", "sympathy", "recall" or NULL.
vote_type <- function(ds, var) {
  name <- toupper(var)
  label <- variable_label(ds, var)
  label <- if (is.na(label)) "" else normalise_text(label)
  if (grepl("^(RECUERDO|RECUVOTO)", name) || grepl("recuerdo de(l)? voto", label)) {
    return("recall")
  }
  if (grepl("^VOTOSIM", name) || grepl("voto\\s*\\+\\s*simpatia", label)) {
    return("sympathy")
  }
  if (grepl("ALTER", name)) {
    return(NULL)
  }
  if (grepl("^INTENCION", name) || grepl("^intencion de voto", label)) "direct" else NULL
}

# The notices for the vote variables analysed.
vote_notice <- function(ds, variables) {
  types <- lapply(variables, function(v) vote_type(ds, v))
  hit <- !vapply(types, is.null, logical(1))
  if (!any(hit)) {
    return(NULL)
  }
  list(variables = variables[hit], notice = unname(VOTE_NOTICES[unique(unlist(types[hit]))]))
}

# ----------------------------------------------------------------- attribution

# A line to print under a table or chart made from a result.
#
# In Spanish, like the labels. The CIS's reuse conditions ask to cite it, to
# give the date of the last update, and not to suggest that it endorses the
# result. `n` replaces the base of `method` (a range per wave).
source_note <- function(method, n = NULL) {
  study <- if (!is.null(method$study_code)) paste("estudio", method$study_code) else paste("fichero conjunto", method$dataset)
  if (!is.null(method[["study"]])) study <- paste0(study, " (", method[["study"]], ")")
  if (!is.null(method$file_updated)) study <- paste0(study, ", datos actualizados el ", method$file_updated)
  weight <- if (is.null(method$weight) || startsWith(method$weight, "none")) "sin ponderar" else paste("ponderado con", method$weight)
  n <- n %||% if (!is.null(method$base_unweighted)) paste("n =", thousands(method$base_unweighted))
  ci <- if (!is.null(method$confidence_level)) {
    sprintf("intervalos de confianza del %s%%", format(100 * method$confidence_level))
  }
  paste0(
    "Origen de los datos: Centro de Investigaciones Sociol\u00f3gicas (CIS), ", study,
    ". C\u00e1lculo propio a partir de los microdatos: ", paste(c(weight, n, ci), collapse = "; "),
    ". No son cifras oficiales del CIS."
  )
}

thousands <- function(x) formatC(x, format = "d", big.mark = ".", decimal.mark = ",")

# The base of each wave of a trend, as a range.
wave_bases <- function(n) {
  range <- if (min(n) == max(n)) thousands(min(n)) else paste0(thousands(min(n)), "\u2013", thousands(max(n)))
  paste("n =", range, "por estudio")
}
