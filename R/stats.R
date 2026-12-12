# Design-based estimates with the survey package. Adapted from ceo-mcp.
#
# Standard errors, confidence intervals and design effects by Taylor
# linearisation, the Rao-Scott test for crosstabs and a Wald test for
# differences in means. Every result carries a `method` block with the weight,
# the filters, the categories excluded, the bases and the design, so that
# figures can be reported with their provenance.
#
# Missing values are excluded in layers: system missing, values declared
# missing in the SPSS file, "No procede" codes (always), and don't-know and
# no-answer codes on request. Means refuse codes that are not answers on the
# scale.

parse_codes <- function(spec) {
  if (is.null(spec) || length(spec) == 0 || identical(spec, "")) {
    return(list())
  }
  if (is.list(spec)) {
    return(lapply(spec, as.numeric))
  }
  parts <- trimws(strsplit(spec, ";", fixed = TRUE)[[1]])
  out <- list()
  for (part in parts[nzchar(parts)]) {
    kv <- strsplit(part, "=", fixed = TRUE)[[1]]
    codes <- if (length(kv) == 2) suppressWarnings(as.numeric(trimws(strsplit(kv[2], ",", fixed = TRUE)[[1]])))
    if (length(kv) != 2 || !length(codes) || anyNA(codes)) {
      blocked("Could not read '%s'. Use the form \"VAR=1,2; OTHER=3\".", part)
    }
    out[[trimws(kv[1])]] <- codes
  }
  out
}

# Codes given as "1,2" or a vector, as numbers.
as_codes <- function(x, what) {
  if (is.null(x) || !length(x)) {
    return(numeric())
  }
  parts <- if (is.character(x) && length(x) == 1) trimws(strsplit(x, ",", fixed = TRUE)[[1]]) else x
  out <- suppressWarnings(as.numeric(parts))
  if (anyNA(out)) {
    blocked("Could not read %s '%s': give numeric codes separated by commas.", what, paste(x, collapse = ","))
  }
  out
}

resolve_weight <- function(ds, weight, filters = list()) {
  if (is.null(weight) || tolower(weight) == "auto") {
    return(detect_weight(ds, filters))
  }
  if (tolower(weight) %in% c("none", "unweighted", "")) {
    return(NULL)
  }
  resolve_var(ds, weight, "weight")
}

min_base <- function() setting("CIS_MCP_MIN_BASE", 50)
suppress_base <- function() setting("CIS_MCP_SUPPRESS_BASE", 10)

SMALL_BASE_RULE <- function() {
  sprintf(
    "Estimates on bases under %d cases are flagged low_base; under %d they are suppressed. n_effective is the base divided by the design effect.",
    min_base(), suppress_base()
  )
}

# Flag or suppress an estimate according to the unweighted base it rests on.
apply_base_rule <- function(est, n, fields = c("percent", "mean", "se", "ci_low", "ci_high", "deff", "n_effective")) {
  if (n < suppress_base()) {
    est[intersect(fields, names(est))] <- NULL
    est$suppressed <- sprintf("base of %d cases is below %d", n, suppress_base())
  } else if (n < min_base()) {
    est$low_base <- TRUE
  }
  est
}

effective_n <- function(n, deff) if (is.na(deff) || deff <= 0) NA_real_ else round(n / deff, 1)

# Cases of one variable to exclude, by reason.
#
# `v` are the variable's codes; `extra` codes come from exclude_codes. Each
# entry has the logical `hit` and the fields recorded in the method block.
value_exclusions <- function(ds, var, v, drop_dk_na = FALSE, keep_declared_missing = FALSE, extra = NULL) {
  out <- list(list(hit = is.na(v), reason = "system missing"))
  if (!keep_declared_missing) {
    out[[length(out) + 1]] <- list(hit = is_declared_missing(ds, var, v), reason = "declared missing in SPSS file")
  }
  labels <- value_labels(ds, var)
  types <- missing_code_type(labels)
  structural <- labels[types %in% "structural"]
  if (length(structural)) {
    out[[length(out) + 1]] <- list(
      hit = v %in% as.numeric(names(structural)),
      reason = "the question did not apply, always excluded",
      codes = as.numeric(names(structural)), labels = unname(structural)
    )
  }
  if (drop_dk_na) {
    dk <- labels[is_dk_na_label(labels)]
    if (length(dk)) {
      out[[length(out) + 1]] <- list(
        hit = v %in% as.numeric(names(dk)), reason = "don't know / no answer",
        codes = as.numeric(names(dk)), labels = unname(dk)
      )
    }
  }
  if (!is.null(extra)) {
    out[[length(out) + 1]] <- list(hit = v %in% extra, reason = "excluded by request", codes = extra)
  }
  out
}

# TRUE where any exclusion applies.
excluded_any <- function(exclusions, n) {
  Reduce(function(a, e) a | (e$hit & !is.na(e$hit)), exclusions, rep(FALSE, n))
}

# Refuse to average codes that are not answers on the variable's scale.
#
# Blocks when the values still include labelled don't-know, no-answer or
# missing-value codes, or values outside the range of the scale's labelled
# answers (e.g. 7777 on a 0-10 scale).
check_mean_codes <- function(ds, var, values) {
  labels <- value_labels(ds, var)
  if (!length(labels)) {
    return(invisible(TRUE))
  }
  present_codes <- sort(unique(values[!is.na(values)]))
  codes <- as.numeric(names(labels))
  non_answer <- codes[names(labels) %in% names(non_answer_codes(labels))]
  answers <- scale_answers(labels)
  bad <- intersect(present_codes, non_answer)
  if (length(answers) >= 2) {
    bad <- union(bad, present_codes[present_codes < min(answers) | present_codes > max(answers)])
  }
  if (!length(bad)) {
    return(invisible(TRUE))
  }
  bad <- sort(bad)
  described <- paste0(format_code(bad), ifelse(is.na(labels[format_code(bad)]), "", paste0(" (", labels[format_code(bad)], ")")))
  blocked(
    "The mean of '%s' would include codes that are not answers on its scale: %s. Exclude them with drop_dk_na=true or exclude_codes=\"%s=%s\".",
    var, paste(described, collapse = ", "), var, paste(format_code(bad), collapse = ",")
  )
}

present <- function(x) {
  if (is.character(x)) !is.na(x) & nzchar(trimws(x)) else !is.na(x)
}

# A design variable for `rows`: "none" or NULL gives none; a name gives that
# variable; "auto" takes, row by row, the first candidate present in the file,
# provided every analysed row has one.
design_variable <- function(ds, arg, candidates, rows) {
  if (is.null(arg) || identical(tolower(arg), "none")) {
    return(NULL)
  }
  if (!identical(tolower(arg), "auto")) {
    var <- resolve_var(ds, arg, "design")
    x <- codes_of(ds_col(ds, var))
    if (any(!present(x)[rows])) {
      blocked("Design variable '%s' is missing for %d analysed cases. Use \"auto\" or \"none\".", var, sum(!present(x)[rows]))
    }
    return(list(names = var, values = ifelse(present(x), as.character(x), NA_character_)))
  }
  candidates <- intersect(candidates, ds$variables)
  if (!length(candidates)) {
    return(NULL)
  }
  values <- rep(NA_character_, ds$n_rows)
  used <- character()
  for (var in candidates) {
    x <- codes_of(ds_col(ds, var))
    fill <- is.na(values) & present(x)
    if (any(fill & rows)) used <- c(used, var)
    values[fill] <- as.character(x[fill])
  }
  if (any(is.na(values[rows]))) {
    return(structure(list(), missing = sum(is.na(values[rows])), names_tried = candidates))
  }
  list(names = used, values = values)
}

prepare <- function(ds, variables, weight = "auto", filters = NULL, drop_dk_na = FALSE,
                    exclude_codes = NULL, keep_declared_missing = FALSE,
                    cluster = "auto", strata = "auto", population = NULL) {
  filters <- parse_codes(filters)
  names(filters) <- vapply(names(filters), function(n) analytic_var(ds, n, "a filter"), character(1))
  weight_var <- resolve_weight(ds, weight, filters)
  excludes <- parse_codes(exclude_codes)
  names(excludes) <- vapply(names(excludes), function(n) resolve_var(ds, n, "exclude_codes"), character(1))
  df <- ds_frame(ds, c(variables, names(filters), names(excludes), weight_var))

  mask <- rep(TRUE, ds$n_rows)
  method <- c(
    if (isTRUE(ds$merged)) list(dataset = ds$code, merged_file = TRUE) else list(study_code = ds$code),
    list(study = ds$title, file = ds$url, weight = if (is.null(weight_var)) "none (unweighted)" else weight_var),
    if (!is.null(ds$archive)) list(file_name = ds$archive),
    if (!is.null(ds$updated)) list(file_updated = ds$updated),
    if (length(ds$notes)) list(file_notes = ds$notes),
    weight_method(ds, weight, weight_var, filters, variables),
    list(rows_in_file = ds$n_rows)
  )

  applied <- list()
  for (var in names(filters)) {
    codes <- filters[[var]]
    mask <- mask & codes_of(df[[var]]) %in% codes
    labels <- value_labels(ds, var)
    applied[[length(applied) + 1]] <- list(variable = var, keep_codes = codes, labels = unname(labels[format_code(codes)]))
  }
  if (length(applied)) {
    method$filters <- applied
    method$rows_after_filters <- sum(mask)
  }

  exclusions <- list()
  add_exclusion <- function(hit, ...) {
    n <- sum(mask & hit)
    if (n) exclusions[[length(exclusions) + 1]] <<- c(list(...), n = n)
    mask <<- mask & !hit # nolint: assignment_linter.
  }
  for (var in variables) {
    v <- codes_of(df[[var]])
    for (ex in value_exclusions(ds, var, v, drop_dk_na, keep_declared_missing, excludes[[var]])) {
      do.call(add_exclusion, c(list(hit = ex$hit & !is.na(ex$hit), variable = var), ex[setdiff(names(ex), "hit")]))
    }
  }
  if (length(exclusions)) method$excluded <- exclusions
  method$dk_na_dropped <- drop_dk_na
  method$declared_missing_kept <- keep_declared_missing

  w <- if (is.null(weight_var)) rep(1, ds$n_rows) else codes_of(df[[weight_var]])
  bad <- is.na(w) | w < 0
  if (any(mask & bad)) method$rows_with_invalid_weight_dropped <- sum(mask & bad)
  mask <- mask & !bad
  if (!any(mask)) {
    stop("No cases remain after filters and exclusions.", call. = FALSE)
  }

  # The population is the sample the analysed cases were drawn from: the whole
  # file, or one wave of a merged file. The design is built on it and then
  # restricted to the analysed cases, so subgroup errors are domain estimates.
  frame <- !bad & (if (is.null(population)) TRUE else population)
  # In a panel the same person answers several waves. When the analysed cases
  # span more than one wave, the person is the primary sampling unit, so that
  # repeated answers are not taken as independent.
  pid <- panel_id(ds)
  wave <- if (isTRUE(ds$merged)) wave_variable(ds)
  pooled_panel <- !is.null(pid) && !is.null(wave) && length(unique(codes_of(ds_col(ds, wave))[mask])) > 1
  if (isTRUE(ds$merged)) method$waves_independent <- is.null(pid)
  if (!is.null(pid)) method$panel_id <- pid
  if (pooled_panel && identical(tolower(cluster %||% ""), "auto")) {
    ids <- codes_of(ds_col(ds, pid))
    clusters <- list(names = pid, values = ifelse(present(ids), as.character(ids), NA_character_), panel = TRUE)
    stratas <- NULL
  } else {
    clusters <- design_variable(ds, cluster, CLUSTER_VARIABLES, mask)
    stratas <- design_variable(ds, strata, STRATA_VARIABLES, mask)
  }
  if (!is.null(clusters$values)) frame <- frame & !is.na(clusters$values)
  if (!is.null(stratas$values)) frame <- frame & !is.na(stratas$values)
  within_wave <- function(values) {
    if (!is.null(wave)) paste(codes_of(ds_col(ds, wave)), values) else values
  }

  data <- as.data.frame(lapply(df[variables], codes_of), col.names = variables, check.names = FALSE)
  data$.w <- w
  data$.keep <- mask
  data$.cluster <- if (isTRUE(clusters$panel)) clusters$values else if (!is.null(clusters$values)) within_wave(clusters$values)
  data$.strata <- if (!is.null(stratas$values)) within_wave(stratas$values)
  data <- data[frame, , drop = FALSE]

  old <- options(survey.lonely.psu = "adjust")
  on.exit(options(old))
  design <- survey::svydesign(
    ids = if (is.null(clusters$values)) ~1 else ~.cluster,
    strata = if (is.null(stratas$values)) NULL else ~.strata,
    weights = ~.w, data = data, nest = TRUE
  )
  design <- subset(design, .keep)

  kept <- data[data$.keep, , drop = FALSE]
  method$base_unweighted <- nrow(kept)
  method$base_weighted <- round(sum(kept$.w), 2)
  method$design <- describe_design(clusters, stratas, ds)
  if (is.null(clusters$values) && is.null(stratas$values)) {
    method$design_note <- NO_DESIGN_NOTE
  }
  method$variance <- paste0("Taylor linearisation (R survey ", utils::packageVersion("survey"), ")")
  method$small_base_rule <- SMALL_BASE_RULE()
  list(data = kept, design = design, weight_var = weight_var, method = method, pooled_panel = pooled_panel)
}

describe_design <- function(clusters, stratas, ds) {
  if (isTRUE(clusters$panel)) {
    return(paste0(
      "clusters: ", clusters$names, " (panel: each respondent interviewed in several waves is one cluster, ",
      "so repeated answers are not treated as independent)"
    ))
  }
  if (is.null(clusters$values) && is.null(stratas$values)) {
    missing <- c(attr(clusters, "missing"), attr(stratas, "missing"))
    note <- if (length(missing)) paste0(" (design variables missing for ", max(missing), " analysed cases)") else ""
    return(paste0("weights only, treated as weighted simple random sampling", note))
  }
  parts <- c(
    if (!is.null(clusters$values)) paste0("clusters: ", paste(clusters$names, collapse = " / ")),
    if (!is.null(stratas$values)) paste0("strata: ", paste(stratas$names, collapse = " / ")),
    if (isTRUE(ds$merged) && !is.null(wave_variable(ds))) paste0("within each study (", wave_variable(ds), ")")
  )
  paste(parts, collapse = "; ")
}

# Title and fieldwork dates of each wave, to place it on a time axis. They will
# come from the local copy of the catalogue (phase 1); until then, none.
wave_details <- function(codes) lapply(codes, function(code) list())

numeric_var <- function(ds, name, role) {
  var <- analytic_var(ds, name, role)
  if (!is_numeric_var(ds, var)) {
    blocked("Variable '%s' is a text variable and cannot be analysed.", var)
  }
  var
}

# Design effect relative to simple random sampling of the same number of cases.
# survey's own deff is infinite on domains of a subsetted design.
design_effect <- function(se, x, w) {
  mean <- sum(w * x) / sum(w)
  var_srs <- sum(w * (x - mean)^2) / sum(w) / length(x)
  if (var_srs > 0) round(se^2 / var_srs, 3) else NA_real_
}

# Proportion of `code` in each design, with a logit interval that stays within [0, 1].
proportion <- function(design, var, code, level) {
  design <- stats::update(design, .ind = as.numeric(get(var) == code))
  m <- survey::svymean(~.ind, design)
  p <- unname(stats::coef(m))
  se <- as.numeric(survey::SE(m))
  ci <- if (p > 0 && p < 1) {
    # The same interval as svyciprop(method = "logit"), without fitting a model.
    half <- stats::qt(1 - (1 - level) / 2, survey::degf(design)) * se / (p * (1 - p))
    stats::plogis(stats::qlogis(p) + c(-half, half))
  } else {
    c(p, p)
  }
  kept <- stats::weights(design) > 0
  deff <- design_effect(se, design$variables$.ind[kept], stats::weights(design)[kept])
  list(
    percent = round(100 * p, 2),
    se = round(100 * se, 2),
    ci_low = round(100 * ci[1], 2),
    ci_high = round(100 * ci[2], 2),
    deff = deff,
    n_effective = effective_n(sum(kept), deff)
  )
}

#' Weighted estimates from CIS microdata
#'
#' Frequencies, crosstabs, means, trends and comparisons with standard errors
#' from the survey package. Every result has a `method` block with the weight, the
#' cases excluded, the base and the design, and a `source_note` with the citation.
#'
#' @param ds Dataset from [load_study()] or [as_cis_dataset()].
#' @param variable,row,column Names of the variables to analyse.
#' @param by Grouping variable; for `svy_mean()`, up to three separated by commas.
#' @param conf_level Confidence level.
#' @param percent Whether percentages add up to 100 by column, row or table.
#' @param drop_dk_na Whether to leave out don't know and no answer. The default of
#'   `svy_compare()` is to do so for means only.
#' @param index List that replaces `variable` with the mean of several items per
#'   person: `variables`, and optionally `reverse`, `min_valid` and `name`.
#' @param wave Variable that identifies the waves, if not the study code.
#' @param filters Cases to keep, such as `"SEXO=2; CCAA=1,9"`.
#' @param statistic What to compare: a proportion or a mean.
#' @param codes Categories whose share is compared.
#' @param groups Codes of `by` to compare; all by default.
#' @param reference Code of `by` the others are compared with; the first by default.
#' @param ... Options shared by all: `weight` (`"auto"`, `"none"` or a variable),
#'   `filters`, `drop_dk_na`, `exclude_codes` (such as `"P1=8,9"`),
#'   `keep_declared_missing`, `cluster` and `strata`.
#' @return A list with the estimates, `source_note` and `method`.
#' @name estimates
#' @export
svy_frequencies <- function(ds, variable, conf_level = 0.95, ...) {
  var <- numeric_var(ds, variable, "row")
  p <- prepare(ds, var, ...)
  labels <- value_labels(ds, var)
  v <- p$data[[var]]
  base <- nrow(p$data)
  rows <- lapply(sorted_codes(v, labels), function(code) {
    est <- if (base < suppress_base()) list() else proportion(p$design, var, code, conf_level)
    c(
      list(code = code, label = unname(labels[format_code(code)])),
      apply_base_rule(est, base),
      list(n_unweighted = sum(v == code), n_weighted = round(sum(p$data$.w[v == code]), 2))
    )
  })
  p$method$confidence_level <- conf_level
  out <- list(variable = list(name = var, label = variable_label(ds, var)), rows = rows)
  out$vote_notice <- vote_notice(ds, var)
  out$source_note <- source_note(p$method)
  out$method <- p$method
  out
}

#' @rdname estimates
#' @export
svy_crosstab <- function(ds, row, column, percent = c("column", "row", "total"), conf_level = 0.95, ...) {
  percent <- match.arg(percent)
  rvar <- numeric_var(ds, row, "row")
  cvar <- numeric_var(ds, column, "column")
  if (rvar == cvar) {
    blocked("Row and column variables must be different.")
  }
  p <- prepare(ds, c(rvar, cvar), ...)
  rlabels <- value_labels(ds, rvar)
  clabels <- value_labels(ds, cvar)
  rv <- p$data[[rvar]]
  cv <- p$data[[cvar]]
  rcodes <- sorted_codes(rv, rlabels)
  ccodes <- sorted_codes(cv, clabels)

  cell <- function(rc, cc) {
    in_cell <- rv == rc & cv == cc
    base <- switch(percent, column = sum(cv == cc), row = sum(rv == rc), total = nrow(p$data))
    est <- if (base < suppress_base()) {
      list()
    } else {
      switch(percent,
        column = proportion(subset(p$design, get(cvar) == cc), rvar, rc, conf_level),
        row = proportion(subset(p$design, get(rvar) == rc), cvar, cc, conf_level),
        total = {
          d <- stats::update(p$design, .cell = as.numeric(get(rvar) == rc & get(cvar) == cc))
          proportion(d, ".cell", 1, conf_level)
        }
      )
    }
    c(list(column_code = cc), apply_base_rule(est, base), list(n_unweighted = sum(in_cell), n_weighted = round(sum(p$data$.w[in_cell]), 2)))
  }
  rows <- lapply(rcodes, function(rc) {
    list(code = rc, label = unname(rlabels[format_code(rc)]), cells = lapply(ccodes, function(cc) cell(rc, cc)))
  })
  columns <- lapply(ccodes, function(cc) {
    list(
      code = cc, label = unname(clabels[format_code(cc)]),
      base_unweighted = sum(cv == cc), base_weighted = round(sum(p$data$.w[cv == cc]), 2)
    )
  })

  out <- list(
    row_variable = list(name = rvar, label = variable_label(ds, rvar)),
    column_variable = list(name = cvar, label = variable_label(ds, cvar)),
    percentages = percent,
    columns = columns,
    rows = rows
  )
  if (length(rcodes) > 1 && length(ccodes) > 1) {
    design <- stats::update(p$design, .row = factor(get(rvar)), .col = factor(get(cvar)))
    # The test cannot be computed when too many cells are empty; the table still can.
    test <- tryCatch(suppressWarnings(survey::svychisq(~ .row + .col, design, statistic = "F")), error = function(e) NULL)
    wtab <- stats::xtabs(p$data$.w ~ rv + cv)
    obs <- wtab / sum(wtab) * nrow(p$data)
    chi2 <- suppressWarnings(stats::chisq.test(obs, correct = FALSE)$statistic)
    if (is.null(test)) {
      out$association <- list(note = paste(
        "The Rao-Scott test cannot be computed: the table has too many empty cells.",
        "Group categories, or use a recoded version of the variable."
      ))
    } else {
      out$association <- list(
        rao_scott_f = round(unname(test$statistic), 3),
        df_num = round(unname(test$parameter[1]), 2),
        df_den = round(unname(test$parameter[2]), 2),
        p_value = signif(unname(test$p.value), 4),
        cramers_v = round(sqrt(unname(chi2) / (nrow(p$data) * (min(dim(obs)) - 1))), 4),
        note = "Rao-Scott second-order correction; Cramer's V from weights normalised to the unweighted n."
      )
    }
  }
  p$method$confidence_level <- conf_level
  out$vote_notice <- vote_notice(ds, c(rvar, cvar))
  out$source_note <- source_note(p$method)
  out$method <- p$method
  out
}

#' @rdname estimates
#' @export
svy_mean <- function(ds, variable = NULL, by = NULL, conf_level = 0.95, drop_dk_na = TRUE, index = NULL, ...) {
  if (!is.null(index)) {
    ds <- with_index(ds, index, drop_dk_na = drop_dk_na, ...)
    variable <- ds$index$name
  }
  if (is.null(variable)) {
    blocked("Give the variable to summarise, or the index variables.")
  }
  var <- numeric_var(ds, variable, "summary")
  gvars <- grouping_vars(ds, by)
  if (var %in% gvars) {
    blocked("The summarised variable cannot also be a grouping variable.")
  }
  p <- prepare(ds, c(var, gvars), drop_dk_na = drop_dk_na, ...)
  check_mean_codes(ds, var, p$data[[var]])
  formula <- stats::as.formula(call("~", as.name(var)))

  summarise <- function(design, idx) {
    n <- sum(idx)
    if (n < suppress_base()) {
      return(c(apply_base_rule(list(), n), list(n_unweighted = n, n_weighted = round(sum(p$data$.w[idx]), 2))))
    }
    m <- survey::svymean(formula, design)
    se <- as.numeric(survey::SE(m))
    ci <- as.numeric(stats::confint(m, level = conf_level))
    deff <- design_effect(se, p$data[[var]][idx], p$data$.w[idx])
    est <- list(
      mean = round(unname(stats::coef(m)), 4),
      se = round(se, 4),
      ci_low = round(ci[1], 4),
      ci_high = round(ci[2], 4),
      deff = deff,
      n_effective = effective_n(n, deff)
    )
    c(apply_base_rule(est, n), list(n_unweighted = n, n_weighted = round(sum(p$data$.w[idx]), 2)))
  }
  out <- list(
    variable = list(name = var, label = variable_label(ds, var)),
    overall = summarise(p$design, rep(TRUE, nrow(p$data)))
  )
  if (length(gvars)) {
    gd <- group_design(ds, p, gvars)
    out$by <- if (length(gvars) == 1) {
      list(name = gvars, label = variable_label(ds, gvars))
    } else {
      lapply(gvars, function(g) list(name = g, label = variable_label(ds, g)))
    }
    out$groups <- lapply(gd$groups, function(g) {
      group_key <- g$key
      c(g$id, summarise(subset(gd$design, .g == group_key), gd$key == group_key))
    })
    if (length(gd$groups) > 1) {
      model <- survey::svyglm(stats::as.formula(paste0("`", var, "` ~ factor(.g)")), gd$design)
      test <- survey::regTermTest(model, ~ factor(.g))
      out$equal_means_test <- list(
        f = round(as.numeric(test$Ftest), 3),
        df_num = as.numeric(test$df),
        df_den = as.numeric(test$ddf),
        p_value = signif(as.numeric(test$p), 4),
        note = "Design-based Wald test that all group means are equal."
      )
    }
  }
  p$method$confidence_level <- conf_level
  if (!is.null(ds$index)) p$method$index <- ds$index
  out$source_note <- source_note(p$method)
  out$method <- p$method
  out
}

grouping_vars <- function(ds, by) {
  if (is.null(by) || !length(by)) {
    return(character())
  }
  names <- if (length(by) == 1) trimws(strsplit(by, "[,;+]")[[1]]) else trimws(by)
  names <- unique(names[nzchar(names)])
  if (length(names) > 3) {
    blocked("Use at most three grouping variables.")
  }
  vapply(names, function(n) numeric_var(ds, n, "grouping"), character(1), USE.NAMES = FALSE)
}

# Groups formed by the codes of one or more variables, in label order, and
# the design with the group of each case in `.g`.
group_design <- function(ds, p, gvars) {
  key <- do.call(paste, c(unname(as.list(p$data[gvars])), sep = " | "))
  ranks <- lapply(gvars, function(g) {
    v <- p$data[[g]]
    match(v, sorted_codes(v, value_labels(ds, g)))
  })
  keys <- unique(key[do.call(order, unname(ranks))])
  first <- match(keys, key)
  groups <- lapply(seq_along(keys), function(i) {
    codes <- lapply(gvars, function(g) p$data[[g]][first[i]])
    labels <- vapply(seq_along(gvars), function(j) {
      lab <- value_labels(ds, gvars[j])[format_code(codes[[j]])]
      if (is.na(lab)) format_code(codes[[j]]) else unname(lab)
    }, character(1))
    id <- if (length(gvars) == 1) {
      list(code = codes[[1]], label = if (any(nzchar(labels))) labels)
    } else {
      list(codes = stats::setNames(codes, gvars), label = paste(labels, collapse = " \u00b7 "))
    }
    list(key = keys[i], id = id)
  })
  expr <- as.call(c(list(as.name("paste")), lapply(gvars, as.name), list(sep = " | ")))
  design <- do.call(stats::update, list(p$design, .g = expr))
  list(key = key, groups = groups, design = design)
}

# A dataset with an added per-person index: the mean of several variables.
#
# `index` is a list with `variables` (at least two), optional `reverse`
# (variables whose scale is reversed before averaging), `min_valid` (answers
# needed for a person to get an index; default all) and `name`. Each
# variable's missing, don't-know and excluded codes are removed before
# averaging, so a person missing one item can still be scored.
with_index <- function(ds, index, drop_dk_na = TRUE, exclude_codes = NULL, keep_declared_missing = FALSE, ...) {
  items <- unique(as.character(unlist(index$variables)))
  if (length(items) < 2) {
    blocked("An index needs at least two variables.")
  }
  items <- vapply(items, function(v) numeric_var(ds, v, "index"), character(1), USE.NAMES = FALSE)
  reverse <- as.character(unlist(index$reverse))
  reverse <- vapply(reverse, function(v) resolve_var(ds, v, "reverse"), character(1), USE.NAMES = FALSE)
  if (length(setdiff(reverse, items))) {
    blocked("Variables to reverse must be among the index variables: %s.", paste(setdiff(reverse, items), collapse = ", "))
  }
  min_valid <- if (is.null(index$min_valid)) length(items) else as.integer(index$min_valid)
  if (is.na(min_valid) || min_valid < 1 || min_valid > length(items)) {
    blocked("min_valid must be between 1 and %d.", length(items))
  }
  excludes <- parse_codes(exclude_codes)
  names(excludes) <- vapply(names(excludes), function(n) resolve_var(ds, n, "exclude_codes"), character(1))
  df <- ds_frame(ds, items)
  values <- matrix(NA_real_, ds$n_rows, length(items))
  details <- list()
  for (i in seq_along(items)) {
    var <- items[i]
    v <- codes_of(df[[var]])
    x <- ifelse(excluded_any(value_exclusions(ds, var, v, drop_dk_na, keep_declared_missing, excludes[[var]]), length(v)), NA_real_, v)
    check_mean_codes(ds, var, x)
    labels <- value_labels(ds, var)
    answers <- scale_answers(labels)
    scale <- if (length(answers) >= 2) range(answers) else range(x, na.rm = TRUE)
    if (var %in% reverse) x <- scale[1] + scale[2] - x
    values[, i] <- x
    details[[i]] <- list(variable = var, label = variable_label(ds, var), scale = scale, reversed = var %in% reverse, n_valid = sum(!is.na(x)))
  }
  n_valid <- rowSums(!is.na(values))
  score <- ifelse(n_valid >= min_valid, rowMeans(values, na.rm = TRUE), NA_real_)
  name <- index$name %||% "INDEX"
  while (name %in% ds$variables) name <- paste0(name, "_")
  meta <- ds$meta
  meta[[name]] <- structure(numeric(0), label = paste("Index: mean of", paste(items, collapse = ", ")))
  out <- new_dataset(ds$code, ds$title, ds$url, meta, ds$n_rows,
    reader = ds$reader, loaded = c(ds$loaded, stats::setNames(list(score), name)),
    merged = ds$merged, mtime = ds$mtime, notes = ds$notes, updated = ds$updated
  )
  out$archive <- ds$archive
  out$index <- list(
    name = name, items = details, min_valid = min_valid, cases_with_index = sum(!is.na(score)),
    note = paste(
      "Per-person mean of the items after removing each item's missing and don't-know codes;",
      "reversed items are mirrored within their scale. Cases with fewer than min_valid valid items have no index."
    )
  )
  out
}

#' @rdname estimates
#' @export
svy_trend <- function(ds, variable, wave = NULL, conf_level = 0.95, filters = NULL, ...) {
  var <- numeric_var(ds, variable, "row")
  wvar <- if (!is.null(wave)) resolve_var(ds, wave, "wave") else if (isTRUE(ds$merged)) wave_variable(ds)
  if (is.null(wvar)) {
    blocked("This file holds a single study. Trends need a file that pools several; pass wave to use another variable.")
  }
  # Every wave is its own sample: each is estimated with its own design.
  waves_all <- codes_of(ds_col(ds, wvar))
  user_filters <- parse_codes(filters)
  # A filter on the wave variable picks the waves; the other filters apply within each wave.
  on_wave <- vapply(names(user_filters), function(n) identical(resolve_var(ds, n, "Filter"), wvar), logical(1))
  chosen <- if (any(on_wave)) unlist(user_filters[on_wave], use.names = FALSE)
  user_filters <- user_filters[!on_wave]
  labels <- value_labels(ds, var)
  info_vars <- intersect(setdiff(WAVE_INFO, wvar), ds$variables)
  info <- ds_frame(ds, info_vars)
  results <- list()
  without <- c()
  waves_in_file <- sort(unique(waves_all[!is.na(waves_all)]))
  if (!is.null(chosen)) waves_in_file <- waves_in_file[waves_in_file %in% chosen]
  for (w in waves_in_file) {
    wave_filter <- c(user_filters, stats::setNames(list(w), wvar))
    res <- tryCatch(
      svy_frequencies(ds, var, conf_level = conf_level, filters = wave_filter, population = waves_all %in% w, ...),
      error = function(e) if (grepl("No cases remain", conditionMessage(e))) NULL else stop(e)
    )
    if (is.null(res)) {
      without <- c(without, w)
      next
    }
    results[[length(results) + 1]] <- list(wave = w, res = res)
  }
  if (!length(results)) {
    stop("No cases remain after filters and exclusions in any wave.", call. = FALSE)
  }
  codes <- sorted_codes(unlist(lapply(results, function(r) vapply(r$res$rows, `[[`, numeric(1), "code"))), labels)
  details <- if (identical(wvar, wave_variable(ds))) wave_details(vapply(results, `[[`, numeric(1), "wave"))
  waves <- lapply(seq_along(results), function(k) {
    r <- results[[k]]
    rows <- stats::setNames(r$res$rows, vapply(r$res$rows, function(x) format_code(x$code), character(1)))
    pick <- function(field) unname(vapply(format_code(codes), function(c) rows[[c]][[field]] %||% 0, numeric(1)))
    in_wave <- waves_all %in% r$wave
    meta <- lapply(info, function(x) {
      v <- codes_of(x)[in_wave]
      v <- v[!is.na(v)]
      if (length(v)) as.numeric(names(which.max(table(v)))) else NULL
    })
    names(meta) <- tolower(names(meta))
    first <- r$res$rows[[1]]
    estimates <- if (!is.null(first$suppressed)) {
      list(suppressed = first$suppressed)
    } else {
      list(percent = pick("percent"), ci_low = pick("ci_low"), ci_high = pick("ci_high"), low_base = first$low_base)
    }
    c(
      list(wave = r$wave), details[[k]], Filter(Negate(is.null), meta),
      list(n_unweighted = r$res$method$base_unweighted, n_weighted = r$res$method$base_weighted),
      estimates,
      list(design = r$res$method$design)
    )
  })
  method <- results[[length(results)]]$res$method
  user_applied <- Filter(function(f) f$variable != wvar, method$filters)
  method[c("base_unweighted", "base_weighted", "filters", "rows_after_filters", "excluded", "design", "design_note")] <- NULL
  if (length(user_applied)) method$filters <- user_applied
  if (!is.null(chosen)) method$waves_selected <- chosen
  method$per_wave <- "Each wave is estimated separately with its own design; bases and design are given per wave."
  out <- list(
    variable = list(name = var, label = variable_label(ds, var)),
    wave_variable = list(name = wvar, label = variable_label(ds, wvar)),
    categories = lapply(codes, function(c) list(code = c, label = unname(labels[format_code(c)]))),
    waves = waves
  )
  if (length(without)) {
    out$waves_without_data <- without
    out$waves_without_data_note <- "The question was not asked, or all answers were excluded, in these waves."
  }
  out$vote_notice <- vote_notice(ds, var)
  out$source_note <- source_note(method, wave_bases(vapply(waves, `[[`, numeric(1), "n_unweighted")))
  out$method <- method
  out
}
