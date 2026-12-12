# Questions with several answers.
#
# "What are the three main problems of Spain?" is stored as one variable for
# each answer: PESPANNA1, PESPANNA2, PESPANNA3. The CIS publishes the share of
# people who named each problem in any of them. The first variable alone gives
# much lower figures, and nothing in them shows that they are wrong.

ORDINAL_LABEL_PATTERN <- paste0(
  "^\\W*(primer|segund|tercer|cuart|quint|sext)(o|a|)\\s+(problema|lugar|respuesta|mencion|opcion|razon|motivo|partido|medio|tema|aspecto)\\b"
)

# The variables that hold the answers to the same question as `var`, including
# it, or NULL. They share the name, except for a final number, and the
# categories, and their labels are "Primer problema", "Segundo problema"... or
# one text that ends with the number of answers: "(3)", "(3) (ordinal)".
answer_set <- function(ds, var) {
  stem <- function(x) sub("_?0?[1-9]$", "", x)
  if (stem(var) == var) {
    return(NULL)
  }
  own <- value_labels(ds, var)
  same <- ds$variables[stem(ds$variables) == stem(var) & ds$variables != stem(ds$variables)]
  same <- Filter(function(v) identical(value_labels(ds, v), own), same)
  labels <- normalise_text(vapply(same, function(v) variable_label(ds, v), character(1)))
  if (length(same) < 2 || !length(own) || anyNA(labels)) {
    return(NULL)
  }
  ordinal <- grepl(ORDINAL_LABEL_PATTERN, labels, perl = TRUE)
  counted <- length(unique(labels)) == 1 && grepl(sprintf("\\(%d\\)\\s*(\\(ordinal\\))?$", length(same)), labels[1], perl = TRUE)
  if (all(ordinal) || counted) same
}

multiple_answers_note <- function(ds, var) {
  same <- answer_set(ds, var)
  if (is.null(same)) {
    return(NULL)
  }
  list(
    variables = same,
    note = paste(
      "This variable is one of several answers to the same question. For the share of people who gave each answer, which",
      "is what the CIS publishes, use cis_multiple_response with all these variables."
    )
  )
}

#' @rdname estimates
#' @param variables The variables that hold the answers to one question, the
#'   first answer first.
#' @export
svy_multiple <- function(ds, variables, conf_level = 0.95, ...) {
  vars <- unique(vapply(as.character(unlist(variables)), function(v) numeric_var(ds, v, "analysed"), character(1), USE.NAMES = FALSE))
  if (length(vars) < 2) blocked("Give two or more variables: one for each answer to the question.")
  labels <- value_labels(ds, vars[1])
  for (var in vars[-1]) {
    other <- value_labels(ds, var)
    shared <- intersect(names(labels), names(other))
    if (!length(shared) || any(labels[shared] != other[shared])) {
      blocked("%s and %s do not have the same categories, so they are not answers to the same question.", vars[1], var)
    }
    labels <- c(labels, other[setdiff(names(other), shared)])
  }
  answers <- lapply(ds_frame(ds, vars), codes_of)

  # The base is the people with a first answer. "N.C." in the second variable
  # only means that there was no second answer.
  ds <- with_variable(ds, "ROW", seq_len(ds$n_rows), "Row of the file")
  row <- ds$added
  p <- prepare(ds, c(vars[1], row), ...)
  none <- as.numeric(names(non_answer_codes(labels)))
  valid <- lapply(seq_along(vars), function(i) {
    x <- answers[[i]]
    x[is_declared_missing(ds, vars[i], x) | (i > 1 & x %in% none)] <- NA
    x
  })
  kept <- p$data[[row]]
  valid <- lapply(valid, function(x) x[kept])
  base <- length(kept)
  rows <- lapply(sorted_codes(unlist(valid), labels), function(code) {
    hit <- Reduce(`|`, lapply(valid, function(x) x %in% code))
    named <- kept[hit]
    est <- if (base < suppress_base()) {
      list()
    } else {
      proportion(stats::update(p$design, .named = as.numeric(get(row) %in% named)), ".named", 1, conf_level)
    }
    c(
      list(code = code, label = unname(labels[format_code(code)])),
      apply_base_rule(est, base),
      list(n_unweighted = sum(hit), n_weighted = round(sum(p$data$.w[hit]), 2))
    )
  })
  # The most common answers first, and the non-answers last.
  last <- vapply(rows, function(r) r$code %in% none, logical(1))
  rows <- rows[order(last, -vapply(rows, `[[`, numeric(1), "n_weighted"))]

  p$method$confidence_level <- conf_level
  out <- list(
    variables = lapply(vars, function(v) list(name = v, label = variable_label(ds, v))),
    rows = rows,
    note = paste(
      "Percentage of people who gave each answer in any of the variables. People can give several answers, so the",
      "percentages can add up to more than 100."
    )
  )
  out$vote_notice <- vote_notice(ds, vars)
  out$source_note <- source_note(p$method)
  out$method <- p$method
  out
}
