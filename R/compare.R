# Differences between groups or waves, with design-based tests. Adapted from
# ceo-mcp.
#
# Groups are compared on one design, so the covariance between their estimates
# is taken into account: zero for independent waves, positive for the waves of
# the panel, where the person is the cluster when waves are pooled.

#' @rdname estimates
#' @export
svy_compare <- function(ds, variable, by, statistic = c("proportion", "mean"), codes = NULL, groups = NULL,
                        reference = NULL, conf_level = 0.95, drop_dk_na = NULL, filters = NULL, ...) {
  statistic <- match.arg(statistic)
  var <- numeric_var(ds, variable, "compared")
  wave <- if (isTRUE(ds$merged)) wave_variable(ds)
  gvar <- if (!is.null(wave) && identical(toupper(by), toupper(wave))) wave else numeric_var(ds, by, "grouping")
  if (var == gvar) {
    blocked("The compared variable and the grouping variable must be different.")
  }
  codes <- as_codes(codes, "codes")
  groups <- as_codes(groups, "groups")
  if (statistic == "proportion" && !length(codes)) {
    blocked("Give the category codes whose share is compared, e.g. codes=\"1\" or \"1,2\".")
  }
  drop_dk_na <- drop_dk_na %||% (statistic == "mean")
  filters <- parse_codes(filters)
  if (length(groups)) filters[[gvar]] <- groups
  p <- prepare(ds, c(var, gvar), drop_dk_na = drop_dk_na, filters = filters, ...)
  if (statistic == "mean") check_mean_codes(ds, var, p$data[[var]])

  y <- if (statistic == "proportion") as.numeric(p$data[[var]] %in% codes) else p$data[[var]]
  design <- if (statistic == "proportion") {
    stats::update(p$design, .y = as.numeric(get(var) %in% codes))
  } else {
    stats::update(p$design, .y = get(var))
  }
  g <- p$data[[gvar]]
  glabels <- value_labels(ds, gvar)
  levels <- sorted_codes(g, glabels)
  if (length(levels) < 2) {
    blocked("Only one group of '%s' remains after filters and exclusions; nothing to compare.", gvar)
  }
  ref <- if (is.null(reference)) levels[1] else as_codes(reference, "reference")[1]
  if (!ref %in% levels) {
    blocked("The reference group %s is not among the groups compared: %s.", format_code(ref), paste(format_code(levels), collapse = ", "))
  }
  design <- stats::update(design, .g = factor(get(gvar), levels = levels))
  est <- survey::svyby(~.y, ~.g, design, survey::svymean, covmat = TRUE)
  vc <- stats::vcov(est)
  value <- stats::coef(est)
  scale <- if (statistic == "proportion") 100 else 1
  digits <- if (statistic == "proportion") 2 else 4
  df <- survey::degf(design)
  crit <- stats::qt(1 - (1 - conf_level) / 2, df)

  details <- if (identical(gvar, wave)) lapply(levels, function(code) wave_details(ds, wave, code))
  group_rows <- lapply(seq_along(levels), function(i) {
    n <- sum(g == levels[i])
    se <- sqrt(vc[i, i])
    est_i <- list(
      estimate = round(scale * value[[i]], digits), se = round(scale * se, digits),
      ci_low = round(scale * (value[[i]] - crit * se), digits), ci_high = round(scale * (value[[i]] + crit * se), digits)
    )
    c(
      list(code = levels[i], label = unname(glabels[format_code(levels[i])])),
      details[[i]],
      apply_base_rule(est_i, n, c("estimate", "se", "ci_low", "ci_high")),
      list(n_unweighted = n, n_weighted = round(sum(p$data$.w[g == levels[i]]), 2))
    )
  })
  ref_i <- match(ref, levels)
  differences <- lapply(setdiff(seq_along(levels), ref_i), function(i) {
    contrast <- rep(0, length(levels))
    contrast[c(i, ref_i)] <- c(1, -1)
    diff <- sum(contrast * value)
    se <- sqrt(drop(t(contrast) %*% vc %*% contrast))
    small <- min(sum(g == levels[i]), sum(g == ref)) < suppress_base()
    if (small) {
      return(list(group = levels[i], reference = ref, suppressed = sprintf("a base is below %d cases", suppress_base())))
    }
    t <- diff / se
    list(
      group = levels[i], reference = ref,
      difference = round(scale * diff, digits), se = round(scale * se, digits),
      ci_low = round(scale * (diff - crit * se), digits), ci_high = round(scale * (diff + crit * se), digits),
      p_value = signif(2 * stats::pt(-abs(t), df), 4)
    )
  })

  out <- list(
    variable = list(name = var, label = variable_label(ds, var)),
    statistic = if (statistic == "proportion") "percentage" else "mean",
    by = list(name = gvar, label = variable_label(ds, gvar)),
    groups = group_rows,
    differences = differences,
    differences_note = paste0(
      "Each group minus the reference group (", format_code(ref), ")",
      if (statistic == "proportion") ", in percentage points" else "",
      "; t test with the design's degrees of freedom."
    )
  )
  if (statistic == "proportion") {
    labels <- value_labels(ds, var)
    out$categories <- lapply(codes, function(c) list(code = c, label = unname(labels[format_code(c)])))
  }
  if (length(levels) > 2) {
    model <- survey::svyglm(.y ~ .g, design)
    test <- survey::regTermTest(model, ~.g)
    out$equal_groups_test <- list(
      f = round(as.numeric(test$Ftest), 3), df_num = as.numeric(test$df), df_den = as.numeric(test$ddf),
      p_value = signif(as.numeric(test$p), 4), note = "Design-based Wald test that all groups are equal."
    )
  }
  if (identical(gvar, wave)) {
    p$method$comparison <- if (isTRUE(p$pooled_panel)) {
      "Waves share respondents (panel): the person is the cluster, so the covariance between waves is taken into account."
    } else {
      "Waves are independent samples, each with its own design."
    }
  }
  p$method$confidence_level <- conf_level
  out$vote_notice <- vote_notice(ds, var)
  out$source_note <- source_note(p$method)
  out$method <- p$method
  out
}
